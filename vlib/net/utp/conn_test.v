module utp

fn connected_pair(config Config, initial_seq u16) !(Conn, Conn) {
	mut client := new_client(65535, config)!
	mut server := new_server(initial_seq, config)!
	syn := client.start(0)!
	assert syn.outgoing.len == 1
	accepted := server.poll(syn.outgoing[0], 10)!
	assert accepted.events == [Event.connected]
	established := client.poll(accepted.outgoing[0], 20)!
	assert established.events == [Event.connected]
	server.poll(established.outgoing[0], 30)!
	return client, server
}

fn exchange(mut left Conn, mut right Conn, initial Output, start_time u64) !u64 {
	mut datagrams := initial.outgoing.clone()
	mut next := [][]u8{}
	mut to_right := true
	mut now := start_time
	for _ in 0 .. 10000 {
		if datagrams.len == 0 {
			return now
		}
		next.clear()
		for datagram in datagrams {
			now += 100
			result := if to_right { right.poll(datagram, now)! } else { left.poll(datagram, now)! }
			next << result.outgoing
		}
		datagrams.clear()
		datagrams << next
		to_right = !to_right
	}
	return error('test datagram exchange did not settle')
}

fn test_handshake_ids_state_sequence_and_bidirectional_wrap() ! {
	mut client, mut server := connected_pair(Config{ max_packet_size: 150 }, 65535)!
	assert client.state() == .connected
	assert client.send_id == 0
	assert server.receive_id == 0
	assert server.send_id == 65535
	assert client.receiver.ack == 65534
	assert server.sender.next_seq == 65535
	first := server.write(fixture_bytes('first'), 100)!
	first_packet := decode_packet(first.outgoing[0])!
	assert first_packet.seq_nr == 65535
	mut now := exchange(mut server, mut client, first, 100)!
	second := server.write(fixture_bytes('second'), now + 100)!
	second_packet := decode_packet(second.outgoing[0])!
	assert second_packet.seq_nr == 0
	now = exchange(mut server, mut client, second, now + 100)!
	read := client.read(100, now + 100)!
	assert read.data.bytestr() == 'firstsecond'
	now = exchange(mut client, mut server, read.output, now + 100)!
	data := client.write(fixture_bytes('reply'), now + 100)!
	now = exchange(mut client, mut server, data, now + 100)!
	reply := server.read(100, now + 100)!
	assert reply.data.bytestr() == 'reply'
}

fn test_lost_syn_ack_and_duplicate_syn_do_not_repeat_connection_event() ! {
	mut client := new_client(42, Config{})!
	mut server := new_server(500, Config{})!
	syn := client.start(0)!
	server.poll(syn.outgoing[0], 100)!
	deadline := syn.next_timeout or { panic('no SYN timeout') }
	retry := client.tick(deadline)!
	assert retry.outgoing.len == 1
	repeated_syn := decode_packet(retry.outgoing[0])!
	assert repeated_syn.kind == .syn
	assert repeated_syn.connection_id == 42
	assert repeated_syn.seq_nr == 1
	reply := server.poll(retry.outgoing[0], deadline + 100)!
	assert reply.events.len == 0
	ready := client.poll(reply.outgoing[0], deadline + 200)!
	assert ready.events == [Event.connected]
	assert client.sender.sent.len == 0
	duplicate_reply := client.poll(reply.outgoing[0], deadline + 300)!
	assert duplicate_reply.events.len == 0
}

fn test_literal_syn_state_and_first_server_data_sequence() ! {
	// libutp initializes ack_nr to SYN-ACK seq_nr - 1: STATE never consumes seq_nr.
	mut client := new_client(0x1234, Config{})!
	client.start(0)!
	state := [u8(0x21), 0, 0x12, 0x34, 0, 0, 0, 100, 0, 0, 0, 100, 0, 4, 0, 0, 0xff, 0xff, 0, 1]
	ready := client.poll(state, 200)!
	ack := decode_packet(ready.outgoing[0])!
	assert ack.connection_id == 0x1235
	assert ack.ack_nr == 65534
	data := [u8(0x01), 0, 0x12, 0x34, 0, 0, 1, 44, 0, 0, 0, 100, 0, 4, 0, 0, 0xff, 0xff, 0, 1,
		0x61]
	client.poll(data, 400)!
	read := client.read(1, 500)!
	assert read.data.bytestr() == 'a'
	assert client.receiver.ack == 65535
}

fn test_lost_data_retransmits_identical_sequence_and_payload() ! {
	mut client, mut server := connected_pair(Config{}, 200)!
	payload := []u8{len: 1000, init: u8(index & 255)}
	sent := client.write(payload, 100)!
	assert sent.outgoing.len == 1
	deadline := sent.next_timeout or { panic('no data timeout') }
	retry := client.tick(deadline)!
	original := decode_packet(sent.outgoing[0])!
	resent := decode_packet(retry.outgoing[0])!
	assert resent.seq_nr == original.seq_nr
	assert resent.payload == original.payload
	assert client.sender.packet_size == 150
	now := exchange(mut client, mut server, retry, deadline)!
	read := server.read(2000, now + 100)!
	assert read.data == payload
	assert client.sender.in_flight == 0
	duplicate := server.poll(retry.outgoing[0], now + 200)!
	assert duplicate.events.len == 0
	assert server.receiver.ready.len == 0
}

fn test_fin_waits_for_missing_data_and_close_events_are_once_only() ! {
	mut client, mut server := connected_pair(Config{ max_packet_size: 150 }, 100)!
	data := client.write([]u8{len: 200, init: u8(index)}, 100)!
	assert data.outgoing.len == 2
	fin := client.close(200)!
	assert fin.outgoing.len == 1
	before := server.poll(fin.outgoing[0], 300)!
	assert Event.eof !in before.events
	server.poll(data.outgoing[1], 400)!
	complete := server.poll(data.outgoing[0], 500)!
	assert complete.events == [Event.readable, Event.eof]
	assert server.receiver.ack == 4
	client.poll(complete.outgoing[0], 600)!
	assert client.fin_acked
	read := server.read(500, 700)!
	assert read.eof
	assert read.data == []u8{len: 200, init: u8(index)}
	server_fin := server.close(800)!
	now := exchange(mut server, mut client, server_fin, 800)!
	assert client.state() == .draining
	assert server.state() == .draining
	repeated := server.poll(fin.outgoing[0], now + 100)!
	assert repeated.outgoing.len == 1
	assert repeated.events.len == 0
	client_deadline := client.linger_deadline or { panic('no close deadline') }
	server_deadline := server.linger_deadline or { panic('no close deadline') }
	client_done := client.tick(client_deadline)!
	server_done := server.tick(server_deadline)!
	assert client_done.events == [Event.closed]
	assert server_done.events == [Event.closed]
	again := client.tick(client_deadline + 1)!
	assert again.events.len == 0
	assert again.next_timeout == none
}

fn test_draining_answers_lost_fin_ack_with_asymmetric_retransmission_timeouts() ! {
	mut client, mut server := connected_pair(Config{}, 100)!
	client.sender.timeout = max_timeout_us
	client_fin := client.close(100)!
	server_fin := server.close(100)!
	// Lose the server's final ACK; the server's earlier FIN cannot ACK our FIN.
	server.poll(client_fin.outgoing[0], 200)!
	client_ack := client.poll(server_fin.outgoing[0], 300)!
	server.poll(client_ack.outgoing[0], 400)!
	assert server.state() == .draining
	assert server.sender.timeout == min_timeout_us
	still_waiting := server.tick(1000000)!
	assert still_waiting.events.len == 0
	assert server.state() == .draining
	deadline := client_fin.next_timeout or { panic('missing FIN deadline') }
	assert deadline == max_timeout_us + 100
	retry := client.tick(deadline)!
	ack := server.poll(retry.outgoing[0], deadline + 100)!
	assert ack.events.len == 0
	assert ack.outgoing.len == 1
	client.poll(ack.outgoing[0], deadline + 200)!
	assert client.state() == .draining
}

fn test_zero_window_recovers_when_the_window_update_is_lost() ! {
	config := Config{ max_packet_size: 150, receive_buffer: 150, send_buffer: 2000 }
	mut client, mut server := connected_pair(config, 100)!
	payload := []u8{len: 400, init: u8(index & 255)}
	sent := client.write(payload, 100)!
	mut now := exchange(mut client, mut server, sent, 100)!
	assert server.receiver.window() == 0
	assert client.sender.peer_window == 0
	assert client.queued_len() == 250
	// Deliberately lose this window update.
	first := server.read(150, now + 100)!
	assert first.data == payload[..150]
	deadline := client.persist_deadline or { panic('no persist timer') }
	probe := client.tick(deadline)!
	assert probe.outgoing.len == 1
	assert probe.outgoing[0].len <= 150
	now = exchange(mut client, mut server, probe, deadline)!
	mut received := []u8{cap: payload.len}
	received << first.data
	for _ in 0 .. 10 {
		read := server.read(150, now + 100)!
		received << read.data
		now = exchange(mut server, mut client, read.output, now + 100)!
		if received.len == payload.len {
			break
		}
	}
	assert received == payload
	assert client.sender.in_flight == 0
}

fn test_reset_retry_exhaustion_queue_bounds_and_clock_validation() ! {
	mut client, mut server := connected_pair(Config{ send_buffer: 1200 }, 100)!
	if _ := client.write([]u8{len: 1201}, 100) {
		assert false, 'unbounded write accepted'
	}
	assert client.queued_len() == 0
	if _ := client.tick(99) {
		assert false, 'backwards clock accepted'
	}
	reset := client.abort(200)!
	assert reset.events == [Event.reset]
	remote := server.poll(reset.outgoing[0], 300)!
	assert remote.events == [Event.reset]
	assert remote.outgoing.len == 0
	assert server.state() == .reset
	mut unattended := new_client(9, Config{ max_retries: 1 })!
	first := unattended.start(0)!
	deadline := first.next_timeout or { panic('no timeout') }
	retried := unattended.tick(deadline)!
	assert retried.events.len == 0
	last_deadline := retried.next_timeout or { panic('no retry timeout') }
	failed := unattended.tick(last_deadline)!
	assert failed.events == [Event.timed_out]
	assert failed.next_timeout == none
	assert unattended.sender.sent.len == 0
	for config in [Config{ max_packet_size: 149 }, Config{ max_receive_packet_size: 149 },
		Config{ receive_buffer: 1 }, Config{ max_retries: 33 }] {
		if _ := new_client(1, config) {
			assert false, 'invalid config accepted'
		}
	}
}

fn test_receive_packet_limit_and_wrong_connection_id_leave_stream_unchanged() ! {
	mut client, mut server := connected_pair(Config{
		max_packet_size:         150
		max_receive_packet_size: 150
	}, 100)!
	oversized := Packet{
		kind:          .data
		connection_id: server.receive_id
		seq_nr:        2
		ack_nr:        99
		payload:       []u8{len: 131, init: 7}
	}.encode()!
	if _ := server.poll(oversized, 100) {
		assert false, 'configured receive packet limit was ignored'
	}
	wrong_id := Packet{
		kind:          .data
		connection_id: 1234
		seq_nr:        2
		ack_nr:        99
		payload:       [u8(1)]
	}.encode()!
	if _ := server.poll(wrong_id, 200) {
		assert false, 'wrong connection ID was accepted'
	}
	assert server.receiver.ack == 1
	assert server.receiver.buffered == 0
	valid := client.write(fixture_bytes('still connected'), 300)!
	server.poll(valid.outgoing[0], 400)!
	read := server.read(100, 500)!
	assert read.data.bytestr() == 'still connected'
}

struct SimulatedDatagram {
	bytes     []u8
	to_server bool
	due       u64
}

struct SimulatedNetwork {
mut:
	packets    []SimulatedDatagram
	count      int
	dropped    int
	duplicated int
}

fn (mut network SimulatedNetwork) enqueue(output Output, to_server bool, now u64) {
	assert Event.timed_out !in output.events
	for bytes in output.outgoing {
		network.count++
		if network.count % 7 == 0 {
			network.dropped++
			continue
		}
		datagram := SimulatedDatagram{
			bytes:     bytes
			to_server: to_server
			due:       now + u64((network.count * 17) % 5) * 10000
		}
		network.packets << datagram
		if network.count % 11 == 0 {
			network.duplicated++
			network.packets << SimulatedDatagram{ ...datagram, due: datagram.due + 20000 }
		}
	}
}

fn test_deterministic_duplex_network_with_loss_reordering_duplication_and_backpressure() ! {
	config := Config{ max_packet_size: 150, max_receive_packet_size: 150, receive_buffer: 600, send_buffer: 32768 }
	mut client, mut server := connected_pair(config, 65520)!
	left := []u8{len: 6000, init: u8(index % 251)}
	right := []u8{len: 4000, init: u8(index % 241)}
	mut network := SimulatedNetwork{}
	network.enqueue(client.write(left, 100)!, true, 100)
	network.enqueue(server.write(right, 100)!, false, 100)
	mut at_server := []u8{cap: left.len}
	mut at_client := []u8{cap: right.len}
	mut in_flight := []SimulatedDatagram{}
	mut now := u64(100)
	for step in 0 .. 10000 {
		now += 10000
		network.enqueue(client.tick(now)!, true, now)
		network.enqueue(server.tick(now)!, false, now)
		in_flight.clear()
		in_flight << network.packets
		network.packets.clear()
		for datagram in in_flight {
			if datagram.due > now {
				network.packets << datagram
				continue
			}
			if datagram.to_server {
				network.enqueue(server.poll(datagram.bytes, now)!, false, now)
			} else {
				network.enqueue(client.poll(datagram.bytes, now)!, true, now)
			}
		}
		if step % 3 == 0 {
			server_read := server.read(47, now)!
			client_read := client.read(47, now)!
			at_server << server_read.data
			at_client << client_read.data
			network.enqueue(server_read.output, false, now)
			network.enqueue(client_read.output, true, now)
		}
		assert server.receiver.buffered <= config.receive_buffer
		assert client.receiver.buffered <= config.receive_buffer
		assert server.sender.payload_in_flight + server.queued_len() <= config.send_buffer
		assert client.sender.payload_in_flight + client.queued_len() <= config.send_buffer
		if at_server.len == left.len && at_client.len == right.len
			&& client.sender.in_flight == 0 && server.sender.in_flight == 0 {
			break
		}
	}
	assert at_server.len == left.len
	assert at_server == left
	assert at_client == right
	assert network.dropped > 0
	assert network.duplicated > 0
	assert client.sender.in_flight == 0
	assert server.sender.in_flight == 0
}

fn test_close_sends_fin_only_after_queued_data_is_sent() ! {
	config := Config{ max_packet_size: 150, send_buffer: 4096 }
	mut client, mut server := connected_pair(config, 2200)!
	written := client.write([]u8{len: 600, init: 65}, 1000)!
	assert written.outgoing.len == 2, 'window must admit two packets: ${written.outgoing.len}'
	assert client.queued_len() == 340
	fin_out := client.close(1100)!
	assert fin_out.outgoing.len == 0, 'FIN must wait for the queued remainder'
	ack2 := server.poll(written.outgoing[0], 1200)!
	round2 := client.poll(ack2.outgoing[0], 1300)!
	for datagram in round2.outgoing {
		assert decode_packet(datagram)!.kind == .data, 'FIN sent before queued data drained'
	}
	ack3 := server.poll(written.outgoing[1], 1210)!
	round3 := client.poll(ack3.outgoing[0], 1310)!
	assert client.queued_len() == 0
	mut data_seqs := []u16{cap: written.outgoing.len + round2.outgoing.len + round3.outgoing.len - 1}
	for datagram in written.outgoing {
		data_seqs << decode_packet(datagram)!.seq_nr
	}
	for datagram in round2.outgoing {
		data_seqs << decode_packet(datagram)!.seq_nr
	}
	for datagram in round3.outgoing[..round3.outgoing.len - 1] {
		packet := decode_packet(datagram)!
		assert packet.kind == .data
		data_seqs << packet.seq_nr
	}
	for i in 1 .. data_seqs.len {
		assert data_seqs[i] == data_seqs[i - 1] + 1, 'DATA sequences must be contiguous'
	}
	fin := decode_packet(round3.outgoing[round3.outgoing.len - 1])!
	assert fin.kind == .fin, 'FIN must be the last packet after queued data'
	assert fin.seq_nr == data_seqs[data_seqs.len - 1] + 1
	if _ := client.write([u8(122)], 1600) {
		assert false, 'write after close accepted'
	}
}

fn test_reply_delay_uses_wrapped_wire_timestamp() ! {
	mut client := new_client(1000, Config{})!
	mut server := new_server(2000, Config{})!
	base := u64(700_000_000_000_000)
	syn := client.start(base)!
	assert syn.outgoing.len == 1
	reply := server.poll(syn.outgoing[0], base + 1000)!
	assert reply.outgoing.len == 1
	state := decode_packet(reply.outgoing[0])!
	assert state.timestamp_difference == u32(1000), 'wrapped delay: ${state.timestamp_difference}'
	assert server.reply_delay == u32(1000)
}

fn test_syn_advertises_receive_window_and_server_writes_first() ! {
	mut client := new_client(1500, Config{ receive_buffer: 12345 })!
	mut server := new_server(2500, Config{ receive_buffer: 12345 })!
	syn := client.start(1000)!
	state_syn := decode_packet(syn.outgoing[0])!
	assert state_syn.window_size == u32(12345), 'SYN window: ${state_syn.window_size}'
	server.poll(syn.outgoing[0], 1100)!
	assert server.sender.peer_window == u32(12345)
	first := server.write(fixture_bytes('first'), 1200)!
	assert first.outgoing.len == 1, 'server-first write must emit immediately'
}

fn test_state_sack_reports_out_of_order_gap() ! {
	mut client, mut server := connected_pair(Config{}, 600)!
	w1 := client.write(fixture_bytes('aaa'), 100)!
	w2 := client.write(fixture_bytes('bbb'), 110)!
	w3 := client.write(fixture_bytes('ccc'), 120)!
	gap := server.poll(w3.outgoing[0], 200)!
	assert gap.outgoing.len == 1
	gap_state := decode_packet(gap.outgoing[0])!
	assert gap_state.ack_nr == u16(1)
	assert gap_state.selective_ack() == [u8(2), 0, 0, 0], 'SACK for seq 4'
	first := server.poll(w1.outgoing[0], 210)!
	first_state := decode_packet(first.outgoing[0])!
	assert first_state.ack_nr == u16(2)
	assert first_state.selective_ack() == [u8(1), 0, 0, 0], 'SACK must still mark seq 4'
	fill := server.poll(w2.outgoing[0], 220)!
	fill_state := decode_packet(fill.outgoing[0])!
	assert fill_state.ack_nr == u16(4)
	assert fill_state.selective_ack().len == 0
	read := server.read(9, 230)!
	assert read.data.bytestr() == 'aaabbbccc'
}

fn test_timeout_doubles_deadline_before_rescheduling() ! {
	mut client, mut server := connected_pair(Config{}, 700)!
	w := client.write(fixture_bytes('retry'), 1300)!
	assert w.outgoing.len == 1
	deadline := w.next_timeout or { panic('no data timeout') }
	base_timeout := client.sender.timeout
	assert deadline == u64(1300) + base_timeout
	to := client.tick(deadline)!
	assert to.outgoing.len == 1
	original := decode_packet(w.outgoing[0])!
	resent := decode_packet(to.outgoing[0])!
	assert resent.seq_nr == original.seq_nr
	assert resent.payload == original.payload
	assert client.sender.timeout == base_timeout * 2
	assert client.sender.packet_size == 150
	next := to.next_timeout or { panic('no rescheduled timeout') }
	assert next == deadline + base_timeout * 2, 'next deadline must use doubled timeout: ${next}'
}

fn test_rtt_variance_minimum_timeout_and_karns_rule() ! {
	mut sender := new_sender(10, 1200, 65536)
	sender.track(.data, fixture_bytes('first'), 0)
	sender.acknowledge(10, []u8{}, 0, 1000000, true)!
	assert sender.rtt == 1000000
	assert sender.rtt_var == 500000
	assert sender.timeout == 3000000
	sender.track(.data, fixture_bytes('second'), 1000000)
	sender.acknowledge(11, []u8{}, 0, 3000000, true)!
	assert sender.rtt == 1125000
	assert sender.rtt_var == 625000
	assert sender.timeout == 3625000
	mut retry := new_sender(1, 1200, 65536)
	retry.track(.data, fixture_bytes('lost'), 0)
	retry.retransmit(1, 1000000) or { panic('missing packet') }
	retry.acknowledge(1, []u8{}, 0, 2000000, true)!
	assert !retry.has_rtt
	assert retry.timeout == 1000000
	retry.track(.data, fixture_bytes('quick'), 2000000)
	retry.acknowledge(2, []u8{}, 0, 2000010, true)!
	assert retry.timeout == min_timeout_us
}

fn test_sack_fast_retransmission_and_cumulative_ack_across_wrap() ! {
	mut sender := new_sender(65534, 1200, 65536)
	for _ in 0 .. 5 {
		sender.track(.data, [u8(7)], 0)
	}
	mask := make_sack(65533, [u16(65535), 0, 1])
	result := sender.acknowledge(65533, mask, 0, 1000, true)!
	assert result.valid
	assert result.retransmit == [u16(65534)]
	assert sender.in_flight == 2 * (header_size + 1)
	assert sender.payload_in_flight == 2
	assert sender.max_window == 1200
	duplicate := sender.acknowledge(65533, mask, 0, 2000, true)!
	assert duplicate.retransmit.len == 0
	sender.acknowledge(1, []u8{}, 0, 3000, true)!
	assert sender.sent.len == 1
	assert sender.sent[0].seq == 2
	assert sender.in_flight == header_size + 1
	sender.acknowledge(2, []u8{}, 0, 4000, true)!
	assert sender.sent.len == 0
	assert sender.in_flight == 0
}

fn test_data_and_window_updates_do_not_trigger_fast_retransmit() ! {
	mut client, mut server := connected_pair(Config{}, 400)!
	first := client.write(fixture_bytes('abc'), 100)!
	ack := server.poll(first.outgoing[0], 110)!
	client.poll(ack.outgoing[0], 120)!
	// Leave a packet in flight while the peer writes and drains its receive buffer.
	client.write(fixture_bytes('pending'), 130)!
	window := client.sender.max_window
	for i in 0 .. 3 {
		data := server.write([u8(1)], u64(140 + i))!
		reply := client.poll(data.outgoing[0], u64(150 + i))!
		assert reply.outgoing.len == 1
		assert decode_packet(reply.outgoing[0])!.kind == .state
		assert client.sender.duplicate_acks == 0
	}
	for i in 0 .. 3 {
		update := server.read(1, u64(160 + i))!
		reply := client.poll(update.output.outgoing[0], u64(170 + i))!
		assert reply.outgoing.len == 0
		assert client.sender.duplicate_acks == 0
	}
	assert client.sender.max_window == window
	// Repeating a pure ACK with the same window still signals loss.
	state := server.packet(.state, server.sender.next_seq, []u8{}, 180).encode()!
	for i in 0 .. 3 {
		reply := client.poll(state, u64(190 + i))!
		if i < 2 {
			assert reply.outgoing.len == 0
		} else {
			assert reply.outgoing.len == 1
			assert decode_packet(reply.outgoing[0])!.kind == .data
		}
	}
}

fn test_three_duplicate_acks_retransmit_only_once() ! {
	mut sender := new_sender(400, 1200, 65536)
	sender.track(.data, [u8(1)], 0)
	first := sender.acknowledge(399, []u8{}, 0, 1, true)!
	second := sender.acknowledge(399, []u8{}, 0, 2, true)!
	third := sender.acknowledge(399, []u8{}, 0, 3, true)!
	fourth := sender.acknowledge(399, []u8{}, 0, 4, true)!
	assert first.retransmit.len == 0
	assert second.retransmit.len == 0
	assert third.retransmit == [u16(400)]
	assert fourth.retransmit.len == 0
}

fn test_timeout_backoff_shrinks_new_packets_without_repackaging() {
	mut sender := new_sender(1, 1200, 65536)
	payload := []u8{len: 1000, init: 42}
	sender.track(.data, payload, 10)
	first_deadline := sender.next_timeout() or { panic('missing deadline') }
	assert first_deadline == 1000010
	sender.on_timeout()
	resent := sender.retransmit(1, first_deadline) or { panic('missing packet') }
	assert resent.payload == payload
	assert resent.seq == 1
	assert resent.transmissions == 2
	assert sender.packet_size == 150
	assert sender.max_window == 150
	assert sender.timeout == 2000000
	for _ in 0 .. 10 {
		sender.on_timeout()
	}
	assert sender.timeout == max_timeout_us
}

fn test_impossible_ack_cannot_release_data_and_stale_ack_is_ignored() ! {
	mut sender := new_sender(10, 1200, 65536)
	sender.track(.data, fixture_bytes('pending'), 100)
	if _ := sender.acknowledge(11, []u8{}, 0, 200, true) {
		assert false, 'unsent data was acknowledged'
	}
	stale := sender.acknowledge(8, []u8{}, 0, 200, true)!
	assert !stale.valid
	assert sender.payload_in_flight == 7
	outside := sender.acknowledge(9, make_sack(9, [u16(100)]), 0, 200, true)!
	assert outside.valid
	assert sender.payload_in_flight == 7
}

fn test_advertised_window_and_packet_count_bound() {
	mut sender := new_sender(1, 1200, 65536)
	assert sender.payload_limit() == 1180
	sender.peer_window = 10
	assert sender.payload_limit() == 10
	sender.track(.data, [u8(1), 2, 3, 4, 5], 0)
	assert sender.payload_limit() == 5
	sender.peer_window = 0
	assert sender.payload_limit() == 0
	sender.peer_window = 65535
	sender.max_window = 100000
	for _ in 1 .. max_sent_packets {
		sender.track(.data, [u8(1)], 0)
	}
	assert sender.payload_limit() == 0
}

fn test_delay_base_expires_and_compares_wrapped_timestamps() {
	mut sender := new_sender(1, 1200, 65536)
	first := sender.base_delay(1000, 0)
	second := sender.base_delay(1200, 60000000)
	third := sender.base_delay(1400, 121000000)
	fourth := sender.base_delay(1500, 181000000)
	assert first == 1000
	assert second == 1000
	assert third == 1200
	assert fourth == 1400
	mut wrapped := new_sender(1, 1200, 65536)
	wrapped.base_delay(0xfffffff0, 0)
	base := wrapped.base_delay(10, 1000000)
	assert base == 0xfffffff0
	assert timestamp_difference(10, base) == 26
}

fn test_delay_window_grows_below_target_and_shrinks_above_it() {
	mut sender := new_sender(1, 1200, 65536)
	sender.update_window(1200, 10000, 0)
	assert sender.max_window == 3000
	sender.update_window(1200, 300000, 1000000)
	assert sender.max_window == 2088
	assert sender.packet_size == 1200
}

fn fixture_bytes(text string) []u8 {
	// Conn.write, Sender.track and Receiver.accept copy any payload they retain.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_reassembly_duplicates_and_window_across_wrap() {
	mut receiver := Receiver{ capacity: 16, max_packet_payload: 8, ack: 65534 }
	second := Packet{ kind: .data, seq_nr: 0, payload: fixture_bytes('b') }
	accepted := receiver.accept(second)
	assert accepted
	assert receiver.ack == 65534
	assert receiver.sack() == [u8(1), 0, 0, 0]
	assert receiver.window() == 15
	duplicate := receiver.accept(second)
	assert !duplicate
	receiver.accept(Packet{ kind: .data, seq_nr: 65535, payload: fixture_bytes('a') })
	assert receiver.ack == 0
	assert receiver.sack().len == 0
	assert receiver.ready.bytestr() == 'ab'
	first := receiver.read(1)
	assert first.bytestr() == 'a'
	assert receiver.window() == 15
	last := receiver.read(100)
	assert last.bytestr() == 'b'
	assert receiver.window() == 16
	old := receiver.accept(Packet{ kind: .data, seq_nr: 65535, payload: fixture_bytes('a') })
	assert !old
}

fn test_receive_limits_and_far_future_packets_are_not_acked() {
	mut receiver := Receiver{ capacity: 3, ack: 1 }
	too_big := receiver.accept(Packet{ kind: .data, seq_nr: 2, payload: fixture_bytes('four') })
	assert !too_big
	far := receiver.accept(Packet{ kind: .data, seq_nr: 2019, payload: fixture_bytes('x') })
	assert !far
	assert receiver.ack == 1
	assert receiver.window() == 3
	receiver.accept(Packet{ kind: .data, seq_nr: 2, payload: fixture_bytes('abc') })
	assert receiver.window() == 0
	full := receiver.accept(Packet{ kind: .data, seq_nr: 3, payload: fixture_bytes('d') })
	assert !full
	assert receiver.ack == 2
	receiver.read(3)
	accepted := receiver.accept(Packet{ kind: .data, seq_nr: 3, payload: fixture_bytes('d') })
	assert accepted
}

fn test_out_of_order_fin_waits_for_gaps_and_excludes_later_data() {
	mut receiver := Receiver{ capacity: 32, max_packet_payload: 8, ack: 10 }
	receiver.accept(Packet{ kind: .data, seq_nr: 14, payload: fixture_bytes('discard') })
	receiver.accept(Packet{ kind: .fin, seq_nr: 13, payload: fixture_bytes('c') })
	assert !receiver.eof
	assert receiver.pending.len == 1
	assert receiver.buffered == 1
	receiver.accept(Packet{ kind: .data, seq_nr: 12, payload: fixture_bytes('b') })
	receiver.accept(Packet{ kind: .data, seq_nr: 11, payload: fixture_bytes('a') })
	assert receiver.eof
	assert receiver.ack == 13
	assert receiver.ready.bytestr() == 'abc'
	late := receiver.accept(Packet{ kind: .data, seq_nr: 14, payload: fixture_bytes('late') })
	assert !late
	duplicate_fin := receiver.accept(Packet{ kind: .fin, seq_nr: 13 })
	assert !duplicate_fin
	assert receiver.buffered == 3
}

fn test_out_of_order_buffer_reserves_capacity_for_missing_prefix() {
	mut receiver := Receiver{ capacity: 10, max_packet_payload: 5, ack: 1 }
	first := receiver.accept(Packet{ kind: .data, seq_nr: 3, payload: fixture_bytes('later') })
	assert first
	blocked := receiver.accept(Packet{ kind: .data, seq_nr: 4, payload: fixture_bytes('x') })
	assert !blocked
	assert receiver.buffered == 5
	missing := receiver.accept(Packet{ kind: .data, seq_nr: 2, payload: fixture_bytes('first') })
	assert missing
	assert receiver.ready.bytestr() == 'firstlater'
	assert receiver.pending.len == 0
	assert receiver.window() == 0
}

fn test_sack_literal_bit_order_and_sequence_wrap() {
	assert make_sack(100, [u16(102), 109, 110, 133]) == [u8(0x81), 1, 0, 0x80]
	assert make_sack(65534, [u16(0), 1, 31]) == [u8(3), 0, 0, 0x80]
	assert make_sack(100, [u16(100), 101, 99, 2118]) == []u8{}
}

fn test_every_representable_sack_bit_round_trips() {
	for ack in [u16(0), 65500] {
		for bit in 0 .. max_sack_bytes * 8 {
			seq := seq_add(ack, bit + 2)
			mask := make_sack(ack, [seq])
			assert mask.len % 4 == 0
			assert mask.len <= max_sack_bytes
			assert sack_contains(ack, mask, seq)
			assert !sack_contains(ack, mask, ack)
			assert !sack_contains(ack, mask, seq_add(ack, 1))
			assert !sack_contains(ack, mask, seq_add(seq, 1))
			assert !sack_contains(ack, mask, seq_add(seq, 65535))
		}
	}
}

fn test_literal_wire_vector() ! {
	wire := [u8(0x01), 0, 0x12, 0x34, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 0xde,
		0xad, 0xbe, 0xef]
	packet := decode_packet(wire)!
	assert packet.kind == .data
	assert packet.connection_id == 0x1234
	assert packet.timestamp == 0x01020304
	assert packet.timestamp_difference == 0x05060708
	assert packet.window_size == 0x090a0b0c
	assert packet.seq_nr == 0x0d0e
	assert packet.ack_nr == 0x0f10
	assert packet.payload == [u8(0xde), 0xad, 0xbe, 0xef]
	encoded := packet.encode()!
	assert encoded == wire
}

fn test_extension_chain_wire_vector_and_unknown_extensions() ! {
	wire := [u8(0x21), 42, 0x12, 0x34, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 4, 0, 0, 1, 0, 2, 1, 1, 0xaa,
		0, 4, 0x81, 1, 0, 0x80]
	packet := decode_packet(wire)!
	assert packet.extensions.len == 2
	assert packet.extensions[0] == Extension{ kind: 42, data: [u8(0xaa)] }
	assert packet.selective_ack() == [u8(0x81), 1, 0, 0x80]
	encoded := packet.encode()!
	assert encoded == wire
	for end in 0 .. wire.len {
		if _ := decode_packet(wire[..end]) {
			assert false, 'truncated extension chain accepted at ${end}'
		}
	}
}

fn test_malformed_headers_extensions_and_payloads() ! {
	// Construct an invalid discriminator only to exercise encoder validation.
	mut invalid_code := u8(PacketType.syn)
	invalid_code++
	invalid_kind := unsafe { PacketType(invalid_code) }
	if _ := (Packet{ kind: invalid_kind }).encode() {
		assert false, 'unknown packet type encoded'
	}
	valid := Packet{ kind: .state }.encode()!
	mut bad_header := valid.clone()
	for first in [u8(0x22), 0x51, 0xf1] {
		bad_header[0] = first
		if _ := decode_packet(bad_header) {
			assert false, 'bad type or version accepted'
		}
	}
	for length in [0, 1, 3, 5] {
		mut bad := []u8{len: valid.len + 2 + length}
		copy(mut bad, valid)
		bad[1] = 1
		bad[valid.len + 1] = u8(length)
		if _ := decode_packet(bad) {
			assert false, 'bad SACK length accepted'
		}
	}
	for kind in [PacketType.syn, .state, .reset] {
		if _ := (Packet{ kind: kind, payload: [u8(1)] }).encode() {
			assert false, 'control payload accepted'
		}
	}
	if _ := (Packet{ kind: .data }).encode() {
		assert false, 'empty DATA accepted'
	}
	if _ := (Packet{ kind: .state, extensions: [Extension{ kind: 0 }] }).encode() {
		assert false, 'terminator used as an extension type'
	}
	if _ := (Packet{
		kind:       .state
		extensions: [Extension{ kind: 1, data: [u8(0), 0, 0, 0] },
			Extension{ kind: 1, data: [u8(0), 0, 0, 0] }]
	}).encode() {
		assert false, 'duplicate SACK accepted'
	}
	mut excessive := []u8{cap: valid.len + 2 * (max_extensions + 1)}
	excessive << valid
	excessive[1] = 42
	for _ in 0 .. max_extensions {
		excessive << 42
		excessive << 0
	}
	excessive << 0
	excessive << 0
	if _ := decode_packet(excessive) {
		assert false, 'excessive extension chain accepted'
	}
}

fn test_packet_round_trips_and_decode_owns_bytes() ! {
	hello := 'hello'.bytes()
	for kind in [PacketType.data, .fin, .state, .reset, .syn] {
		packet := Packet{
			kind:          kind
			connection_id: 65535
			timestamp:     0xffffffff
			seq_nr:        65535
			payload:       if kind in [.data, .fin] { hello } else { []u8{} }
		}
		mut wire := packet.encode()!
		decoded := decode_packet(wire)!
		assert decoded == packet
		if wire.len > header_size {
			wire[header_size] = 0
			assert decoded.payload.bytestr() == 'hello'
		}
	}
}

fn test_sequence_ordering_and_wrap_for_every_sequence() {
	for n in 0 .. 65536 {
		seq := u16(n)
		assert seq_distance(seq, seq_add(seq, 1)) == 1
		assert seq_distance(seq, seq_add(seq, 65535)) == 65535
		assert seq_before(seq, seq_add(seq, 32767))
		assert !seq_before(seq_add(seq, 32767), seq)
		assert !seq_before(seq, seq)
		assert !seq_before(seq, seq_add(seq, 32768))
		assert !seq_before(seq_add(seq, 32768), seq)
	}
	assert seq_add(65535, 1) == 0
}

fn test_timestamp_wrap_and_saturating_deadlines() {
	assert timestamp_difference(10, 0xfffffff0) == 26
	assert delay_before(0xfffffff0, 10)
	assert !delay_before(10, 0xfffffff0)
	assert deadline_after(100, 500) == 600
	assert deadline_after(u64(0xfffffffffffffffe), 5) == u64(0xffffffffffffffff)
}
