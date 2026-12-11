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
	mut to_right := true
	mut now := start_time
	for _ in 0 .. 10000 {
		if datagrams.len == 0 {
			return now
		}
		mut next := [][]u8{}
		for datagram in datagrams {
			now += 100
			result := if to_right { right.poll(datagram, now)! } else { left.poll(datagram, now)! }
			next << result.outgoing
		}
		datagrams = next.clone()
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
	first := server.write('first'.bytes(), 100)!
	first_packet := decode_packet(first.outgoing[0])!
	assert first_packet.seq_nr == 65535
	mut now := exchange(mut server, mut client, first, 100)!
	second := server.write('second'.bytes(), now + 100)!
	second_packet := decode_packet(second.outgoing[0])!
	assert second_packet.seq_nr == 0
	now = exchange(mut server, mut client, second, now + 100)!
	read := client.read(100, now + 100)!
	assert read.data.bytestr() == 'firstsecond'
	now = exchange(mut client, mut server, read.output, now + 100)!
	data := client.write('reply'.bytes(), now + 100)!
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
	mut received := first.data.clone()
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
	valid := client.write('still connected'.bytes(), 300)!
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
	mut at_server := []u8{}
	mut at_client := []u8{}
	mut now := u64(100)
	for step in 0 .. 10000 {
		now += 10000
		network.enqueue(client.tick(now)!, true, now)
		network.enqueue(server.tick(now)!, false, now)
		in_flight := network.packets.clone()
		network.packets = []SimulatedDatagram{}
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
	mut data_seqs := []u16{}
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
	first := server.write('first'.bytes(), 1200)!
	assert first.outgoing.len == 1, 'server-first write must emit immediately'
}

fn test_state_sack_reports_out_of_order_gap() ! {
	mut client, mut server := connected_pair(Config{}, 600)!
	w1 := client.write('aaa'.bytes(), 100)!
	w2 := client.write('bbb'.bytes(), 110)!
	w3 := client.write('ccc'.bytes(), 120)!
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
	w := client.write('retry'.bytes(), 1300)!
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
