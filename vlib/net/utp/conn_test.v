module utp

// handshake drives a client and a server through SYN/STATE using caller supplied
// times and returns the client's final Output.
fn handshake(mut client &Conn, mut server &Conn, now_us i64) !Output {
	syn := client.start(now_us)!
	assert syn.outgoing.len == 1, 'start must emit exactly one SYN'
	srv := server.on_datagram(syn.outgoing[0].bytes, now_us)!
	assert srv.outgoing.len == 1, 'server must answer a SYN with one STATE'
	return client.on_datagram(srv.outgoing[0].bytes, now_us)!
}

fn test_handshake_and_bidirectional_data() ! {
	mut client := new_client(Config{ local_id: u16(100) })!
	mut server := new_server(Config{ local_id: u16(500) })!

	syn_out := client.start(i64(1000))!
	assert syn_out.outgoing.len == 1, 'client.start must emit exactly one SYN'
	syn := decode(syn_out.outgoing[0].bytes)!
	assert syn.typ == st_syn, 'the first datagram must be SYN'
	assert syn.connection_id == u16(100), 'the SYN must carry recv_id'
	assert syn.seq_nr == u16(1), 'the SYN must use sequence number 1'
	assert syn.timestamp == u32(1000), 'the SYN timestamp comes from now_us'

	srv_out := server.on_datagram(syn_out.outgoing[0].bytes, i64(1100))!
	assert srv_out.outgoing.len == 1, 'the server must answer SYN with one STATE'
	state := decode(srv_out.outgoing[0].bytes)!
	assert state.typ == st_state, 'the server reply must be STATE'
	assert state.connection_id == u16(100), 'the STATE must carry the SYN connection id'
	assert state.seq_nr == u16(500), 'the STATE must carry the server initial sequence'
	assert state.ack_nr == u16(1), 'the STATE must acknowledge the SYN'
	assert srv_out.events.len == 1, 'the server must emit one event'
	assert srv_out.events[0].kind == .connected, 'the server event must be connected'

	cli_out := client.on_datagram(srv_out.outgoing[0].bytes, i64(1200))!
	assert cli_out.events.len == 1, 'the client must emit one event'
	assert cli_out.events[0].kind == .connected, 'the client event must be connected'
	assert client.state == .connected, 'the client must be connected'
	assert server.state == .connected, 'the server must be connected'

	write_out := client.write('hello'.bytes(), i64(1300))!
	assert write_out.outgoing.len == 1, 'a short write must emit one DATA packet'
	data := decode(write_out.outgoing[0].bytes)!
	assert data.typ == st_data, 'a written packet must be DATA'
	assert data.connection_id == u16(101), 'client DATA must use send_id'
	assert data.seq_nr == u16(2), 'the first DATA must use sequence 2'
	assert data.ack_nr == u16(500), 'DATA must acknowledge the server STATE sequence'
	assert data.payload == 'hello'.bytes(), 'DATA must carry the written bytes'

	srv_data := server.on_datagram(write_out.outgoing[0].bytes, i64(1400))!
	assert srv_data.outgoing.len == 1, 'the server must ACK received DATA'
	ack := decode(srv_data.outgoing[0].bytes)!
	assert ack.typ == st_state, 'a DATA ACK must be STATE'
	assert ack.ack_nr == u16(2), 'the ACK must cover the received DATA sequence'
	if got := server.read() {
		assert got == 'hello'.bytes(), 'the server must read the exact payload'
	} else {
		assert false, 'the server must have readable data'
	}

	sw_out := server.write('world'.bytes(), i64(1500))!
	assert sw_out.outgoing.len == 1, 'a server write must emit one DATA packet'
	sd := decode(sw_out.outgoing[0].bytes)!
	assert sd.connection_id == u16(100), 'server DATA must use its send_id'
	assert sd.seq_nr == u16(501), 'server DATA must follow the STATE sequence'
	c_ack_out := client.on_datagram(sw_out.outgoing[0].bytes, i64(1600))!
	assert c_ack_out.outgoing.len == 1, 'the client must ACK server DATA'
	c_ack := decode(c_ack_out.outgoing[0].bytes)!
	assert c_ack.ack_nr == u16(501), 'the client ACK must cover the server DATA sequence'
	if got2 := client.read() {
		assert got2 == 'world'.bytes(), 'the client must read the server payload'
	} else {
		assert false, 'the client must have readable data'
	}
}

fn test_state_packets_do_not_consume_sequence_numbers() ! {
	mut client := new_client(Config{ local_id: u16(110) })!
	mut server := new_server(Config{ local_id: u16(510) })!
	_ := handshake(mut client, mut server, i64(2000))!
	before := client.seq_nr
	assert before == u16(2), 'the SYN is the only packet consumed before data'

	w := client.write('x'.bytes(), i64(2100))!
	assert w.outgoing.len == 1, 'the write must emit one DATA packet'
	after_write := client.seq_nr
	assert after_write == u16(3), 'DATA must consume exactly one sequence number'

	srv := server.on_datagram(w.outgoing[0].bytes, i64(2200))!
	// The server ACK is a bare STATE with no payload.
	assert srv.outgoing.len == 1, 'the server must emit an ACK'
	ack := decode(srv.outgoing[0].bytes)!
	assert ack.typ == st_state, 'the ACK must be STATE'
	_ := client.on_datagram(srv.outgoing[0].bytes, i64(2300))!
	assert client.seq_nr == after_write, 'a STATE packet must not advance seq_nr'
}

fn test_sack_reports_out_of_order_data() ! {
	mut client := new_client(Config{ local_id: u16(200) })!
	mut server := new_server(Config{ local_id: u16(600) })!
	_ := handshake(mut client, mut server, i64(2000))!

	w1 := client.write('aaa'.bytes(), i64(2100))!
	w2 := client.write('bbb'.bytes(), i64(2110))!
	w3 := client.write('ccc'.bytes(), i64(2120))!
	assert w1.outgoing.len == 1 && w2.outgoing.len == 1 && w3.outgoing.len == 1, 'each write must emit one DATA packet'

	// Deliver sequence 4 (the third packet) first: it must be buffered and SACKed.
	gap_out := server.on_datagram(w3.outgoing[0].bytes, i64(2200))!
	assert gap_out.outgoing.len == 1, 'the server must ACK a buffered packet'
	gap_ack := decode(gap_out.outgoing[0].bytes)!
	assert gap_ack.typ == st_state, 'the ACK for buffered data must be STATE'
	bits := sack_bitfield(&gap_ack)
	assert bits.len > 0, 'an out-of-order packet must produce a SACK extension'
	assert sacked(gap_ack.ack_nr, bits, u16(4)), 'the SACK must mark buffered sequence 4'

	// Sequence 2 is next expected; the gap still exists so a SACK is still sent.
	first_out := server.on_datagram(w1.outgoing[0].bytes, i64(2210))!
	assert first_out.outgoing.len == 1, 'the server must ACK the next expected packet'
	first_ack := decode(first_out.outgoing[0].bytes)!
	assert first_ack.ack_nr == u16(2), 'the cumulative ACK must advance to 2'
	first_bits := sack_bitfield(&first_ack)
	assert first_bits.len > 0, 'a remaining gap must keep the SACK extension'
	assert sacked(first_ack.ack_nr, first_bits, u16(4)), 'the SACK must still mark sequence 4'

	// Sequence 3 fills the gap and drains the buffered packet.
	fill_out := server.on_datagram(w2.outgoing[0].bytes, i64(2220))!
	assert fill_out.outgoing.len == 1, 'the server must ACK the filling packet'
	fill_ack := decode(fill_out.outgoing[0].bytes)!
	assert fill_ack.ack_nr == u16(4), 'the cumulative ACK must advance to 4 after draining'

	if a := server.read() {
		assert a == 'aaa'.bytes(), 'the first payload must be delivered first'
	} else {
		assert false, 'the first payload must be readable'
	}
	if b := server.read() {
		assert b == 'bbb'.bytes(), 'the second payload must be delivered second'
	} else {
		assert false, 'the second payload must be readable'
	}
	if c := server.read() {
		assert c == 'ccc'.bytes(), 'the buffered payload must be delivered last'
	} else {
		assert false, 'the buffered payload must be readable'
	}
}

fn test_retransmission_on_timeout() ! {
	mut client := new_client(Config{ local_id: u16(300) })!
	mut server := new_server(Config{ local_id: u16(700) })!
	_ := handshake(mut client, mut server, i64(1000))!

	w := client.write('retry'.bytes(), i64(1300))!
	assert w.outgoing.len == 1, 'the write must emit one DATA packet'
	assert w.next_timeout != none, 'inflight data must schedule a timeout'

	to := client.on_timeout(i64(1301300))!
	assert to.outgoing.len >= 1, 'a due packet must be retransmitted on timeout'
	rt := decode(to.outgoing[0].bytes)!
	assert rt.typ == st_data, 'a retransmission must be DATA'
	assert rt.seq_nr == u16(2), 'a retransmission must reuse the original sequence'
	assert rt.payload == 'retry'.bytes(), 'a retransmission must carry the original payload'
}

fn test_fin_and_reset_close() ! {
	mut client := new_client(Config{ local_id: u16(400) })!
	mut server := new_server(Config{ local_id: u16(800) })!
	_ := handshake(mut client, mut server, i64(1000))!

	fin_out := client.close(i64(1300))!
	assert fin_out.outgoing.len == 1, 'close must emit exactly one FIN'
	fin := decode(fin_out.outgoing[0].bytes)!
	assert fin.typ == st_fin, 'close must emit ST_FIN'
	assert fin.seq_nr == u16(2), 'FIN must use the next sequence number'
	assert client.state == .closing, 'close must enter the closing state'

	srv_fin := server.on_datagram(fin_out.outgoing[0].bytes, i64(1400))!
	assert srv_fin.outgoing.len == 1, 'an incoming FIN must be acknowledged'
	assert srv_fin.events.len >= 2, 'FIN must emit eof then closed when no data is pending'
	assert srv_fin.events[0].kind == .eof, 'the first FIN event must be eof'
	assert srv_fin.events[1].kind == .closed, 'the second FIN event must be closed'
	assert server.state == .closed, 'the FIN receiver must be closed'

	reset_out := server.reset(i64(1500))!
	assert reset_out.outgoing.len == 1, 'reset must emit exactly one datagram'
	rst := decode(reset_out.outgoing[0].bytes)!
	assert rst.typ == st_reset, 'reset must emit ST_RESET'
	assert rst.connection_id == u16(400), 'RESET must carry the server send_id'

	cli_rst := client.on_datagram(reset_out.outgoing[0].bytes, i64(1600))!
	assert cli_rst.events.len == 1, 'RESET must emit one event'
	assert cli_rst.events[0].kind == .reset, 'RESET must emit the reset event'
	assert client.state == .closed, 'RESET must close the connection'
}

fn test_wrong_connection_id_is_rejected() ! {
	mut client := new_client(Config{ local_id: u16(900) })!
	mut bad := new_state(u16(999), u16(1), u16(1), u32(100))
	wire := encode(&bad)!
	mut rejected := false
	_ := client.on_datagram(wire, i64(1000)) or {
		rejected = true
		Output{}
	}
	assert rejected, 'an incoming datagram with the wrong connection id must error'
}

fn has_event(events []Event, kind EventKind) bool {
	for ev in events {
		if ev.kind == kind {
			return true
		}
	}
	return false
}

fn test_reply_delay_uses_the_wire_timestamp_modulo_2_32() ! {
	mut client := new_client(Config{ local_id: u16(1000) })!
	mut server := new_server(Config{ local_id: u16(2000) })!
	base := i64(1_700_000_000_000_000)
	syn := client.start(base)!
	reply := server.on_datagram(syn.outgoing[0].bytes, base + i64(1000))!
	assert reply.outgoing.len == 1, 'the SYN must be acknowledged'
	state := decode(reply.outgoing[0].bytes)!
	assert state.timestamp_diff == u32(1000), 'delay must come from the wrapped timestamp: ${state.timestamp_diff}'
	assert server.sender.reply_micro_us == i64(1000), 'our own delay sample must survive'
}

fn test_a_zero_peer_window_blocks_new_data() ! {
	mut client := new_client(Config{ local_id: u16(1100) })!
	mut server := new_server(Config{ local_id: u16(2100) })!
	_ := handshake(mut client, mut server, i64(1000))!
	client.peer_window = u32(0)
	blocked := client.write('x'.bytes(), i64(1100))!
	assert blocked.outgoing.len == 0, 'a full peer receive window must stop sends'
	client.peer_window = u32(1400)
	allowed := client.write('x'.bytes(), i64(1200))!
	assert allowed.outgoing.len == 1, 'advertised space must allow one packet'
}

fn test_out_of_order_fin_waits_for_the_missing_data() ! {
	mut client := new_client(Config{ local_id: u16(3000) })!
	mut server := new_server(Config{ local_id: u16(4000) })!
	_ := handshake(mut client, mut server, i64(1000))!
	client_to_server := client.send_id

	third_packet := new_data(client_to_server, u16(3), u16(4000), u32(89600), [u8(3)])
	third := encode(&third_packet)!
	gap_out := server.on_datagram(third, i64(1100))!
	assert !has_event(gap_out.events, .eof), 'a gap must not be treated as EOF'

	fin_packet := new_fin(client_to_server, u16(4), u16(4000), u32(89600))
	fin := encode(&fin_packet)!
	fin_out := server.on_datagram(fin, i64(1200))!
	assert !has_event(fin_out.events, .eof), 'an out-of-order FIN must not signal EOF yet'
	assert !has_event(fin_out.events, .closed), 'an out-of-order FIN must not close yet'

	second_packet := new_data(client_to_server, u16(2), u16(4000), u32(89600), [u8(2)])
	second := encode(&second_packet)!
	filled := server.on_datagram(second, i64(1300))!
	assert server.receiver.ack_nr == u16(4), 'the FIN sequence must be acknowledged: ${server.receiver.ack_nr}'
	assert !has_event(filled.events, .eof), 'buffered payload must be read before EOF'

	_ = server.read() or { []u8{} }
	_ = server.read() or { []u8{} }
	drained := server.write([]u8{}, i64(1400))!
	assert has_event(drained.events, .eof), 'EOF must be delivered after the payloads'
	assert has_event(drained.events, .closed), 'the connection must close after EOF'
}

fn test_syn_is_retransmitted_until_answered() ! {
	mut client := new_client(Config{ local_id: u16(5000), max_retransmits: 3 })!
	out := client.start(i64(1000))!
	if deadline := out.next_timeout {
		assert deadline == i64(1_001_000), 'a SYN must arm a timeout: ${deadline}'
	} else {
		assert false, 'a SYN must arm a timeout'
	}
	retry := client.on_timeout(i64(1_001_000))!
	assert retry.outgoing.len == 1, 'a lost SYN must be retried'
	assert decode(retry.outgoing[0].bytes)!.typ == st_syn, 'the retry must be a SYN'
	assert client.control_retries == 1, 'the retry must be counted'
}

fn test_active_close_completes_when_the_fin_is_acked() ! {
	mut client := new_client(Config{ local_id: u16(6000) })!
	mut server := new_server(Config{ local_id: u16(7000) })!
	_ := handshake(mut client, mut server, i64(1000))!
	fin_out := client.close(i64(2000))!
	assert decode(fin_out.outgoing[0].bytes)!.typ == st_fin
	ack_packet := new_state(client.recv_id, u16(7000), u16(2), u32(89600))
	ack := encode(&ack_packet)!
	ack_out := client.on_datagram(ack, i64(2100))!
	assert has_event(ack_out.events, .closed), 'the active closer must learn its FIN was ACKed'
	assert client.state == .closed, 'the closing side must finish'
}

fn test_close_assigns_fin_after_queued_data() ! {
	mut client := new_client(Config{ local_id: u16(1200), mtu: 100 })!
	mut server := new_server(Config{ local_id: u16(2200), mtu: 100 })!
	_ := handshake(mut client, mut server, i64(1000))!

	// Four 100-byte packets fill the initial congestion window; 200 bytes stay queued.
	written := client.write('x'.repeat(600).bytes(), i64(1100))!
	assert written.outgoing.len == 4, 'four packets must fill the initial window: ${written.outgoing.len}'
	assert client.pending.len == 200, 'the remainder must stay queued: ${client.pending.len}'

	fin_out := client.close(i64(1200))!
	ack := new_state(client.recv_id, u16(2200), u16(5), u32(6400))
	acked := client.on_datagram(encode(&ack)!, i64(1300))!

	mut data_seqs := []u16{}
	mut fin_seq := u16(0)
	mut fin_index := -1
	mut index := 0
	for out in [written, fin_out, acked] {
		for d in out.outgoing {
			p := decode(d.bytes)!
			if p.typ == st_fin {
				fin_seq = p.seq_nr
				fin_index = index
			} else {
				data_seqs << p.seq_nr
			}
			index++
		}
	}
	assert fin_seq == u16(8), 'FIN must follow the six DATA sequence numbers: ${fin_seq}'
	assert fin_index == index - 1, 'FIN must be the last packet on the wire'
	for seq in data_seqs {
		assert seq < fin_seq, 'DATA sequence ${seq} must precede the FIN'
	}

	mut rejected := false
	_ := client.write('z'.bytes(), i64(1400)) or {
		rejected = true
		Output{}
	}
	assert rejected, 'a write after close must not extend the stream'
}

fn test_server_reanswers_a_retransmitted_opening_syn() ! {
	mut client := new_client(Config{ local_id: u16(1300), max_retransmits: 3 })!
	mut server := new_server(Config{ local_id: u16(2300) })!
	syn_out := client.start(i64(1000))!
	wire := syn_out.outgoing[0].bytes.clone()
	first := server.on_datagram(wire, i64(1100))!
	assert first.outgoing.len == 1, 'the first SYN must be answered'
	first_state := decode(first.outgoing[0].bytes)!

	// The STATE reply is lost; the client retries the original SYN verbatim.
	retry := server.on_datagram(wire, i64(2000)) or {
		panic('the duplicate opening SYN was rejected: ${err}')
	}
	assert retry.outgoing.len == 1, 'the duplicate SYN must be answered again'
	resent := decode(retry.outgoing[0].bytes)!
	assert resent.typ == st_state, 'the retry reply must be STATE'
	assert resent.connection_id == u16(1300), 'the retry reply must use the SYN connection id'
	assert server.state == .connected, 'the established state must survive the retry'
	assert server.seq_nr == first_state.seq_nr + u16(1), 'the retry must not reinitialize the send sequence'
	assert server.receiver.ack_nr == u16(1), 'the retry must not reinitialize the receive stream'
}

fn test_on_timeout_applies_data_backoff_before_rescheduling() ! {
	mut client := new_client(Config{ local_id: u16(1400), mtu: 100 })!
	mut server := new_server(Config{ local_id: u16(2400), mtu: 100 })!
	_ := handshake(mut client, mut server, i64(1000))!

	w := client.write('retry'.bytes(), i64(1300))!
	assert w.outgoing.len == 1, 'the write must emit one DATA packet'
	base_timeout := client.sender.effective_timeout_us()
	assert base_timeout == initial_timeout_us, 'no timeout has happened yet'

	deadline := i64(1300) + base_timeout
	to := client.on_timeout(deadline)!
	assert to.outgoing.len == 1, 'the due packet must be retransmitted'
	assert client.sender.backoff == 1, 'a data timeout must increase the backoff'
	assert client.sender.packet_size == min_packet_size, 'a timeout must probe with the minimum packet'
	assert client.sender.max_window == i64(200), 'a timeout must halve the congestion window'
	if next := to.next_timeout {
		assert next == deadline + 2 * base_timeout, 'the next deadline must use the doubled timeout: ${next}'
	} else {
		assert false, 'a retransmitted packet must schedule another deadline'
	}
}

fn test_syn_advertises_window_and_server_writes_first() ! {
	mut client := new_client(Config{ local_id: u16(1500), mtu: 100 })!
	mut server := new_server(Config{ local_id: u16(2500), mtu: 100 })!
	syn_out := client.start(i64(1000))!
	syn := decode(syn_out.outgoing[0].bytes)!
	assert syn.window_size == u32(client.receiver.remaining_bytes()), 'the SYN must advertise the real receive window'
	assert syn.window_size > 0, 'an empty receive buffer must advertise space'

	srv := server.on_datagram(syn_out.outgoing[0].bytes, i64(1100))!
	assert server.peer_window == syn.window_size, 'the server must copy the advertised window'
	_ := client.on_datagram(srv.outgoing[0].bytes, i64(1200))!

	// No client data has been sent: the server is the first application sender.
	first := server.write('first'.bytes(), i64(1300))!
	assert first.outgoing.len == 1, 'the server must be able to write first: ${first.outgoing.len}'
	assert decode(first.outgoing[0].bytes)!.payload == 'first'.bytes(), 'the first write must carry its payload'
}

fn test_window_update_follows_reader_drain() ! {
	mut client := new_client(Config{
		local_id:               u16(1600)
		mtu:                    100
		receive_buffer_packets: 2
	})!
	mut server := new_server(Config{ local_id: u16(2600), mtu: 100 })!
	_ := handshake(mut client, mut server, i64(1000))!

	first := new_data(u16(1600), u16(2601), u16(1), u32(0), 'a'.repeat(100).bytes())
	second := new_data(u16(1600), u16(2602), u16(1), u32(0), 'b'.repeat(100).bytes())
	_ := client.on_datagram(encode(&first)!, i64(1300))!
	filled := client.on_datagram(encode(&second)!, i64(1400))!
	assert client.receiver.ready.len == 2, 'two ordered packets must be ready'
	assert client.receiver.remaining_bytes() == 0, 'unread ready bytes must consume the window'
	assert decode(filled.outgoing[0].bytes)!.window_size == u32(0), 'the ACK must advertise the consumed window'

	_ = client.read() or { panic('the first payload must be readable') }
	_ = client.read() or { panic('the second payload must be readable') }
	upd := client.write([]u8{}, i64(1500))!
	assert upd.outgoing.len == 1, 'draining the receiver must schedule a window update'
	update := decode(upd.outgoing[0].bytes)!
	assert update.typ == st_state, 'the window update must be a bare STATE'
	assert update.window_size == u32(200), 'the update must advertise the freed capacity: ${update.window_size}'
}
