module engine

import encoding.hex
import os

// RFC 9001 Appendix A: the Initial packets of a client and a server whose client
// chose the Destination Connection ID 8394c8f03e515708.

const quic_testdata = os.join_path(os.dir(@FILE), 'testdata', 'quic')
const quic_dcid = hex.decode('8394c8f03e515708') or { panic(err) }

fn qhex(s string) []u8 {
	return hex.decode(s) or { panic(err) }
}

fn qfile(name string) []u8 {
	return qhex(os.read_file(os.join_path(quic_testdata, name)) or { panic(err) }.trim_space())
}

fn test_initial_secrets_and_keys() {
	if !aesgcm_supported {
		return
	}
	mut cs := []u8{len: 32}
	mut ss := []u8{len: 32}
	assert C.viltrum_quic_initial(quic_dcid.data, u64(quic_dcid.len), cs.data, ss.data) == 0
	assert cs == qhex('c00cf151ca5be075ed0ebfb5c80323c42d6b7db67881289af4008f1f6c357aea')
	assert ss == qhex('3c199828fd139efd216c155ad844cc81fb82fa8d7446fa7d78be803acdda951b')
	for secret, want in {
		'c00cf151ca5be075ed0ebfb5c80323c42d6b7db67881289af4008f1f6c357aea': [
			'1f369613dd76d5467730efcbe3b1a22d',
			'fa044b2f42a3fd3b46fb255c',
			'9f50449e04a0e810283a1e9933adedd2',
		]
		'3c199828fd139efd216c155ad844cc81fb82fa8d7446fa7d78be803acdda951b': [
			'cf3a5331653c364c88f0f379b6067e37',
			'0ac1493ca1905853b0bba03e',
			'c206b8d9b9f0f37644430b490eeaa314',
		]
	} {
		mut key := []u8{len: 16}
		mut iv := []u8{len: 12}
		mut hp := []u8{len: 16}
		assert C.viltrum_quic_keys(qhex(secret).data, key.data, iv.data, hp.data) == 0
		assert key == qhex(want[0]) && iv == qhex(want[1]) && hp == qhex(want[2])
	}
}

// A.2: the client's Initial, sealed to the RFC's bytes, then opened back as a server
// opens it.
fn test_client_initial() {
	if !aesgcm_supported {
		return
	}
	mut client, mut server := quic_initial_keys(quic_dcid) or { panic('no keys') }
	defer {
		client.free()
		server.free()
	}
	// the header masks with: AES-ECB(hp, sample)
	mut mask := []u8{len: 16}
	C.viltrum_quic_mask(client.hp, qhex('d1b1c98dd7689fb8ec11d242b123dc9b').data, mask.data)
	assert mask[..5] == qhex('437b9aec36')
	head := qhex('c300000001088394c8f03e5157080000449e00000002')
	mut pkt := head.clone()
	pkt << qfile('rfc9001_a2_crypto.hex')
	pkt << []u8{len: 1162 - (pkt.len - head.len)} // PADDING
	pkt << []u8{len: 16}
	want := qfile('rfc9001_a2_packet.hex')
	assert pkt.len == want.len
	client.seal(mut pkt, 2, head.len, 4, 1162)
	assert pkt == want
	// opened: the header unmasked, the frames back
	got := client.open(mut pkt, pkt.len, 18, max_u64) or { panic('does not open') }
	assert got.pn == 2 && got.hdr_len == head.len && got.n == 1162
	assert pkt[..head.len] == head
	assert pkt[head.len..head.len + 245] == qfile('rfc9001_a2_crypto.hex')
	// one bit off anywhere: dropped
	for at in [0, 18, 30, 600, 1199] {
		mut bad := want.clone()
		bad[at] ^= 0x40
		assert client.open(mut bad, bad.len, 18, max_u64) == none
	}
	// and the server's keys do not open the client's packets
	mut other := want.clone()
	assert server.open(mut other, other.len, 18, max_u64) == none
}

// A.3: the server's Initial, with a 2-byte packet number.
fn test_server_initial() {
	if !aesgcm_supported {
		return
	}
	mut client, mut server := quic_initial_keys(quic_dcid) or { panic('no keys') }
	defer {
		client.free()
		server.free()
	}
	head := qhex('c1000000010008f067a5502a4262b50040750001')
	payload := qfile('rfc9001_a3_payload.hex')
	mut pkt := head.clone()
	pkt << payload
	pkt << []u8{len: 16}
	server.seal(mut pkt, 1, head.len, 2, payload.len)
	assert pkt == qfile('rfc9001_a3_packet.hex')
	// a client that has seen packet 0 in this space reads the 2-byte number as 1
	got := server.open(mut pkt, pkt.len, 18, 0) or { panic('does not open') }
	assert got.pn == 1 && got.n == payload.len && pkt[got.hdr_len..got.hdr_len + got.n] == payload
}

// RFC 9000 A.3's example and the window's edges.
fn test_packet_number_decoding() {
	assert C.viltrum_quic_decode_pn(0xa82f30ea, 0x9b32, 2) == 0xa82f9b32
	assert C.viltrum_quic_decode_pn(0, 1, 1) == 1
	assert C.viltrum_quic_decode_pn(0xff, 0x01, 1) == 0x101 // wrapped past the byte
	assert C.viltrum_quic_decode_pn(0x101, 0xff, 1) == 0xff // just behind
	assert C.viltrum_quic_decode_pn(10, 5, 4) == 5 // an old packet
}

// A stream's acked bytes move tx_base however the ACKs arrive: out of order, twice,
// and late for a copy sent again after tx_base passed it (which once left a range below
// tx_base at the front, so the stream never finished and MAX_STREAMS stopped).
fn test_stream_ack_moves_base() {
	mut st := QStream{}
	st.ack(1000, 500, false)
	assert st.tx_base == 0
	st.ack(0, 1000, false)
	assert st.tx_base == 1500 && st.acked.len == 0
	st.ack(200, 300, false) // a late ACK for a copy: below tx_base
	assert st.tx_base == 1500 && st.acked.len == 0
	st.ack(2000, 100, false)
	st.ack(1400, 200, false) // overlaps tx_base
	assert st.tx_base == 1600 && st.acked.len == 1
	st.ack(1600, 400, true)
	assert st.tx_base == 2100 && st.acked.len == 0 && st.fin_ack
}

fn test_range_add_merges() {
	mut a := []QRange{}
	range_add(mut a, 10, 20)
	range_add(mut a, 30, 40)
	range_add(mut a, 0, 5)
	assert a.len == 3 && a[0].lo == 0 && a[2].hi == 40
	range_add(mut a, 5, 30) // fills both gaps
	assert a.len == 1 && a[0].lo == 0 && a[0].hi == 40
}
