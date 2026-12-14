module quic

const reset_test_token = []u8{len: 16, init: 0x42}
const reset_test_cid = [u8(1), 2, 3]

fn test_record_token_rejects_wrong_length() {
	mut t := new_stateless_reset_tracker()
	candidate := []u8{len: 17, init: 0x99}
	lengths := [3, 15, 17]!
	for n in lengths {
		t.record_token(reset_test_cid, candidate[..n]) or {
			assert err.msg().contains('16 bytes')
			continue
		}
		assert false, 'accepted a ${n}-byte token'
	}
}

fn test_is_stateless_reset_recognized_only_via_a_matching_token() {
	mut t := new_stateless_reset_tracker()
	cid := [u8(0xaa), 0xbb, 0xcc, 0xdd]
	t.record_token(cid, reset_test_token)!

	mut datagram := []u8{len: 40, init: 0x99}
	assert !t.is_stateless_reset(cid, datagram)
	token_start := datagram.len - reset_test_token.len
	copy(mut datagram[token_start..], reset_test_token)
	assert t.is_stateless_reset(cid, datagram)
	assert !t.is_stateless_reset(reset_test_cid, datagram)

	// Only the trailing bytes matter, and every byte must match.
	datagram[0] ^= 1
	assert t.is_stateless_reset(cid, datagram)
	for i in token_start .. datagram.len {
		datagram[i] ^= 1
		assert !t.is_stateless_reset(cid, datagram), 'matched with a changed byte at index ${i}'
		datagram[i] ^= 1
	}
	assert t.is_stateless_reset(cid, datagram)

	t.forget_token(cid)
	assert !t.is_stateless_reset(cid, datagram)
}

fn test_is_stateless_reset_false_for_datagram_shorter_than_a_token() {
	mut t := new_stateless_reset_tracker()
	t.record_token(reset_test_cid, reset_test_token)!
	assert !t.is_stateless_reset(reset_test_cid, reset_test_token[..10])
	assert !t.is_stateless_reset(reset_test_cid, reset_test_token[..15])
	assert t.is_stateless_reset(reset_test_cid, reset_test_token)
}
