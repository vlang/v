module websocket

fn test_new_uuid_v4_format() ! {
	id := new_uuid_v4()!
	assert id.len == 36
	assert id[8] == `-` && id[13] == `-` && id[18] == `-` && id[23] == `-`
	assert id[14] == `4`
	assert id[19] in [`8`, `9`, `a`, `b`]
	assert new_uuid_v4()! != id
}

fn test_get_nonce_length_and_charset() ! {
	n := get_nonce(16)!
	assert n.len == 16
	for c in n {
		assert c.is_alnum()
	}
}
