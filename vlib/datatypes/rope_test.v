module datatypes

fn test_rope_empty_state_and_errors() ! {
	mut rope := new_rope('')
	assert rope.len() == 0
	assert rope.is_empty()
	assert rope.to_string() == ''
	rope.append('')
	rope.insert(0, '')!
	assert rope.is_empty()

	if _ := rope.insert(-1, 'x') {
		return error('expected negative insert position to fail')
	} else {
		assert err.msg() == 'datatypes: Rope insert position -1 is out of bounds for length 0'
	}
	if _ := rope.insert(1, 'x') {
		return error('expected out-of-range insert position to fail')
	} else {
		assert err.msg() == 'datatypes: Rope insert position 1 is out of bounds for length 0'
	}
	if _ := rope.delete(-1, 1) {
		return error('expected negative delete position to fail')
	} else {
		assert err.msg() == 'datatypes: Rope delete range [-1, 0) is out of bounds for length 0'
	}
	if _ := rope.delete(0, -1) {
		return error('expected negative delete length to fail')
	} else {
		assert err.msg() == 'datatypes: Rope delete range [0, -1) is out of bounds for length 0'
	}
	if _ := rope.delete(0, 1) {
		return error('expected out-of-range delete to fail')
	} else {
		assert err.msg() == 'datatypes: Rope delete range [0, 1) is out of bounds for length 0'
	}
	assert rope.is_empty()

	rope.insert(0, 'abc')!
	assert rope.len() == 3
	assert rope.to_string() == 'abc'
	rope.delete(1, 0)!
	assert rope.to_string() == 'abc'
	rope.delete(0, 3)!
	assert rope.is_empty()
	assert rope.to_string() == ''
	rope.insert(0, 'again')!
	assert rope.to_string() == 'again'
}

fn test_rope_insert_delete_and_append() ! {
	mut rope := new_rope('Hello world')
	assert rope.len() == 11
	assert !rope.is_empty()
	rope.insert(0, '>> ')!
	assert rope.to_string() == '>> Hello world'
	rope.insert(8, ' dear')!
	assert rope.to_string() == '>> Hello dear world'
	rope.append('!')
	assert rope.to_string() == '>> Hello dear world!'
	assert rope.len() == 20

	rope.delete(0, 3)!
	assert rope.to_string() == 'Hello dear world!'
	rope.delete(5, 5)!
	assert rope.to_string() == 'Hello world!'
	rope.delete(5, 1)!
	assert rope.to_string() == 'Helloworld!'
	rope.insert(5, ' ')!
	assert rope.to_string() == 'Hello world!'

	// Invalid edits leave the rope unchanged.
	if _ := rope.insert(100, 'x') {
		return error('expected invalid insert to fail')
	} else {
		assert err.msg() == 'datatypes: Rope insert position 100 is out of bounds for length 12'
	}
	if _ := rope.delete(10, 5) {
		return error('expected invalid delete to fail')
	} else {
		assert err.msg() == 'datatypes: Rope delete range [10, 15) is out of bounds for length 12'
	}
	assert rope.to_string() == 'Hello world!'
}

fn test_rope_unicode_bytes_roundtrip() ! {
	mut rope := new_rope('Привет')
	assert rope.len() == 12
	assert rope.to_string() == 'Привет'
	rope.insert(12, ' мир')!
	assert rope.to_string() == 'Привет мир'
	// Each Cyrillic letter is two UTF-8 bytes; delete the first letter.
	rope.delete(0, 2)!
	assert rope.to_string() == 'ривет мир'
	rope.insert(0, 'П')!
	assert rope.to_string() == 'Привет мир'
}

fn test_rope_many_edits_match_reference() ! {
	mut rope := new_rope('seed')
	mut reference := 'seed'
	for step in 0 .. 120 {
		pos := (step * 17) % (reference.len + 1)
		text := 'x${step % 10}'
		rope.insert(pos, text)!
		reference = reference[..pos] + text + reference[pos..]
		assert rope.len() == reference.len
		assert rope.to_string() == reference
		if reference.len > 10 && step % 2 == 0 {
			del_pos := (step * 7) % (reference.len - 3)
			del_len := (step % 4) + 1
			rope.delete(del_pos, del_len)!
			reference = reference[..del_pos] + reference[del_pos + del_len..]
			assert rope.len() == reference.len
			assert rope.to_string() == reference
		}
	}
	assert rope.to_string() == reference
	if reference.len > 0 {
		rope.delete(0, reference.len)!
	}
	assert rope.is_empty()
	assert rope.to_string() == ''
	rope.append('fresh')
	assert rope.to_string() == 'fresh'
}

fn test_rope_delete_and_reinsert_reuses_nodes() ! {
	mut rope := new_rope('abcdefghij')
	for i in 0 .. 20 {
		text := '${i}'
		rope.insert(0, text)!
		rope.delete(0, text.len)!
		assert rope.to_string() == 'abcdefghij'
	}
	rope.insert(4, '----')!
	assert rope.to_string() == 'abcd----efghij'
	rope.delete(2, 6)!
	assert rope.to_string() == 'abefghij'
	rope.insert(2, 'XY')!
	assert rope.to_string() == 'abXYefghij'
	rope.delete(0, rope.len())!
	assert rope.is_empty()
	rope.insert(0, 'fresh')!
	assert rope.to_string() == 'fresh'
}
