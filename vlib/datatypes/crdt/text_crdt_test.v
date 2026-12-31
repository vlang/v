module crdt

fn test_text_crdt_initial_state_and_errors() ! {
	mut text := new_text_crdt()
	assert text.id().len > 0
	assert text.len() == 0
	assert text.is_empty()
	assert text.to_string() == ''

	mut named := new_text_crdt_with_id('node_a')
	assert named.id() == 'node_a'
	assert named.is_empty()
	named.insert(0, '')!
	assert named.is_empty()

	if _ := named.insert(-1, 'a') {
		return error('expected negative insert index to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT insert index -1 out of bounds for length 0'
	}
	if _ := named.insert(1, 'a') {
		return error('expected out-of-range insert index to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT insert index 1 out of bounds for length 0'
	}
	if _ := named.insert(1, '') {
		return error('expected out-of-range empty insert to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT insert index 1 out of bounds for length 0'
	}
	named.delete(0, 0)!
	if _ := named.delete(-1, 1) {
		return error('expected negative delete index to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT delete range [-1, 0) is out of bounds for length 0'
	}
	if _ := named.delete(0, -1) {
		return error('expected negative delete length to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT delete range [0, -1) is out of bounds for length 0'
	}
	if _ := named.delete(0, 1) {
		return error('expected out-of-range delete length to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT delete range [0, 1) is out of bounds for length 0'
	}
	assert named.is_empty()
}

fn test_text_crdt_insert_delete_and_unicode() ! {
	mut text := new_text_crdt_with_id('node_a')
	text.insert(0, 'Hello')!
	assert text.to_string() == 'Hello'
	assert text.len() == 5

	text.insert(5, ' world')!
	assert text.to_string() == 'Hello world'
	text.insert(0, '>> ')!
	assert text.to_string() == '>> Hello world'
	text.insert(3, 'V ')!
	assert text.to_string() == '>> V Hello world'
	assert text.len() == 16

	text.delete(3, 2)!
	assert text.to_string() == '>> Hello world'
	text.delete(0, 3)!
	assert text.to_string() == 'Hello world'
	text.delete(11, 0)!
	text.insert(11, '')!
	assert text.to_string() == 'Hello world'

	// Rune indices stay valid for multi-byte UTF-8 characters.
	mut unicode_text := new_text_crdt_with_id('node_u')
	unicode_text.insert(0, 'Привет')!
	assert unicode_text.len() == 6
	assert unicode_text.to_string() == 'Привет'
	unicode_text.insert(3, '😀')!
	assert unicode_text.len() == 7
	assert unicode_text.to_string() == 'При😀вет'
	unicode_text.delete(1, 2)!
	assert unicode_text.len() == 5
	assert unicode_text.to_string() == 'П😀вет'
}

fn test_text_crdt_delete_range_errors_keep_text() ! {
	mut text := new_text_crdt_with_id('node_a')
	text.insert(0, 'abcdef')!

	if _ := text.insert(-1, 'x') {
		return error('expected negative insert index to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT insert index -1 out of bounds for length 6'
	}
	if _ := text.insert(7, 'x') {
		return error('expected out-of-range insert index to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT insert index 7 out of bounds for length 6'
	}
	if _ := text.delete(6, 1) {
		return error('expected delete beyond end to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT delete range [6, 7) is out of bounds for length 6'
	}
	if _ := text.delete(5, 2) {
		return error('expected delete crossing end to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT delete range [5, 7) is out of bounds for length 6'
	}
	if _ := text.delete(-1, 2) {
		return error('expected negative delete index to fail')
	} else {
		assert err.msg() == 'crdt: TextCRDT delete range [-1, 1) is out of bounds for length 6'
	}
	assert text.to_string() == 'abcdef'
	assert text.len() == 6
	text.delete(6, 0)!
	assert text.to_string() == 'abcdef'
}

fn test_text_crdt_insert_after_deleted_range() ! {
	mut text := new_text_crdt_with_id('node_a')
	text.insert(0, 'abcd')!
	text.delete(1, 2)!
	assert text.to_string() == 'ad'
	text.insert(1, 'XY')!
	assert text.to_string() == 'aXYd'
	text.insert(4, '!')!
	assert text.to_string() == 'aXYd!'
	text.delete(1, 3)!
	assert text.to_string() == 'a!'
}

fn test_text_crdt_concurrent_inserts_converge() ! {
	mut a := new_text_crdt_with_id('node_a')
	mut b := new_text_crdt_with_id('node_b')
	a.insert(0, 'base')!
	b.merge(&a)
	a.insert(4, '_a')!
	b.insert(4, '_b')!

	mut ab := new_text_crdt_with_id('observer_ab')
	ab.merge(&a)
	ab.merge(&b)
	mut ba := new_text_crdt_with_id('observer_ba')
	ba.merge(&b)
	ba.merge(&a)
	assert ab == ba
	assert ab.to_string() == ba.to_string()
	assert ab.to_string() == 'base_b_a'
	assert ab.len() == 8
}

fn test_text_crdt_merge_laws() ! {
	mut a := new_text_crdt_with_id('node_a')
	mut b := new_text_crdt_with_id('node_b')
	mut c := new_text_crdt_with_id('node_c')
	a.insert(0, 'a')!
	b.insert(0, 'b')!
	c.insert(0, 'c')!

	mut left := new_text_crdt_with_id('left')
	left.merge(&a)
	left.merge(&b)
	left.merge(&c)

	mut bc := new_text_crdt_with_id('bc')
	bc.merge(&b)
	bc.merge(&c)
	mut right := new_text_crdt_with_id('right')
	right.merge(&a)
	right.merge(&bc)
	assert left == right
	assert left.to_string() == 'cba'

	mut idempotent := new_text_crdt_with_id('idempotent')
	idempotent.merge(&left)
	idempotent.merge(&left)
	assert idempotent == left

	mut copy := new_text_crdt_with_id('copy')
	copy.merge(&left)
	assert copy == left
	assert copy.id() == 'copy'
	mut empty := new_text_crdt_with_id('empty_observer')
	copy.merge(&empty)
	assert copy == left
}

fn test_text_crdt_delete_survives_merge_and_keeps_anchor() ! {
	mut a := new_text_crdt_with_id('node_a')
	mut b := new_text_crdt_with_id('node_b')
	a.insert(0, 'base')!
	b.merge(&a)
	a.delete(1, 2)!
	assert a.to_string() == 'be'
	b.insert(2, 'X')!

	a.merge(&b)
	b.merge(&a)
	assert a == b
	assert a.to_string() == 'bXe'
	assert b.to_string() == 'bXe'
}

fn test_text_crdt_concurrent_delete_and_insert_unicode() ! {
	mut a := new_text_crdt_with_id('node_a')
	mut b := new_text_crdt_with_id('node_b')
	a.insert(0, 'Привет')!
	b.merge(&a)
	a.delete(2, 3)!
	assert a.to_string() == 'Прт'
	b.insert(3, '😀X')!

	a.merge(&b)
	b.merge(&a)
	assert a == b
	assert a.to_string() == b.to_string()
	assert a.to_string() == 'Пр😀Xт'
}
