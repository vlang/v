module arm64

import v.ssa

fn complement_words(mask string, floating bool) []u32 {
	mut m := ssa.Module.new()
	typ := m.type_store.get_int(64)
	f := m.new_function('invert', typ)
	b := m.add_block(f, 'entry')
	one := m.add_value(.constant, typ, '1', 0)
	left := m.add_instr(.add, b, typ, [one, one])
	mask_type := if floating { m.type_store.get_float(64) } else { typ }
	right := m.add_value(.constant, mask_type, mask, 0)
	result := m.add_instr(.xor, b, typ, [ssa.ValueID(left), right])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[f])
	g.stack_size = 32
	g.set_stack_slot(left, -8)
	g.set_stack_slot(result, -16)
	g.gen_instr(int(result))
	return g.text_words.clone()
}

fn test_xor_all_ones_uses_one_complement_instruction() {
	words := complement_words('-1', false)
	assert words.len == 3
	assert words[1] == 0xaa2803e8 // mvn x8, x8
	immediate := complement_words('-2', false)
	assert immediate.len == 3
	assert immediate[1] == 0xd27ff908 // eor x8, x8, #-2
	other := complement_words('0x1234', false)
	assert other.len == 4
	assert other[2] == 0xca090108 // eor x8, x8, x9
	floating := complement_words('-1', true)
	assert floating.len >= 3
	assert floating[floating.len - 2] == 0xca090108
}
