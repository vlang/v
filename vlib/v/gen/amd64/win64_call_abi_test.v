module amd64

import v.ssa

fn test_win64_array_fill_and_indirect_return_preserve_rdi() {
	mut m := ssa.Module.new()
	elem := m.type_store.get_uint(8)
	array_type := m.type_store.get_array(elem, 32)
	ptr := m.type_store.get_ptr(array_type)
	f := m.new_function('zero_array', array_type)
	entry := m.add_block(f, 'entry')
	local := m.add_instr(.alloca, entry, ptr, [])
	m.add_instr(.ret, entry, ssa.TypeID(0), [local])
	mut g := Gen.new_with_options(m, target_os: 'windows')
	g.gen_func(m.funcs[f])
	code := g.elf.text_data.hex()
	// mov r11,rdi then mov rdi,rax before the fill. Restore RDI immediately.
	assert code.contains('4989fb4889c7'), code
	assert code.contains('f3aa4c89df'), code
	// Load the destination into R11 and return it via RAX, leaving RDI alone.
	assert code.contains('4c8b5d'), code
	assert code.contains('4c89d8'), code
	assert !code.contains('488b7d'), code
}

fn win64_float_call_code(variadic bool) string {
	mut m := ssa.Module.new()
	single := m.type_store.get_float(32)
	double := m.type_store.get_float(64)
	ext := m.new_function('callee', ssa.TypeID(0))
	m.func_set_c_extern(ext, true)
	m.funcs[ext].is_variadic = variadic
	m.funcs[ext].variadic_start = 1
	param := m.add_value(.argument, single, 'first', 0)
	m.func_add_param(ext, param)
	target := m.add_value(.func_ref, ssa.TypeID(0), 'callee', ext)
	f := m.new_function('caller', ssa.TypeID(0))
	entry := m.add_block(f, 'entry')
	a := m.get_or_add_const(single, '1.25')
	b := m.get_or_add_const(double, '2.5')
	call := m.add_instr(.call, entry, ssa.TypeID(0), [target, a, b, a, b, a])
	mut g := Gen.new_with_options(m, target_os: 'windows')
	g.gen_instr(call)
	return g.elf.text_data.hex()
}

fn test_win64_variadic_floats_have_matching_integer_registers() {
	code := win64_float_call_code(true)
	// The named float keeps its width, while unnamed floats become doubles.
	// Match each XMM load immediately followed by a copy to RCX, RDX, R8 or R9.
	assert code.contains('660f6ec04889c1'), code
	assert code.contains('66480f6ec84889c2'), code
	assert code.contains('66480f6ed04989c0'), code
	assert code.contains('66480f6ed84989c1'), code
	// Promote both the register and stack f32. Only the stack argument is pushed.
	assert code.count('f30f5ae466480f7ee0') == 2, code
	assert code.contains('f30f5ae466480f7ee050'), code
	fixed := win64_float_call_code(false)
	assert !fixed.contains('660f6ec04889c1'), fixed
	assert !fixed.contains('f30f5ae4'), fixed
}
