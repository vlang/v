module main

import wasm

fn test_add() {
	mut m := wasm.Module{}
	mut a1 := m.new_function('add', [.i32_t, .i32_t], [.i32_t])
	{
		a1.local_get(0)
		a1.local_get(1)
		a1.add(.i32_t)
	}
	m.commit(a1, true)
	mut a2 := m.new_function('sub', [.i32_t, .i32_t], [.i32_t])
	{
		a2.local_get(0)
		a2.local_get(1)
		a2.sub(.i32_t)
	}
	m.commit(a2, true)
	mut a3 := m.new_function('mul', [.i32_t, .i32_t], [.i32_t])
	{
		a3.local_get(0)
		a3.local_get(1)
		a3.mul(.i32_t)
	}
	m.commit(a3, true)
	mut a4 := m.new_function('div', [.i32_t, .i32_t], [.i32_t])
	{
		a4.local_get(0)
		a4.local_get(1)
		a4.div(.i32_t, true)
	}
	m.commit(a4, true)
	validate(m.compile()) or { panic(err) }
}

fn test_globals() {
	mut m := wasm.Module{}
	m.enable_debug('vlang')

	vsp := m.new_global('__vsp', false, .i32_t, true, wasm.constexpr_value(10))
	mut func := m.new_function('vsp', [], [.i32_t])
	{
		func.global_get(vsp)
		func.i32_const(20)
		func.add(.i32_t)
		func.global_set(vsp)
		func.global_get(vsp)
	}
	m.commit(func, true)

	fref := m.new_global('__ref', true, .funcref_t, true, wasm.constexpr_ref_null(.funcref_t))
	mut func1 := m.new_function('ref', [], [])
	{
		func1.ref_func('vsp')
		func1.global_set(fref)
	}
	m.commit(func1, true)

	gimport := m.new_global_import('env', '__import', .f64_t, false)
	mut func2 := m.new_function('import', [], [.f64_t])
	{
		func2.global_get(gimport)
	}
	m.commit(func2, true)

	validate(m.compile()) or { panic(err) }
}
