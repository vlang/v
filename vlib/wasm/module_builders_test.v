module wasm

// Tests for the `Module` builder API and `ConstExpression` helpers that the
// modules in tests/ do not use.

fn builder_module() Module {
	return Module{
		functions: map[string]Function{}
	}
}

// new_functype interns a type, so an identical signature reuses its index.
fn test_new_functype_interns_identical_types() {
	mut mod := builder_module()
	first := mod.new_functype(FuncType{
		parameters: [.i32_t]
		results:    [.i64_t]
	})
	second := mod.new_functype(FuncType{
		parameters: [.i32_t]
		results:    [.i64_t]
	})
	other := mod.new_functype(FuncType{
		parameters: []
		results:    []
	})
	assert first == 0
	assert second == 0
	assert other == 1
	assert mod.functypes.len == 2
}

fn test_new_debug_function_keeps_argument_names() {
	mut mod := builder_module()
	ft := FuncType{
		parameters: [.i32_t, .f64_t]
		results:    [.i32_t]
		name:       'sig'
	}
	func := mod.new_debug_function('add', ft, [?string('a'), 'b'])
	assert func.name == 'add'
	assert func.tidx == 0
	assert func.idx == 0
	assert func.locals.len == 2
	assert func.locals[0].name? == 'a'
	assert func.locals[1].name? == 'b'
	// The named type is interned as-is so the name section can emit it.
	assert mod.functypes[0].name? == 'sig'
}

fn test_new_function_import_debug_interns_the_type() {
	mut mod := builder_module()
	mod.new_function_import_debug('wasi', 'fd_write', FuncType{
		parameters: [.i32_t]
		results:    []
	})
	assert mod.fn_imports.len == 1
	assert mod.fn_imports[0].mod == 'wasi'
	assert mod.fn_imports[0].name == 'fd_write'
	assert mod.fn_imports[0].tidx == 0
	assert mod.functypes.len == 1
}

fn test_data_segment_builders_store_index_name_and_data() {
	mut mod := builder_module()
	idx := mod.new_data_segment('first', 16, [u8(1), 2])
	assert idx == 0
	assert mod.segments[0].idx? == 16
	assert mod.segments[0].name? == 'first'
	assert mod.segments[0].data == [u8(1), 2]

	mod.new_passive_data_segment(none, [u8(3)])
	// A passive segment has no memory offset.
	assert mod.segments[1].idx == none
	assert mod.segments[1].name == none
	assert mod.segments[1].data == [u8(3)]
}

fn test_global_builders_and_assign_global_init() {
	mut mod := builder_module()
	gi := mod.new_global_import('env', 'base', .i64_t, true)
	assert gi == 0
	assert mod.global_imports[0].mod == 'env'
	assert mod.global_imports[0].name == 'base'
	assert mod.global_imports[0].typ == .i64_t
	assert mod.global_imports[0].is_mut

	g := mod.new_global('counter', true, .i32_t, true, constexpr_value(1))
	assert g == 0
	assert mod.globals[0].name == 'counter'
	assert mod.globals[0].export
	assert mod.globals[0].is_mut
	assert mod.globals[0].init.code == [u8(0x41), 1]

	// The initialiser can be replaced after the global was declared.
	mod.assign_global_init(g, constexpr_value(2))
	assert mod.globals[0].init.code == [u8(0x41), 2]
}

fn test_enable_debug_sets_the_flag_and_optional_name() {
	mut mod := builder_module()
	assert !mod.debug

	mod.enable_debug('named')
	assert mod.debug
	assert mod.mod_name? == 'named'

	mod.enable_debug(none)
	assert mod.mod_name == none
}
