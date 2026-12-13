module types

import v.flat

fn test_qualification_cache_preserves_context_and_late_generic_declarations() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.resolution_type_mode = true
	tc.cur_module = 'generic'
	tc.cur_file = 'generic.v'
	assert tc.qualify_name('Cell') == 'Cell'
	assert tc.qualify_name('[]Cell') == '[]Cell'
	tc.structs[flat.source_type_id('generic.Cell')] = []StructField{}
	assert tc.qualify_name('Cell') == 'generic.Cell'
	assert tc.qualify_name('[]Cell') == '[]generic.Cell'
	tc.cur_module = 'caller'
	tc.cur_file = 'caller.v'
	assert tc.qualify_name('Cell') == 'Cell'
	tc.structs[flat.source_type_id('caller.Cell')] = []StructField{}
	assert tc.qualify_name('[]Cell') == '[]caller.Cell'
	tc.cur_module = 'generic'
	tc.cur_file = 'generic.v'
	assert tc.qualify_name('[]Cell') == '[]generic.Cell'
	for name in ['int', 'string', 'voidptr', 'u128'] {
		assert tc.qualify_name(name) == tc.qualify_name_uncached(name)
	}
}

fn test_numeric_qualification_preserves_builtin_set_and_string_cache_interoperation() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.cur_module = 'names'
	tc.cur_file = 'names.v'
	for name in ['i8', 'u8', 'int', 'i16', 'i32', 'i64', 'u16', 'u32', 'u64', 'f32', 'f64', 'map',
		'nil', 'bool', 'char', 'i128', 'rune', 'u128', 'uint', 'void', 'none', 'isize', 'usize',
		'array', 'string', 'voidptr', 'charptr', 'byteptr'] {
		id := flat.source_type_id(name)
		assert tc.qualify_type_name(id) == id
		assert tc.qualify_name(name) == name
	}
	for name in ['unknown', 'generic', 'Cell', ' int', ''] {
		id := flat.source_type_id(name)
		qualified := tc.qualify_type_name(id)
		assert flat.source_type_name(qualified) == 'names.${name}'
		assert tc.qualify_name(name) == flat.source_type_name(qualified)
		assert tc.qualify_type_name(id) == qualified
	}
	tc.qualify_name_cache = unsafe { nil }
	assert tc.qualify_type_name(flat.source_type_id('Cell')) == flat.source_type_id('names.Cell')
	assert tc.qualify_type_name(flat.source_type_u64) == flat.source_type_u64
}

fn test_numeric_qualification_keeps_file_imports_separate() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.cur_module = 'main'
	tc.structs[flat.source_type_id('one.Cell')] = []StructField{}
	tc.structs[flat.source_type_id('two.Cell')] = []StructField{}
	tc.cur_file = 'one.v'
	tc.register_file_import('dep', 'one')
	tc.cur_file = 'two.v'
	tc.register_file_import('dep', 'two')
	id := flat.source_type_id('dep.Cell')
	array_id := flat.source_type_id('[]dep.Cell')
	for _ in 0 .. 3 {
		tc.cur_file = 'one.v'
		assert tc.qualify_type_name(id) == flat.source_type_id('one.Cell')
		assert tc.qualify_name('dep.Cell') == 'one.Cell'
		assert tc.qualify_type_name(array_id) == flat.source_type_id('[]one.Cell')
		tc.cur_file = 'two.v'
		assert tc.qualify_name('dep.Cell') == 'two.Cell'
		assert tc.qualify_type_name(id) == flat.source_type_id('two.Cell')
		assert tc.qualify_type_name(array_id) == flat.source_type_id('[]two.Cell')
	}
}

fn test_numeric_qualification_invalidates_for_module_mode_and_late_types() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.resolution_type_mode = true
	tc.cur_file = 'shared.v'
	tc.cur_module = 'generic'
	id := flat.source_type_id('Cell')
	array_id := flat.source_type_id('[]Cell')
	assert tc.qualify_type_name(id) == id
	assert tc.qualify_type_name(array_id) == array_id
	tc.structs[flat.source_type_id('generic.Cell')] = []StructField{}
	assert tc.qualify_type_name(id) == flat.source_type_id('generic.Cell')
	assert tc.qualify_type_name(array_id) == flat.source_type_id('[]generic.Cell')
	tc.cur_module = 'caller'
	assert tc.qualify_type_name(id) == id
	tc.resolution_type_mode = false
	assert tc.qualify_type_name(id) == flat.source_type_id('caller.Cell')
	tc.resolution_type_mode = true
	assert tc.qualify_type_name(id) == id
	tc.structs[flat.source_type_id('caller.Cell')] = []StructField{}
	assert tc.qualify_type_name(array_id) == flat.source_type_id('[]caller.Cell')
	tc.cur_module = 'generic'
	assert tc.qualify_type_name(array_id) == flat.source_type_id('[]generic.Cell')
}

fn test_numeric_resolution_qualification_preserves_global_fallback_and_local_priority() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.qualify_name_cache = &QualifyNameCache{}
	tc.cur_module = 'generic'
	tc.cur_file = 'generic.v'
	global_id := flat.source_type_id('Cell')
	local_id := flat.source_type_id('generic.Cell')
	tc.structs[flat.source_type_id('Cell')] = []StructField{}
	// The resolution helper keeps an existing capitalized global even while
	// ordinary registration qualification still adds the current module.
	assert tc.qualify_type_name(global_id) == local_id
	assert tc.qualify_resolution_type_name(global_id) == global_id
	assert tc.qualify_resolution_type_name(global_id) == global_id
	tc.structs[flat.source_type_id('generic.Cell')] = []StructField{}
	assert tc.qualify_resolution_type_name(global_id) == local_id
	tc.structs[flat.source_type_id('lower')] = []StructField{}
	assert tc.qualify_resolution_type_name(flat.source_type_id('lower')) == flat.source_type_id('generic.lower')
	assert tc.qualify_resolution_type_name(flat.source_type_id('Missing')) == flat.source_type_id('generic.Missing')
	assert tc.qualify_resolution_type_name(u32(0)) == flat.source_type_id('generic.')
	assert tc.qualify_resolution_type_name(flat.source_type_int) == flat.source_type_int
	tc.resolution_type_mode = true
	missing_id := flat.source_type_id('Missing')
	assert tc.qualify_resolution_type_name(missing_id) == missing_id
	tc.cur_module = 'main'
	assert tc.qualify_resolution_type_name(global_id) == global_id
}

// Two fixed arrays whose length is written as the same const spelling (`[size]int`)
// but resolves to different lengths share `ArrayFixed.name()`, yet must fold to
// different C representations. The c_type cache must therefore key on semantic
// identity, not on the textual name.
fn test_c_type_cache_distinguishes_same_named_fixed_arrays() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)

	t3 := Type(ArrayFixed{
		elem_type: &Type(int_)
		len:       3
		len_expr:  'size'
	})
	t5 := Type(ArrayFixed{
		elem_type: &Type(int_)
		len:       5
		len_expr:  'size'
	})

	// Same source spelling: this is what a textual cache key would collapse.
	assert t3.name() == t5.name()
	assert t3.name() == '[size]int'

	c3 := tc.c_type(t3)
	c5 := tc.c_type(t5)

	// The second lookup must not receive the first type's cached C representation.
	assert c3 != c5, 'c_type folded [3]int and [5]int to the same C type: ${c3}'
	assert c3.ends_with('_3'), c3
	assert c5.ends_with('_5'), c5

	// Re-querying returns the same per-type result (cache hit stays correct).
	assert tc.c_type(t3) == c3
	assert tc.c_type(t5) == c5
}

// Interning the same semantic type twice yields the same cached C representation.
fn test_c_type_cache_reuses_entry_for_equal_types() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	first := Type(ArrayFixed{
		elem_type: &Type(int_)
		len:       7
		len_expr:  'n'
	})
	again := Type(ArrayFixed{
		elem_type: &Type(int_)
		len:       7
		len_expr:  'n'
	})
	assert tc.c_type(first) == tc.c_type(again)
}

fn test_c_type_cache_preserves_types_after_recent_slot_eviction() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	mut expected := []string{}
	for size in 1 .. 2050 {
		expected << tc.c_type(Type(ArrayFixed{
			elem_type: &Type(int_)
			len:       size
			len_expr:  'size'
		}))
	}
	for i, name in expected {
		assert name.ends_with('_${i + 1}')
		assert tc.c_type(Type(ArrayFixed{
			elem_type: &Type(int_)
			len:       i + 1
			len_expr:  'size'
		})) == name
	}
}

fn test_private_c_struct_names_keep_the_struct_tag() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	stat_type := Type(Struct{
		name_id: flat.source_type_id('C.__stat64')
	})
	assert tc.c_type(stat_type) == 'struct __stat64'
}

fn test_wsa_data_keeps_the_windows_struct_tag() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	wsa_data_type := Type(Struct{
		name_id: flat.source_type_id('C.WSAData')
	})
	assert tc.c_type(wsa_data_type) == 'struct WSAData'
}

fn test_private_typedef_c_struct_names_keep_the_typedef_name() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.c_typedef_structs[flat.source_type_id('C._Foo')] = true
	typedef_type := Type(Struct{
		name_id: flat.source_type_id('C._Foo')
	})
	assert tc.c_type(typedef_type) == '_Foo'
}

fn test_tagged_c_unions_keep_the_union_keyword() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	for name in ['C.__ReplyUnion__demo_subsystem', 'C.payload', 'C.payload_s'] {
		id := flat.source_type_id(name)
		tc.unions[id] = true
		typ := Type(Struct{ name_id: id })
		assert tc.c_type(typ) == 'union ${name[2..]}'
		assert tc.c_type(Type(Pointer{ base_type: &typ })) == 'union ${name[2..]}*'
		// Exercise the cached representation as well as the first lookup.
		assert tc.c_type(typ) == 'union ${name[2..]}'
	}
}

fn test_typedef_c_unions_keep_the_typedef_name() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	id := flat.source_type_id('C.__ReplyAlias_t')
	tc.unions[id] = true
	tc.c_typedef_structs[id] = true
	typ := Type(Struct{ name_id: id })
	assert tc.c_type(typ) == '__ReplyAlias_t'
	assert tc.c_type(Type(Pointer{ base_type: &typ })) == '__ReplyAlias_t*'
}
