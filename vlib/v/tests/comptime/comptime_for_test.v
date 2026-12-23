struct App {
	Inner
	a string
	b string
mut:
	c int
	d f32
pub:
	e f32
	f u64
pub mut:
	g string
	h u8
}

struct Inner {}

@['foo/bar/three']
fn (mut app App) run() {
}

@['attr2']
fn (mut app App) method2() {
}

fn (mut app App) int_method1() int {
	return 0
}

fn (mut app App) int_method2() int {
	return 1
}

fn (mut app App) string_arg(x string) {
}

fn no_lines(s string) string {
	return s.replace('\n', ' ')
}

fn test_comptime_for() {
	println(@FN)
	methods := ['run', 'method2', 'int_method1', 'int_method2', 'string_arg']
	$for method in App.methods {
		// ensure each method is scoped under a new block in the generated code
		x := '  method: ${method.name} | ' + no_lines('${method}')
		println(x)
		assert method.name in methods
	}
}

fn test_comptime_for_with_if() {
	println(@FN)
	mut methods_found := map[string]int{}
	$for method in App.methods {
		println('  method: ' + no_lines('${method}'))
		$if method.typ is fn() {
			methods_found['fn()'] += 1
			assert method.name in ['run', 'method2']
		}
		$if method.typ is fn() int {
			methods_found['fn() int'] += 1
		}
		$if method.return_type is int {
			assert method.name in ['int_method1', 'int_method2']
		}
		$if method.typ is fn(string) {
			methods_found['fn(string)'] += 1
		}
		$if method.args[0].typ is string {
			assert method.name == 'string_arg'
		}
	}
	assert methods_found['fn()'] == 2
	assert methods_found['fn() int'] == 2
	assert methods_found['fn(string)'] == 1
}

fn test_comptime_for_fields() {
	println(@FN)
	mut fields_found := 0
	$for field in App.fields {
		println('  field: ${field.name} | ' + no_lines('${field}'))
		$if field.typ is string {
			assert field.name in ['a', 'b', 'g']
		}
		$if field.typ is f32 {
			assert field.name in ['d', 'e']
		}
		if field.is_mut {
			assert field.name in ['c', 'd', 'g', 'h', 'Inner']
		}
		if field.is_pub {
			assert field.name in ['e', 'f', 'g', 'h', 'Inner']
		}
		if field.is_pub && field.is_mut {
			assert field.name in ['g', 'h', 'Inner']
		}
		if field.is_embed {
			assert field.name == 'Inner'
		}
		if field.name == 'f' {
			assert sizeof(field) == 8
			assert isreftype(field) == false
			assert typeof(field).name == 'u64'
			fields_found++
		}
		if field.name == 'g' {
			assert typeof(field).name == 'string'
			assert isreftype(field) == true
			fields_found++
		}
	}
	assert fields_found == 2
}

type MyInt = int

struct Abc {
	x    int
	y    int
	name string
}

enum JobTitle {
	manager
	executive
	worker
}

struct Complex {
	s        string
	i        int
	ch_i     chan int
	atomic_i atomic int
	my_alias MyInt = 144

	pointer1_i &int   = unsafe { nil }
	pointer2_i &&int  = unsafe { nil }
	pointer3_i &&&int = unsafe { nil }

	array_i          []int
	map_i            map[int]int
	my_struct        Abc
	my_struct_shared shared Abc

	o_s        ?string
	o_i        ?int
	o_ch_i     ?chan int = chan int{cap: 10}
	o_my_alias ?MyInt    = 123
	// o_atomic_i ?atomic int // TODO: cgen error, but should be probably a checker one, since option atomics do not make sense
	o_pointer1_i ?&int
	o_pointer2_i ?&&int
	o_pointer3_i ?&&&int

	o_array_i          ?[]int
	o_map_i            ?map[int]int
	o_my_struct        ?Abc
	o_my_struct_shared ?shared Abc
	jobtitle_enum      JobTitle
}

fn test_is_shared() {
	$for f in Complex.fields {
		if f.name.contains('_shared') {
			assert f.is_shared, 'Complex.${f.name} should have f.is_shared set'
		} else {
			assert !f.is_shared, 'Complex.${f.name} should NOT have f.is_shared set'
		}
	}
}

fn test_is_atomic() {
	$for f in Complex.fields {
		if f.name.contains('atomic_') {
			assert f.is_atomic, 'StructWithAtomicFields.${f.name} should have f.is_atomic set'
		} else {
			assert !f.is_atomic, 'StructWithAtomicFields.${f.name} should NOT have f.is_atomic set'
		}
	}
}

fn test_is_option() {
	$for f in Complex.fields {
		if f.name.starts_with('o_') {
			assert f.is_option, 'Complex.${f.name} should have f.is_option set'
		} else {
			assert !f.is_option, 'Complex.${f.name} should NOT have f.is_option set'
		}
	}
}

fn test_is_array() {
	$for f in Complex.fields {
		if f.name.contains('array_') {
			assert f.is_array, 'Complex.${f.name} should have f.is_array set'
		} else {
			assert !f.is_array, 'Complex.${f.name} should NOT have f.is_array set'
		}
	}
}

fn test_is_map() {
	$for f in Complex.fields {
		if f.name.contains('map_') {
			assert f.is_map, 'Complex.${f.name} should have f.is_map set'
		} else {
			assert !f.is_map, 'Complex.${f.name} should NOT have f.is_map set'
		}
	}
}

fn test_is_chan() {
	$for f in Complex.fields {
		if f.name.contains('ch_') {
			assert f.is_chan, 'Complex.${f.name} should have f.is_chan set'
		} else {
			assert !f.is_chan, 'Complex.${f.name} should NOT have f.is_chan set'
		}
	}
}

fn test_is_struct() {
	$for f in Complex.fields {
		if f.name.contains('_struct') {
			assert f.is_struct, 'Complex.${f.name} should have f.is_struct set'
		} else {
			assert !f.is_struct, 'Complex.${f.name} should NOT have f.is_struct set'
		}
	}
}

fn test_is_alias() {
	$for f in Complex.fields {
		if f.name.contains('_alias') {
			assert f.is_alias, 'Complex.${f.name} should have f.is_alias set'
		} else {
			assert !f.is_alias, 'Complex.${f.name} should NOT have f.is_alias set'
		}
	}
}

fn test_is_enum() {
	$for f in Complex.fields {
		if f.name.contains('_enum') {
			assert f.is_enum, 'Complex.${f.name} should have f.is_enum set'
		} else {
			assert !f.is_enum, 'Complex.${f.name} should NOT have f.is_enum set'
		}
	}
}

fn test_indirections() {
	$for f in Complex.fields {
		if f.name.contains('pointer') || f.name in ['my_struct_shared', 'o_my_struct_shared'] {
			assert f.indirections > 0, 'Complex.${f.name} should have f.indirections > 0'
		} else {
			assert !(f.indirections > 0), 'Complex.${f.name} should NOT have f.indirections > 0'
		}
		if f.name.contains('pointer1') {
			assert f.indirections == 1
		}
		if f.name.contains('pointer2') {
			assert f.indirections == 2
		}
		if f.name.contains('pointer3') {
			assert f.indirections == 3
		}
		if f.name.contains('my_struct_shared') {
			assert f.indirections == 1
		}
	}
}

struct SharedFields {
	a shared int
	b shared f64
	c shared string
	d int
	e f64
	f string
}

fn test_shared_comptime() {
	mut shares := []string{}
	$for f in SharedFields.fields {
		$if f.typ is $shared {
			shares << f.name
		}
	}
	assert shares == ['a', 'b', 'c']
}

struct MyS {
	a     int
	cache shared map[u64]string
}

fn encode[T](val T) string {
	$for field in T.fields {
		$if field.is_shared {
			rlock val.$(field.name) {
				return field.name
			}
		}
	}
	return ''
}

fn test_comptime_for_lock_field() {
	assert encode(MyS{}) == 'cache'
}

struct StructWithCReservedWord {
	error  string
	while  int
	extern int
	switch bool
}

fn test_structs_that_have_fields_that_are_reserved_c_words_can_be_iterated() {
	foo := StructWithCReservedWord{
		error:  'this is an error message'
		while:  123
		extern: 456
		switch: true
	}
	$for field in StructWithCReservedWord.fields {
		$if field.typ is string {
			println(foo.$(field.name))
		}
	}
	assert foo.switch
	assert foo.extern == 456
	assert foo.while == 123
	assert foo.error == 'this is an error message'
	println(foo)
}

struct RuntimeMetadataRecord {
	ignored int @[serialize: '-']
	value   int
}

fn (record RuntimeMetadataRecord) inspect(context int, value string) string {
	return '${context}:${value}'
}

fn runtime_metadata_attribute_names[T]() []string {
	mut names := []string{}
	$for field in T.fields {
		for attr in field.attrs {
			parts := attr.split_any(':')
			if parts.len == 2 {
				names << parts[0].trim_space()
			}
		}
	}
	return names
}

fn runtime_metadata_indexed_attribute_names[T]() []string {
	mut names := []string{}
	$for field in T.fields {
		for index, attr in field.attrs {
			parts := attr.split_any(':')
			if parts.len == 2 {
				names << '${index + 1}:${parts[0].trim_space()}'
			}
		}
	}
	return names
}

fn test_runtime_loop_over_field_attributes_keeps_element_types() {
	assert runtime_metadata_attribute_names[RuntimeMetadataRecord]() == ['serialize']
	assert runtime_metadata_indexed_attribute_names[RuntimeMetadataRecord]() == ['1:serialize']
}

fn runtime_metadata_method_parameter_names[T]() []string {
	mut names := []string{}
	$for method in T.methods {
		for param in method.args[1..] {
			names << param.name
		}
	}
	return names
}

fn test_runtime_loop_over_method_parameters_keeps_metadata() {
	assert runtime_metadata_method_parameter_names[RuntimeMetadataRecord]() == ['value']
}

struct UnannotatedFields {
	a string
	b string
}

fn test_break_and_continue_compile_in_reflected_attribute_loops() {
	$for field in UnannotatedFields.fields {
		for attr in field.attributes {
			break
		}
	}
	$for field in UnannotatedFields.fields {
		for attr in field.attributes {
			continue
		}
	}
}

fn encode_struct[T](val T) {
	$for _ in T.fields {
		a, b := 'fdsf'.split_once(',') or { '1', '2' }
		assert a == '1'
		assert b == '2'
	}
	$for _ in T.attributes {
		a, b := 'fdsf'.split_once(',') or { '1', '2' }
		assert a == '1'
		assert b == '2'
	}
	$for _ in T.methods {
		a, b := 'fdsf'.split_once(',') or { '1', '2' }
		assert a == '1'
		assert b == '2'
	}
	$for m in T.methods {
		$for _ in m.params {
			a, b := 'fdsf'.split_once(',') or { '1', '2' }
			assert a == '1'
			assert b == '2'
		}
	}
}

struct EmptyStruct {
}

struct EmptyParam {
}

// method without params
fn (e EmptyParam) method() {
}

fn test_comptime_for_empty_loop_eval_stmts() {
	x := EmptyStruct{}
	encode_struct(x)

	y := EmptyParam{}
	encode_struct(y)
}
