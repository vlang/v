module naming

fn test_collision_sets_fit_lookup_length_bound() {
	for name, _ in reserved_words {
		assert name.len <= max_c_collision_name_len
	}
	for name, _ in libc_collisions {
		assert name.len <= max_c_collision_name_len
	}
}

fn test_collision_lookup_length_boundary() {
	assert c_name('bool') == 'v_bool'
	assert c_name('C.bool') == 'bool'
	assert c_name('volatile') == 'v_volatile'
	assert c_name('volatilex') == 'volatilex'
	assert c_name('snprintf') == 'v_snprintf'
	assert c_name('snprintfx') == 'snprintfx'
	assert c_name('canonicalize') == 'v_canonicalize'
	assert c_name('canonicalizex') == 'canonicalizex'
	assert c_name('_str_12345') == 'v__str_12345'
	assert c_name('_str_1234x') == '_str_1234x'
}

@[manualfree]
fn test_sanitize_dotted_name_owns_string_storage() {
	name := '.alpha..beta.'.clone()
	result := sanitize(name)
	unsafe { name.free() }
	assert result == '__alpha____beta__'
	// Check the C terminator as well as the V string contents.
	assert unsafe { result.str[result.len] } == 0
	// A normal string must own a freeable buffer, not an array's interior pointer.
	unsafe { result.free() }
}

fn test_sanitize_dotted_name_autofree() {
	result := sanitize('alpha.beta')
	assert result == 'alpha__beta'
}

fn test_static_type_method_c_names_are_readable() {
	assert c_name('main.AppContainer@static@on_init') == 'main__AppContainer__static__on_init'
	assert c_name('any.Loader@static@array_on_bool') == 'any__Loader__static__array_on_bool'
	assert c_name('int@static@tag') == 'int__static__tag'
	assert c_name('Box@static@new_T_int') == 'Box__static__new_T_int'
}

fn test_static_type_method_c_name_is_disjoint_from_source_names() {
	static_name := c_name('int@static@tag')
	assert static_name != c_name('int.tag')
	assert static_name != c_name('int_v_static_v_tag')
	assert static_name != c_name(static_name)
	assert c_name(static_name).starts_with('${internal_symbol_c_prefix}source_')
	assert c_name('C.int__static__tag') == 'int__static__tag'
}

fn test_static_type_method_c_names_preserve_ambiguous_source_spellings() {
	for names in [
		['mod.Type@static@new', 'mod__Type@static@new'],
		['a._Type@static@new', 'a_.Type@static@new'],
		['Box[int]@static@new', 'Box_int@static@new'],
		['Box@static@@new', 'Box@static@_v_new'],
		['Box@static@new_T_mod.Type', 'Box@static@new_T_mod__Type'],
		['A.static@static@m', 'A@static@static.m'],
		['Cache__static__State@static@reset', 'Cache@static@State__static__reset'],
	] {
		assert c_name(names[0]) != c_name(names[1]), names.str()
	}
	ambiguous := c_name('Cache__static__State@static@reset__static__now')
	assert ambiguous.starts_with('${internal_symbol_c_prefix}static_')
	assert ambiguous != c_name(ambiguous)
}

fn test_shortest_source_spelling_of_static_c_prefix() {
	assert !word_name_needs_internal_namespace('static')
	assert word_name_needs_internal_namespace('static.')
	assert c_name_needs_internal_namespace('static.')
	assert c_name('static.') == '${internal_symbol_c_prefix}source_static__'
}

fn test_source_names_cannot_sanitize_to_static_method_c_names() {
	static_name := c_name('pkg@static@method')
	for name in ['pkg__static__method', 'pkg.static.method', 'pkg__static.method', 'pkg.static__method',
		'pkg._static_.method'] {
		assert c_name(name) != static_name, name
		assert c_name(name).starts_with('${internal_symbol_c_prefix}source_'), name
		assert c_name_needs_internal_namespace(name), name
		assert word_name_needs_internal_namespace(name), name
	}
}

fn test_fn_ptr_encoded_keeps_flat_keys_unchanged() {
	assert fn_ptr_encoded('void', []) == 'fn_ptr:void|void'
	assert fn_ptr_encoded('i64', ['i64', 'void*']) == 'fn_ptr:i64|i64, void*'
	ret, params := fn_ptr_encoded_split('fn_ptr:i64|i64, void*')
	assert ret == 'i64'
	assert fn_ptr_encoded_params(params) == ['i64', 'void*']
	assert fn_ptr_encoded_params('void') == []string{}
}

fn test_fn_ptr_encoded_round_trips_nested_keys() {
	// issue #28935: `fn (int, fn (int, int) int, voidptr)` must keep three parameters
	inner := fn_ptr_encoded('i64', ['i64', 'i64'])
	outer := fn_ptr_encoded('void', ['i64', inner, 'void*'])
	assert outer == 'fn_ptr:void|i64, (fn_ptr:i64|i64, i64), void*'
	ret, params := fn_ptr_encoded_split(outer)
	assert ret == 'void'
	assert fn_ptr_encoded_params(params) == ['i64', inner, 'void*']
	// `fn (int, fn (int) int, int)` must not share the key of the call above
	assert fn_ptr_encoded('void', ['i64', fn_ptr_encoded('i64', ['i64']), 'i64']) != outer
	// nested return and two levels of nesting
	deep := fn_ptr_encoded(inner, [fn_ptr_encoded('i64', [inner, 'i64']), 'i64'])
	deep_ret, deep_params := fn_ptr_encoded_split(deep)
	assert deep_ret == inner
	deep_parts := fn_ptr_encoded_params(deep_params)
	assert deep_parts.len == 2
	assert deep_parts[1] == 'i64'
	nested_ret, nested_params := fn_ptr_encoded_split(deep_parts[0])
	assert nested_ret == 'i64'
	assert fn_ptr_encoded_params(nested_params) == [inner, 'i64']
}

fn test_fn_ptr_calling_convention_is_part_of_nested_signature_identity() {
	plain := fn_ptr_encoded('u32', ['u32'])
	stdcall := fn_ptr_with_callconv(plain, 'stdcall')
	fastcall := fn_ptr_with_callconv(plain, 'fastcall')
	assert fn_ptr_with_callconv(plain, '') == plain
	assert fn_ptr_type_name(plain) != fn_ptr_type_name(stdcall)
	assert fn_ptr_type_name(stdcall) != fn_ptr_type_name(fastcall)
	assert fn_ptr_callconv(plain) == ''
	assert fn_ptr_callconv(stdcall) == 'stdcall'
	ret, params := fn_ptr_encoded_split(stdcall)
	assert ret == 'u32'
	assert fn_ptr_encoded_params(params) == ['u32']
	outer := fn_ptr_with_callconv(fn_ptr_encoded(stdcall, [fastcall]), 'cdecl')
	outer_ret, outer_params := fn_ptr_encoded_split(outer)
	assert outer_ret == stdcall
	assert fn_ptr_encoded_params(outer_params) == [fastcall]
	assert fn_ptr_callconv(outer) == 'cdecl'
}

// A GNU feature macro exposes libc basename(), which conflicts with a plain
// V `fn basename(...)` unless C generation uses a disjoint identifier.
fn test_basename_libc_collision_under_gnu_source() {
	assert is_libc_collision('basename')
	assert plain_name_may_be_reserved('basename')
	assert c_name('basename') == '${internal_symbol_c_prefix}libc_basename'
	assert c_name('basename') != c_name('v_basename')
	assert c_name('basename') != c_name(c_name('basename'))
	assert c_name('C.basename') == 'basename'
}

// <stdlib.h> declares `div_t div(int, int)`; Windows units include it through
// <immintrin.h>, so a plain V `fn div(...)` needs a disjoint C name too.
fn test_div_libc_collision() {
	assert is_libc_collision('div')
	assert plain_name_may_be_reserved('div')
	assert c_name('div') == '${internal_symbol_c_prefix}libc_div'
	assert c_name('div') != c_name('v_div')
	assert c_name('div') != c_name(c_name('div'))
	assert c_name('C.div') == 'div'
}

fn test_file_function_names_do_not_collide_with_libc() {
	assert c_name('mktemp') == '${internal_symbol_c_prefix}libc_mktemp'
	assert c_name('truncate') == '${internal_symbol_c_prefix}libc_truncate'
	assert c_name('v_mktemp') == 'v_mktemp'
	assert c_name('v_truncate') == 'v_truncate'
	assert c_name('mktemp') != c_name('v_mktemp')
	assert c_name('truncate') != c_name('v_truncate')
	assert c_name('mktemp') != c_name('${internal_symbol_c_prefix}libc_mktemp')
	assert c_name('C.mktemp') == 'mktemp'
	assert c_name('C.truncate') == 'truncate'
}

fn test_gnu_predefined_macro_names_are_escaped() {
	// `gcc -std=gnu11` and clang predefine `linux` and `unix` as `1` on Linux.
	assert c_name('linux') == 'v_linux'
	assert c_name('unix') == 'v_unix'
}

fn test_alloca_intrinsic_name_cannot_be_shadowed() {
	assert c_name('alloca') == '${internal_symbol_c_prefix}libc_alloca'
	assert c_name('@alloca') == '_v_alloca'
	assert c_name('alloca') != c_name('v_alloca')
	assert c_name('alloca') != c_name(c_name('alloca'))
	assert c_name('alloca_value') == 'alloca_value'
	assert c_name('C.alloca') == 'alloca'
}

fn test_complex_header_macro_name_is_escaped() {
	assert c_name('complex') == '${internal_symbol_c_prefix}macro_complex'
	assert c_name('@complex') == c_name('complex')
	assert c_name('complex') != c_name('v_complex')
	assert c_name('complex') != c_name('${internal_symbol_c_prefix}macro_complex')
	assert c_name('complex_value') == 'complex_value'
	assert c_name('C.complex') == 'complex'
}

fn test_windows_header_macro_names_are_escaped() {
	for name in ['near', 'far', 'pascal', 'cdecl', 'small', 'hyper', 'min', 'max'] {
		assert c_name(name) == '${internal_symbol_c_prefix}macro_${name}'
		assert c_name(name) != c_name('v_${name}')
		assert c_name(name) != c_name(c_name(name))
		assert c_name('${name}_value') == '${name}_value'
		assert c_name('C.${name}') == name
	}
}

fn test_socket_header_macro_names_are_escaped() {
	for name in ['h_addr', 's6_addr'] {
		assert c_name(name) == '${internal_symbol_c_prefix}macro_${name}'
		assert c_name(name) != c_name('v_${name}')
		assert c_name(name) != c_name(c_name(name))
		assert c_name('${name}_value') == '${name}_value'
		assert c_name('C.${name}') == name
	}
}

fn test_operator_method_c_names_are_disjoint_from_source_names() {
	for op in overloadable_operators {
		name := 'Vec.${op}'
		assert is_operator_method_name(name)
		c := c_name(name)
		assert c.starts_with(operator_method_c_prefix), c
		assert c_name_needs_internal_namespace(name)
		// No source name can reach the operator's C name, not even its own spelling.
		assert c_name(c) != c
		assert c_name(c.all_after(operator_method_c_prefix).replace('__', '.')) != c
	}
	assert c_name('Vec.**') == '${operator_method_c_prefix}Vec__pow'
	assert c_name('Vec.**') != c_name('Vec.mul_')
	assert c_name('Vec.+') != c_name('Vec.plus')
	assert c_name('mod.Vec[int].[]=') == '${operator_method_c_prefix}mod__Vec_int__op_index_set'
}

fn test_is_operator_method_name_only_matches_operator_methods() {
	for name in ['+', '==', 'Vec', 'Vec.plus', 'Vec.mul_', 'mod.Vec[int]', 'Vec[int]', 'Vec.+=',
		'a.b.c', 'Vec.[]x', 'Vec.&', 'Vec.<<'] {
		assert !is_operator_method_name(name), name
	}
	for name in ['Vec.+', 'Vec.**', 'Vec.[]', 'Vec.[]=', 'mod.Vec[mod.T].<=', 'Vec_int.%'] {
		assert is_operator_method_name(name), name
	}
}

fn test_word_name_needs_internal_namespace_matches_the_general_check() {
	for name in ['main', 'strings__Builder__write', 'os.File.write', '__internal_symbol_x',
		'__internal_symbol_a__b', 'a__internal_symbol_', '_', 'a.b__c', '__internal_symbol',
		'pkg__static__method', 'pkg.static.method', 'pkg__static.method', 'pkg.static__method',
		'pkg._static_.method', 'static', 'pkg.static_method'] {
		assert word_name_needs_internal_namespace(name) == c_name_needs_internal_namespace(name), name
	}
}

fn test_plain_name_filter_admits_every_reserved_word_and_libc_collision() {
	for name, _ in reserved_words {
		assert plain_name_may_be_reserved(name), name
	}
	for name, _ in cpp_reserved_words {
		assert plain_name_may_be_reserved(name), name
	}
	for name, _ in libc_collisions {
		assert plain_name_may_be_reserved(name), name
	}
	mut passed := 0
	for name in ['node', 'idx', 'value', 'result', 'i', 'name', 'typ', 'expr_id', 'lhs', 'rhs'] {
		if !plain_name_may_be_reserved(name) {
			assert !is_reserved_word(name) && !is_libc_collision(name), name
			passed++
		}
	}
	assert passed > 0
}

fn test_standard_math_function_names_do_not_collide_with_libc() {
	for base in [
		'acos',
		'asin',
		'atan',
		'atan2',
		'cos',
		'sin',
		'tan',
		'acosh',
		'asinh',
		'atanh',
		'cosh',
		'sinh',
		'tanh',
		'exp',
		'exp2',
		'expm1',
		'frexp',
		'ldexp',
		'log',
		'log10',
		'log1p',
		'log2',
		'logb',
		'modf',
		'scalbn',
		'scalbln',
		'cbrt',
		'fabs',
		'hypot',
		'pow',
		'sqrt',
		'erf',
		'erfc',
		'lgamma',
		'tgamma',
		'ceil',
		'floor',
		'nearbyint',
		'rint',
		'lrint',
		'llrint',
		'round',
		'lround',
		'llround',
		'trunc',
		'fmod',
		'remainder',
		'remquo',
		'copysign',
		'nan',
		'nextafter',
		'nexttoward',
		'fdim',
		'fmax',
		'fmin',
		'fma',
	] {
		for suffix in ['', 'f', 'l'] {
			name := base + suffix
			assert is_libc_collision(name), name
			assert plain_name_may_be_reserved(name), name
			assert c_name(name) == 'v_${name}', name
			assert c_name('C.${name}') == name, name
		}
	}
}

fn test_version_prefix_is_preserved_only_in_source_names() {
	assert c_name('v3_point') == 'v3_point'
	assert c_name('C.v3_point') == 'v3_point'
	assert c_name('Point.+') == '__internal_symbol_op_Point__plus'
	assert c_name('__internal_symbol_op_Point__plus') != c_name('Point.+')
}
