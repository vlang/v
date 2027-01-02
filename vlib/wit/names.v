module wit

// Names of the generated V code.

// v_keywords are the words V reserves. WIT identifiers are unrestricted, so a
// member named `mut` or `type` must be renamed before it becomes a V binding.
const v_keywords = ['as', 'asm', 'assert', 'atomic', 'break', 'const', 'continue', 'defer', 'dump',
	'else', 'enum', 'false', 'fn', 'for', '__global', 'go', 'goto', 'if', 'import', 'in', 'interface',
	'is', 'isreftype', 'likely', 'lock', 'match', 'module', 'mut', 'nil', 'none', '__offsetof',
	'or', 'pub', 'return', 'rlock', 'select', 'shared', 'sizeof', 'spawn', 'static', 'struct',
	'true', 'type', 'typeof', 'union', 'unlikely', 'unsafe', 'volatile']

// v_builtin_types cannot be used as names of values or functions.
const v_builtin_types = ['any', 'array', 'bool', 'byte', 'byteptr', 'char', 'charptr', 'f32', 'f64',
	'i128', 'i16', 'i32', 'i64', 'i8', 'int', 'isize', 'map', 'rune', 'string', 'thread', 'u128',
	'u16', 'u32', 'u64', 'u8', 'uint', 'usize', 'void', 'voidptr']

// v_builtin_functions are the functions of `builtin`, which a file without a `module` clause
// cannot declare again, and the functions that V calls or declares itself.
const v_builtin_functions = ['abs64', 'add_unhandled_exception_handler', 'alloc_array_data',
	'alloc_array_data_aligned', 'alloc_array_data_noscan', 'alloc_array_data_noscan_uninit',
	'alloc_array_data_uninit', 'arguments', 'at_exit', 'atos_output_file_line',
	'break_if_debugger_attached', 'builtin_init', 'c_error_number_str', 'chan',
	'checked_zero_allocation', 'cleanup', 'closure_runtime_state', 'compare_lower_strings',
	'compare_strings', 'compare_strings_by_len', 'copy', 'copy_element_to', 'cstring_to_vstring',
	'data_alignment_exponent', 'data_to_hex_string', 'demangle_v_symbol', 'dense_array_allocate',
	'dense_array_free', 'dense_array_resize', 'drop_owned', 'eprint', 'eprint_backtrace_frame',
	'eprint_libbacktrace', 'eprint_ln', 'eprint_space_padding', 'eprintln', 'error', 'error_with_code',
	'exit', 'f32_abs', 'f32_max', 'f32_min', 'f64_abs', 'f64_max', 'f64_min', 'fabs32', 'fabs64',
	'fast_string_eq', 'float_literal', 'flush_stderr', 'flush_stdout', 'format_float_sb', 'free',
	'free_impl', 'free_outgrown_buffers', 'free_unaliased', 'get_str_intp_u32_format',
	'get_str_intp_u64_format', 'impl_i64_to_string', 'impl_utf8_to_utf32', 'in_grapheme_ranges',
	'init', 'init_array_data', 'init_array_grow_link', 'input_character', 'input_rune',
	'input_rune_iterator', 'install_segfault_handler', 'install_windows_stack_overflow_handler',
	'int_literal', 'int_max', 'int_min', 'internal_gc_abort_to_stderr', 'internal_gc_warn_proc_none',
	'is_address_in_executable', 'is_extended_pictographic', 'is_null_page_ptr', 'is_terminal',
	'isnil', 'main', 'malloc', 'malloc_noscan', 'malloc_noscan_uninit', 'malloc_string_buffer',
	'malloc_uncollectable', 'malloc_uninit', 'map_allocate_metas', 'map_enum_fn', 'map_eq_kind',
	'map_eq_string', 'map_free_nop', 'map_free_string', 'map_map_eq', 'map_string_first_bit',
	'map_string_length_bit', 'mapnode', 'memdup', 'memdup_align', 'memdup_noscan',
	'memdup_uncollectable', 'new_dense_array', 'new_dense_array_noscan', 'new_map', 'new_node',
	'new_sorted_map', 'new_sorted_map_init', 'panic', 'print', 'print_backtrace', 'print_character',
	'print_libbacktrace', 'println', 'ptr_str', 'race_stdio_read', 'race_stdio_write', 'realloc_data',
	'realloc_data_noscan', 'recover', 'reuse_data_as_string', 'reuse_string_as_data',
	'set_printing_backtrace', 'set_stream_binary_mode', 'set_stream_unbuffered', 'should_break_grapheme',
	'split_generic_params', 'str_intp', 'str_intp_g32', 'str_intp_g64', 'str_intp_rune', 'str_intp_sq',
	'str_intp_sub', 'string_bytes_equal', 'string_concat_pair', 'string_contains_byte',
	'string_content_equal', 'string_from_wide', 'string_from_wide2', 'string_graphemes_impl',
	'string_index_byte', 'string_index_pair', 'string_int_base', 'string_last_index_byte',
	'string_plus_many', 'string_plus_many_general', 'string_search_byte_rank',
	'string_to_ansi_not_null_terminated', 'tos', 'tos2', 'tos3', 'tos4', 'tos5', 'tos_clone',
	'trace_error', 'u128_to_bin', 'u128_to_hex', 'u64_to_hex', 'u64_to_hex_no_leading_zeros',
	'unbuffer_stdout', 'unhandled_exception_handler', 'utf32_decode_to_buffer', 'utf32_to_str',
	'utf32_to_str_no_malloc', 'utf8_char_len', 'utf8_decode_rune', 'utf8_grapheme_visible_length',
	'utf8_is_continuation', 'utf8_rune_visible_width', 'utf8_str_len', 'utf8_str_visible_length',
	'v3_multi_binary', 'v3_multi_cast', 'v3_multi_compare', 'v3_multi_count', 'v3_multi_divide',
	'v3_multi_format', 'v3_multi_get', 'v3_multi_index', 'v3_multi_mask', 'v3_multi_multiply',
	'v3_multi_negate', 'v3_multi_negative', 'v3_multi_put', 'v3_multi_shift', 'v3_packed_copy',
	'v3_packed_format', 'v3_packed_offset', 'v_getpid', 'v_gettid', 'v_ni_index', 'v_realloc',
	'v_segmentation_fault_handler', 'v_slice_index_i64', 'v_slice_index_u64', 'vcalloc', 'vcalloc_heap',
	'vcalloc_heap_nothrow', 'vcalloc_impl', 'vcalloc_noscan', 'vcalloc_scoped_impl', 'vcurrent_hash',
	'vfree_heap', 'vmemcmp', 'vmemcpy', 'vmemcpy_unchecked', 'vmemmove', 'vmemset', 'vqsort',
	'vsort_ptr_at', 'vstable_sort_merge', 'vstrlen', 'vstrlen_char', 'wide_to_ansi',
	'winapi_lasterr_str', 'write_buf_to_console', 'write_buf_to_console_kernel32',
	'write_buf_to_fd_kernel32', 'write_buf_to_fd_kernel32_or_exit', 'write_buf_to_fd_kernel32_status',
	'write_buf_to_fd_windows_non_minimal', 'write_buf_to_std_handle_kernel32', 'wtf8_from_wide',
	'wtf8_to_wide']

// v_runtime_prefixes start the names of more internal functions of `builtin`.
const v_runtime_prefixes = ['arena_', 'array_', 'autostr_', 'backtrace_', 'bsd_backtrace_', 'cu_',
	'drop_owned_', 'gc_', 'grapheme_', 'map_clone_', 'map_hash_', 'map_length_', 'new_array_from_',
	'new_map_', 'panic_', 'prealloc_', 'print_backtrace_', 'v_arena_', 'v_checked_', 'v_fixed_',
	'v_gcboehm_', 'vgc_', 'vmemory_', 'vrace_']

// NameKind is what a generated name is used for.
enum NameKind {
	type
	function
	method
	value // parameters, fields, enum cases
}

fn (kind NameKind) is_reserved(name string) bool {
	return match kind {
		.type {
			// V keeps single letters for generic types
			name.len == 1 || name in ['Array', 'Error', 'Option']
		}
		.function {
			name in v_keywords || name in v_builtin_types || name in v_builtin_functions
				|| name in ['errno', 'offsetof'] // C macros
				|| is_integer_type_name(name)
				|| name.ends_with('_t') // C types, like `size_t`
				|| v_runtime_prefixes.any(name.starts_with(it))
		}
		.method {
			name in v_keywords || name in ['str', 'free', 'errno']
		}
		.value {
			name in v_keywords || name in v_builtin_types || name in ['self', 'errno', 'panic',
				'panic_debug']
		}
	}
}

// is_integer_type_name reports whether `name` is `i` or `u` followed by digits. V reserves
// these names for integers of any width, like `u7`.
fn is_integer_type_name(name string) bool {
	return name.len > 1 && name[0] in [`i`, `u`] && name[1..].bytes().all(it.is_digit())
}

// Names allocates the names of one V scope.
struct Names {
mut:
	used map[string]bool
}

// add returns a free V name for the WIT names `words`, which are joined to one name.
// Reserved names get a trailing `_`. If the name is already used, it is
// qualified with `qualifier`, and with a number if that is not enough.
fn (mut n Names) add(kind NameKind, qualifier string, words ...string) string {
	mut name := v_name(kind, words)
	if name in n.used && qualifier != '' {
		mut qualified := [qualifier]
		qualified << words
		name = v_name(kind, qualified)
	}
	base := name
	for i := 2; name in n.used; i++ {
		name = '${base.trim_right('_')}_${i}'
	}
	n.used[name] = true
	return name
}

// v_name converts WIT names to a V name: `input-stream` is `input_stream` or `Input_stream`.
fn v_name(kind NameKind, words []string) string {
	mut name := words.map(it.to_lower().replace('-', '_').trim('_')).join('_')
	if kind == .type {
		name = name.capitalize()
	}
	return if kind.is_reserved(name) { '${name}_' } else { name }
}
