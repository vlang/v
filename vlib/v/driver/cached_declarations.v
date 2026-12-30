module driver

import os
import v.flat
import v.modulecache
import v.tempname
import v.types

// A build that reads a module from its cached interface gets every function of the
// module as a declaration, and each stage of the compiler then registers, indexes
// and visits all of them: for `builtin` and the modules it brings along that is
// some sixteen hundred functions, of which a small program calls a few dozen. The
// code of those functions is in the object of the module, so a declaration that
// nothing in the build can name is of no use to it. This file takes such
// declarations out of the AST before the stages run.
//
// What is taken out are plain functions and C function declarations, never
// methods: a method is found through its receiver type, by interfaces, by
// operators and by `str`, and none of those spells its name. A plain function is
// reached by its name only, from the program, from a function body that an
// interface carries, or from the code that the compiler generates. The names of
// the first two are in the AST. Those of the third are cached_runtime_function_names,
// cached_module_function_names and the names that markused seeds, and when
// generated C still names a function that was taken out, the build starts again
// with every declaration and records the name, so that the next build keeps it.
//
// A program that asks for its functions at run time, through `v.reflection`, is
// one where every declaration can be seen: nothing is taken out of it.

// cached_runtime_function_names are the plain functions of `builtin`, of its
// closure runtime and of `strconv`, `strings`, `hash` and `math.bits` that a stage
// of the compiler spells in a string literal: the functions that generated code
// can call without a call in the program. `cached_declarations_test.v` works the
// list out from the sources again and names what is missing here.
const cached_runtime_function_names = ['__as_cast', '__calloc', '__exit', '__free', '__malloc',
	'__malloc_align', '__new_array', '__new_array_aligned', '__new_array_noscan', 'arguments',
	'array_sort_move', 'atof64', 'atof_quick', 'atoi', 'autostr_addr_pop', 'autostr_addr_type_in_stack',
	'autostr_addr_type_push', 'bare_backtrace', 'bare_eprint', 'bare_panic', 'bare_print',
	'builtin_init', 'closure_create_in_pool', 'closure_create_with_data',
	'closure_create_with_data_and_drop', 'closure_data', 'closure_ensure_initialized', 'closure_init',
	'closure_runtime_state', 'closure_try_destroy', 'common_parse_int', 'common_parse_uint',
	'common_parse_uint2', 'copy', 'cstring_to_vstring', 'cu_checked_index', 'cut', 'cut_last',
	'cut_prefix', 'cut_suffix', 'data_to_hex_string', 'dice_coefficient', 'drop_owned',
	'drop_owned_v_interface', 'eprint', 'eprintln', 'error', 'error_with_code', 'exit', 'f64_to_decimal',
	'f64_to_decimal_exact_int', 'fabs', 'fast_string_eq', 'find_between_pair_rune',
	'find_between_pair_string', 'find_between_pair_u8', 'format_int', 'format_uint', 'free',
	'gc_runtime_init', 'hamming_distance', 'hamming_similarity', 'indent', 'is_digit', 'is_space',
	'isnil', 'jaro_similarity', 'jaro_winkler_similarity', 'levenshtein_distance',
	'levenshtein_distance_percentage', 'malloc', 'malloc_noscan', 'malloc_string_buffer',
	'malloc_uncollectable', 'malloc_uninit', 'map_clone_int_1', 'map_clone_int_16', 'map_clone_int_2',
	'map_clone_int_4', 'map_clone_int_8', 'map_clone_string', 'map_eq_int_1', 'map_eq_int_16',
	'map_eq_int_2', 'map_eq_int_4', 'map_eq_int_8', 'map_eq_string', 'map_free_nop', 'map_free_string',
	'map_hash_int_1', 'map_hash_int_16', 'map_hash_int_2', 'map_hash_int_4', 'map_hash_int_8',
	'map_hash_string', 'map_map_eq', 'memcpy', 'memdup', 'memdup_align', 'memdup_noscan', 'memmove',
	'memset', 'min', 'new_array_from_c_array', 'new_array_from_c_array_aligned',
	'new_array_from_c_array_no_alloc', 'new_array_from_c_array_noscan', 'new_array_from_c_array_range',
	'new_array_from_c_array_range_ni', 'new_builder', 'new_map', 'new_map_aligned', 'pad_left',
	'pad_right', 'panic', 'panic_debug', 'panic_frame_done', 'panic_frame_pop', 'panic_frame_push',
	'panic_frame_relink', 'panic_frames_reset', 'panic_recover_frame', 'parse_int', 'parse_uint',
	'parser', 'prealloc_scope_begin', 'prealloc_scope_end', 'prealloc_scope_free_after', 'print',
	'println', 'ptr_str', 'quote', 'random', 'realloc_data', 'recover', 'repeat', 'repeat_string',
	'string_plus_many', 'sum64', 'sum64_string', 'tos', 'tos2', 'tos3', 'tos4', 'tos5', 'v3_multi_cast',
	'v3_packed_copy', 'v3_packed_format', 'v3_packed_offset', 'v_arena_push', 'v_arena_scope_enter',
	'v_fixed_index', 'v_fixed_index_i64', 'v_fixed_index_u64', 'v_gettid', 'v_realloc', 'vcalloc',
	'vcalloc_noscan', 'vgc_create_thread', 'vgc_memdup_typed', 'vgc_pthread_create', 'vgc_root_alloc',
	'vgc_root_free', 'vgc_scan_range', 'vmemcmp', 'vmemcpy', 'vmemmove', 'vmemset', 'vrace_read',
	'vrace_readrange', 'vrace_thread_exit', 'vrace_write', 'vrace_writerange']

// cached_module_function_names are the plain functions of the other modules of
// vlib that a stage of the compiler spells in a string literal, with the name of
// their module: `dl.interface_export_find`, which the generator looks for and
// calls where a program can load a shared library, and leaves out without a word
// where it is not declared. `cached_declarations_test.v` works this list out again
// as well.
const cached_module_function_names = ['adler32.checksum', 'adler32.sum', 'base64.decode',
	'base64.decode_str', 'base64.encode', 'base64.encode_str', 'base64.url_decode',
	'base64.url_decode_str', 'big.integer_from_string', 'binary.big_endian_f32_at',
	'binary.big_endian_f64_at', 'binary.big_endian_u16', 'binary.big_endian_u16_at',
	'binary.big_endian_u16_end', 'binary.big_endian_u32', 'binary.big_endian_u32_at',
	'binary.big_endian_u32_end', 'binary.big_endian_u64', 'binary.big_endian_u64_at',
	'binary.big_endian_u64_end', 'binary.little_endian_f32_at', 'binary.little_endian_f64_at',
	'binary.little_endian_u16', 'binary.little_endian_u16_at', 'binary.little_endian_u16_end',
	'binary.little_endian_u32', 'binary.little_endian_u32_at', 'binary.little_endian_u32_end',
	'binary.little_endian_u64', 'binary.little_endian_u64_at', 'binary.little_endian_u64_end',
	'blake2b.sum160', 'blake2b.sum256', 'blake2b.sum384', 'blake2b.sum512', 'blake2s.sum128',
	'blake2s.sum160', 'blake2s.sum224', 'blake2s.sum256', 'blake3.sum256', 'blake3.sum_derive_key256',
	'blake3.sum_keyed256', 'crc32.sum', 'crc32.sum_crc32c', 'crc32.sum_crc32k', 'crc32.sum_crc32q',
	'crc32.sum_with_poly', 'crc64.sum', 'crc64.sum_with_poly', 'csv.new_reader_from_file',
	'debug.after_call_hook', 'debug.before_call_hook', 'decimal.from_string', 'dl.interface_export_find',
	'embed_file.join_chunks', 'executable.add_live_monitored_file', 'executable.new_live_reload_info',
	'executable.start_reloader', 'fnv.sum32', 'fnv.sum32a', 'fnv.sum64', 'fnv.sum64a', 'fnv1a.sum32',
	'fnv1a.sum64', 'hex.decode', 'hex.encode', 'html.escape', 'html.parse', 'html.parse_checked',
	'html.unescape', 'http.get', 'http.new_request', 'json2.decode', 'json2.decode_reuse',
	'json2.decode_standard', 'json2.encode', 'markdown.to_html', 'markdown.to_plaintext', 'math.abs',
	'math.fmod', 'math.min', 'md5.hexhash', 'md5.sum', 'net.parse_cidr', 'net.parse_ip',
	'orm.v_sql_query_data_add', 'orm.v_sql_query_data_parentheses', 'os.cp', 'os.dir', 'os.exec',
	'os.exists', 'os.exists_in_system_path', 'os.file_ext', 'os.file_name',
	'os.find_abs_path_of_executable', 'os.getenv', 'os.getenv_opt', 'os.getpid', 'os.is_abs_path',
	'os.is_dir', 'os.is_drive_rooted', 'os.is_executable', 'os.is_file', 'os.is_normal_path',
	'os.is_unc_path', 'os.join_path', 'os.join_path_single', 'os.kind_of_existing_path', 'os.ls',
	'os.mkdir', 'os.mkdir_all', 'os.mv', 'os.posix_get_error_msg', 'os.quoted_path', 'os.read_bytes',
	'os.read_file', 'os.real_path', 'os.rm', 'os.setenv', 'os.unsetenv', 'os.wait', 'os.walk',
	'os.win_volume_len', 'os.write_file', 'overflow.add_i8', 'rand.init', 'regex.regex_opt', 'sha1.sum',
	'sha256.hexhash', 'sha256.sum', 'sha256.sum224', 'sha256.sum256', 'sha3.sum224', 'sha3.sum256',
	'sha3.sum384', 'sha3.sum512', 'sha512.sum384', 'sha512.sum512', 'sha512.sum512_224',
	'sha512.sum512_256', 'sync.channel_select', 'sync.channel_select_lang', 'sync.channel_str',
	'sync.cpanic', 'sync.cpanic_errno', 'sync.new_channel_st', 'sync.should_be_zero', 'term.bg_black',
	'term.bg_blue', 'term.bg_cyan', 'term.bg_green', 'term.bg_hex', 'term.bg_magenta', 'term.bg_red',
	'term.bg_rgb', 'term.bg_white', 'term.bg_yellow', 'term.black', 'term.blue', 'term.bold',
	'term.bright_bg_black', 'term.bright_bg_blue', 'term.bright_bg_cyan', 'term.bright_bg_green',
	'term.bright_bg_magenta', 'term.bright_bg_red', 'term.bright_bg_white', 'term.bright_bg_yellow',
	'term.bright_black', 'term.bright_blue', 'term.bright_cyan', 'term.bright_green',
	'term.bright_magenta', 'term.bright_red', 'term.bright_white', 'term.bright_yellow', 'term.cyan',
	'term.dim', 'term.format', 'term.format_esc', 'term.format_rgb', 'term.gray', 'term.green',
	'term.hex', 'term.hidden', 'term.highlight_command', 'term.inverse', 'term.italic', 'term.magenta',
	'term.rapid_blink', 'term.red', 'term.reset', 'term.rgb', 'term.slow_blink', 'term.strikethrough',
	'term.underline', 'term.white', 'term.yellow', 'time.now', 'time.parse', 'time.parse_duration',
	'time.parse_format', 'time.sleep', 'time.ticks', 'time.vpc_now', 'time.vpc_now_darwin',
	'toml.decode', 'toml.encode', 'toml.parse_text', 'urllib.parse', 'utf8.validate_str',
	'xml.escape_text', 'xml.unescape_text', 'yaml.decode', 'yaml.encode']

// cached_function_name_patterns are the names that a stage of the compiler puts
// together when it runs, as far as its string literals show them: a name with
// interpolations in it, as `map_hash_int_${size}`, or one that is joined to
// something, as `name + '_str'`. `*` stands for a part that the stage fills in.
// No literal spells such a name in full, so a function that one of them fits
// stays. A pattern that is all one part to fill in after the name of a module, as
// `builtin.${name}`, qualifies a name that the stage got from elsewhere, and is not
// among them; neither is one that fits no function of vlib, which is the name of
// something else: a temporary, a type, a keyword. `cached_declarations_test.v`
// works this list out again too.
const cached_function_name_patterns = ['*.after_call_hook', '*.arg*', '*.attrs', '*.before_call_hook',
	'*.callstack', '*.callstack_push', '*.callstack_restore', '*.clone', '*.free', '*.json', '*.len',
	'*__param_*', '*_aligned', '*_break', '*_callback', '*_calls', '*_clone', '*_continue', '*_ctx',
	'*_free', '*_hash', '*_idx', '*_key_*', '*_map_key', '*_object', '*_source', '*_str',
	'*_thread_args', '*_value_*', '*data', '*defined', '*nil', '.arg*', 'arg*', 'main*',
	'map_clone_int_*', 'map_eq_int_*', 'map_hash_int_*', 'ptr_*', 'v3_multi_*', 'vpc_*_*']

// module_lifecycle_function_names are the functions that a program calls for each
// of its modules that has them, without a call in its source.
const module_lifecycle_function_names = ['init', 'cleanup']

// kept_cached_functions_file holds the functions that a build found generated C to
// name after it had taken their declarations out. It lies in the directory of the
// module cache, which belongs to one compiler and one configuration.
const kept_cached_functions_file = 'kept_cached_functions'

const v_internal_all_cached_declarations_flag = '-v3-internal-all-cached-declarations'
const v_internal_checker_notices_printed_flag = '-v3-internal-checker-notices-printed'

// V3PrunedDeclarations are the functions of cached interfaces that a build took
// out of its AST. `names[i]` is a V function that `modules[i]` declares; the C
// functions are in `short` only, with the names of the V functions.
struct V3PrunedDeclarations {
mut:
	count   int
	names   []string
	modules []string
	short   map[string]bool
}

// v_cached_function_is_prunable reports whether `node`, a declaration of a cached
// interface, is one that only its name leads to: a C function, or a V function
// without a receiver whose body is in the object of its module.
fn v_cached_function_is_prunable(a &flat.FlatAst, node &flat.Node) bool {
	// A name with a dot is that of a method: a static one has no receiver.
	if node.kind !in [.fn_decl, .c_fn_decl] || node.is_static_type_method()
		|| node.value.contains('.') {
		return false
	}
	if node.kind == .c_fn_decl {
		return true
	}
	if !node.is_mut {
		return false
	}
	for i in 0 .. node.children_count {
		child := a.child_node(node, i)
		if child.kind != .param || child.op == .dot {
			return false
		}
	}
	return true
}

// v_program_lists_its_functions reports whether a program of `a` can ask at run
// time which functions it has: the generator fills the tables of `v.reflection`
// from the declarations of the AST.
fn v_program_lists_its_functions(a &flat.FlatAst) bool {
	for node in a.nodes {
		if node.kind in [.module_decl, .import_decl]
			&& (node.value == 'reflection' || node.value.ends_with('.reflection')) {
			return true
		}
	}
	return false
}

// V3NamePattern is one of cached_function_name_patterns: the module that it
// names, or '' for any, and the parts of the name of a function between its `*`.
struct V3NamePattern {
	module_name string
	parts       []string
	// Whether a name has to start with the first part and end with the last.
	from_start bool
	to_end     bool
	// The byte that a name has to start with, and the one that it has to end
	// with, or 0 for any: most names are told apart from a pattern by those.
	first u8
	last  u8
}

// v_name_pattern takes the pattern `text` apart. `module.name` and the C name
// `module__name` both tell the module of a function; of a module with a longer
// name its last part is what counts, as it is what an interface declares. The
// name of a function can start with `__` itself: `builtin.__new_array` is
// `builtin____new_array` in C.
fn v_name_pattern(text string) V3NamePattern {
	mut module_name := ''
	mut name := text
	if dot := text.last_index('.') {
		module_name = text[..dot].all_after_last('.')
		name = text[dot + 1..]
	} else if last := text.last_index('__') {
		// Of four underscores the first two part the module from the name.
		separator := if last >= 2 && text[last - 2..last] == '__' { last - 2 } else { last }
		if separator > 0 {
			module_name = text[..separator].all_after_last('__')
			name = text[separator + 2..]
		}
	}
	parts := name.split('*').filter(it.len > 0)
	from_start := !name.starts_with('*')
	to_end := !name.ends_with('*')
	return V3NamePattern{
		// A module that the stage fills in is any module.
		module_name: if module_name.contains('*') { '' } else { module_name }
		parts:       parts
		from_start:  from_start
		to_end:      to_end
		first:       if from_start && parts.len > 0 { parts[0][0] } else { u8(0) }
		last:        if to_end && parts.len > 0 {
			parts.last()[parts.last().len - 1]
		} else {
			u8(0)
		}
	}
}

// v_name_fits_a_pattern reports whether one of `patterns` stands for the function
// `name` of the module `module_name`.
fn v_name_fits_a_pattern(patterns []V3NamePattern, module_name string, name string) bool {
	if name.len == 0 {
		return false
	}
	first := name[0]
	last := name[name.len - 1]
	for pattern in patterns {
		if (pattern.first != 0 && pattern.first != first)
			|| (pattern.last != 0 && pattern.last != last) {
			continue
		}
		if pattern.fits(module_name, name) {
			return true
		}
	}
	return false
}

// fits reports whether the function `name` of the module `module_name` is one
// that the pattern stands for.
fn (p &V3NamePattern) fits(module_name string, name string) bool {
	if p.parts.len == 0 || (p.module_name.len > 0 && p.module_name != module_name) {
		return false
	}
	mut pos := 0
	for i, part in p.parts {
		is_last := i == p.parts.len - 1
		if i == 0 && p.from_start {
			if !name.starts_with(part) {
				return false
			}
			if is_last && p.to_end {
				return name.len == part.len
			}
			pos = part.len
		} else if is_last && p.to_end {
			return name.len - part.len >= pos && name.ends_with(part)
		} else {
			found := name.index_after_(part, pos)
			if found < 0 {
				return false
			}
			pos = found + part.len
		}
	}
	return true
}

// prune_unreferenced_cached_functions takes the functions of cached interfaces that
// nothing in `a` names, and that are not among `keep`, out of `a`: their nodes and
// the nodes of their attributes become empty ones, which every stage passes over.
// A name counts wherever a node spells it, as an identifier, a callee, a field or
// a qualified name, so a function that only shares its name with something that is
// used stays in. `keep_in_modules` are functions that stay as well, each named with
// the last part of the name of its module, as `dl.interface_export_find`, and
// `keep_patterns` names with `*` for a part that is not known. Call it after every
// file is parsed and before the checker collects declarations.
fn prune_unreferenced_cached_functions(mut a flat.FlatAst, keep []string, keep_in_modules []string, keep_patterns []string) V3PrunedDeclarations {
	mut pruned := V3PrunedDeclarations{}
	if a.cached_header_sources.len == 0 || v_program_lists_its_functions(a) {
		return pruned
	}
	// A function that is exported, or that its module marks as used, is one that
	// something outside the build reaches: its declaration stays.
	mut rooted := []bool{len: a.nodes.len}
	for node in a.nodes {
		if node.kind == .directive && node.value.starts_with('@attributes:') {
			decl_id := node.value['@attributes:'.len..].int()
			if decl_id >= 0 && decl_id < rooted.len {
				for attribute in node.generic_params() {
					if attribute.all_before(':').trim_space() in ['export', 'markused'] {
						rooted[decl_id] = true
					}
				}
			}
		}
	}
	// The signature of a candidate names nothing that a build could need it for.
	mut in_candidate := []bool{len: a.nodes.len}
	mut candidates := []int{}
	mut candidate_modules := []string{}
	for node in a.nodes {
		if node.kind != .file || node.value !in a.cached_header_sources {
			continue
		}
		mut module_name := ''
		for i in 0 .. node.children_count {
			child_id := a.child(&node, i)
			child := a.node(child_id)
			if child.kind == .module_decl {
				module_name = child.value
			} else if !rooted[int(child_id)] && v_cached_function_is_prunable(a, child) {
				in_candidate[int(child_id)] = true
				candidates << int(child_id)
				candidate_modules << module_name
				for j in 0 .. child.children_count {
					in_candidate[int(a.child(child, j))] = true
				}
			}
		}
	}
	if candidates.len == 0 {
		return pruned
	}
	mut named := map[string]bool{}
	for name in keep {
		named[name] = true
		if name.contains('.') {
			named[name.all_after_last('.')] = true
		}
	}
	for idx, node in a.nodes {
		if in_candidate[idx] || node.value_text().len == 0 || node.kind in [
			.string_literal,
			.int_literal,
			.float_literal,
			.char_literal,
			.file,
			.directive,
			.empty,
		] {
			continue
		}
		named[node.value_text()] = true
		if node.value_text().contains('.') {
			named[node.value_text().all_after_last('.')] = true
		}
	}
	mut kept_in_module := map[string]bool{}
	for name in keep_in_modules {
		kept_in_module[name] = true
	}
	patterns := keep_patterns.map(v_name_pattern(it))
	mut taken_out := []bool{len: a.nodes.len}
	for i, id in candidates {
		node := a.nodes[id]
		short := node.value.all_after_last('.')
		module_name := candidate_modules[i].all_after_last('.')
		if named[node.value] || named[short] || kept_in_module['${module_name}.${short}']
			|| v_name_fits_a_pattern(patterns, module_name, short) {
			continue
		}
		a.nodes[id].kind = .empty
		taken_out[id] = true
		pruned.count++
		pruned.short[short] = true
		// The prototype of a C function is that of its header: the generator has
		// none to give, and cannot miss it.
		if node.kind == .fn_decl {
			pruned.names << node.value
			pruned.modules << candidate_modules[i]
		}
	}
	if pruned.count == 0 {
		return pruned
	}
	// The attributes of a declaration are a node of their own that names it.
	for idx, node in a.nodes {
		if node.kind == .directive && node.value.starts_with('@attributes:') {
			decl_id := node.value['@attributes:'.len..].int()
			if decl_id >= 0 && decl_id < taken_out.len && taken_out[decl_id] {
				a.nodes[idx].kind = .empty
			}
		}
	}
	return pruned
}

// v_kept_cached_functions returns the names that earlier builds recorded with
// v_remember_kept_cached_functions.
fn v_kept_cached_functions(manager &modulecache.Manager) []string {
	content := os.read_file(os.join_path_single(manager.dir, kept_cached_functions_file)) or {
		return []string{}
	}
	return content.split_into_lines().filter(it.len > 0)
}

// v_remember_kept_cached_functions adds `names` to the functions that the builds
// of this module cache keep the declarations of.
fn v_remember_kept_cached_functions(manager &modulecache.Manager, names []string) {
	if names.len == 0 || !manager.ensure_dir() {
		return
	}
	mut kept := v_kept_cached_functions(manager)
	for name in names {
		if name !in kept && !name.contains_any(' \t\r\n') {
			kept << name
		}
	}
	kept.sort()
	path := os.join_path_single(manager.dir, kept_cached_functions_file)
	tmp := '${path}.tmp.${tempname.unique_token()}'
	os.write_file(tmp, kept.join('\n') + '\n') or {
		os.rm(tmp) or {}
		return
	}
	os.mv(tmp, path) or { os.rm(tmp) or {} }
}

// v_pruned_functions_named_in returns the functions that were taken out and that
// `text`, a message of the checker or of the C compiler, spells.
fn v_pruned_functions_named_in(text string, pruned &V3PrunedDeclarations) []string {
	mut found := []string{}
	if pruned.count == 0 {
		return found
	}
	mut i := 0
	for i < text.len {
		c := text[i]
		if !(c.is_letter() || c == `_`) {
			i++
			continue
		}
		start := i
		for i < text.len && (text[i].is_letter() || text[i].is_digit() || text[i] == `_`) {
			i++
		}
		word := text[start..i]
		// The C name of a function of a module starts with the name of the module.
		short := if word.contains('__') { word.all_after_last('__') } else { word }
		for candidate in [word, short] {
			if candidate.len > 0 && pruned.short[candidate] && candidate !in found {
				found << candidate
			}
		}
	}
	return found
}

// restart_v_with_all_cached_declarations starts the build again with every
// declaration of the cached interfaces. `learned` are the functions that this build
// should have kept; `notices_printed` says that the checker has printed its notices
// and warnings, which the build that follows must not print again.
fn restart_v_with_all_cached_declarations(manager &modulecache.Manager, reason string, learned []string, notices_printed bool) {
	v_remember_kept_cached_functions(manager, learned)
	if os.getenv('V3_CACHE_TRACE') != '' {
		eprintln('  V3 cached declarations: starting again with all of them: ${reason}')
	}
	mut args := [v_internal_all_cached_declarations_flag]
	if notices_printed {
		args << v_internal_checker_notices_printed_flag
	}
	restart_v_with_args(args, '')
}

// restart_v_for_errors_of_pruned_build starts a build that left functions out
// again with every declaration when a stage reports errors, before any of them is
// printed. What a stage says about a program can depend on the declarations that it
// knows, as the names that an error suggests do: the build that reports errors is
// one that has them all. The functions that `messages` spell are kept from then on.
fn restart_v_for_errors_of_pruned_build(manager &modulecache.Manager, messages []string, pruned &V3PrunedDeclarations, notices_printed bool) {
	if pruned.count == 0 || messages.len == 0 {
		return
	}
	mut named := []string{}
	for message in messages {
		for name in v_pruned_functions_named_in(message, pruned) {
			if name !in named {
				named << name
			}
		}
	}
	restart_v_with_all_cached_declarations(manager, 'a stage reports errors', named, notices_printed)
}

// restart_v_for_checker_errors_of_pruned_build is
// restart_v_for_errors_of_pruned_build for the errors of the checker.
fn restart_v_for_checker_errors_of_pruned_build(manager &modulecache.Manager, errors []types.TypeError, pruned &V3PrunedDeclarations, notices_printed bool) {
	if pruned.count == 0 || errors.len == 0 {
		return
	}
	mut messages := []string{cap: errors.len}
	for error in errors {
		messages << error.msg
		messages << error.details
	}
	restart_v_for_errors_of_pruned_build(manager, messages, pruned, notices_printed)
}

// v_c_output_reports_source_error reports whether `output`, what a C compiler
// printed, has an error at a position in a source: `file:line: error` or
// `file:line:column: error`. An error of the link has no such position, and no
// declaration that a build left out can be its cause.
fn v_c_output_reports_source_error(output string) bool {
	mut pos := 0
	for {
		found := output.index_after_(': error', pos)
		if found < 0 {
			return false
		}
		if found > 0 && output[found - 1].is_digit() {
			return true
		}
		pos = found + 1
	}
	return false
}
