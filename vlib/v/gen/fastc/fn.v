module fastc

import v.flat
import os
import strings
import v.cmdexec
import v.gen.c.naming
import v.pref
import v.token
import v.scanner

fn (mut g Parser) run() !string {
	g.next()
	g.parse_top_level_items(false)!
	generated := fastc_take_string(mut g.out)
	g.drain_pending_mono()!
	for prototype in g.anon_prototypes {
		g.protos.write_string(prototype)
	}
	return generated
}

// drain_pending_mono generates every on-demand generic instance queued during the main
// parse (and any nested instances their own bodies queue via the `$for` unroll), appending
// each one's C to `g.out` / `g.protos` by re-parsing it as an ordinary function or method.
fn (mut g Parser) drain_pending_mono() ! {
	for g.pending_mono.len > 0 {
		req := g.pending_mono[0]
		g.pending_mono = g.pending_mono[1..].clone()
		src := g.generic_method_sources[req.source_key] or { continue }
		g.used_generic_sources << req.source_key
		mut instance := g.render_mono_method(src, req.concrete)
		if instance.source == '' {
			continue
		}
		instance = g.erase_mono_generic_type_arguments(instance, src)
		if fastc_is_json2_voidptr_element_check(req, src) {
			if body_open := instance.source.index('{') {
				instance = fastc_apply_mapped_source_edits(instance, [FastcSourceEdit{
					start:       body_open + 1
					end:         instance.source.len
					replacement: '\nreturn false\n}'
				}])
			}
		}
		start := g.out.len
		g.parse_mono_instance(instance) or {
			return error('generic instance `${req.source_key}[${req.concrete_text()}]`: ${err.msg()}')
		}
		definition := g.out.after(start)
		if definition != '' {
			mono_name := fastc_monomorphized_name(src.name, req.concrete_text())
			c_name := if src.receiver_type == u32(0) {
				g.c_function_name_for_key(fastc_function_key(src.module_name, mono_name))
			} else {
				fastc_method_c_name(src.module_name, src.receiver_type_text(), mono_name)
			}
			g.generated_mono[c_name] = true
			g.mono_definitions[c_name] = definition
		}
	}
}

// fastc_is_json2_voidptr_element_check scopes the erased-placeholder fallback to
// json2's internal decoder helper. A user method with the same ordinary name must
// retain its specialized body.
fn fastc_is_json2_voidptr_element_check(req FastcMonoRequest, src FastcGenericMethodSource) bool {
	normalized_path := src.path.replace('\\', '/')
	return req.concrete == flat.source_type_voidptr && src.name == 'check_element_type_valid' && (src.receiver_type == flat.source_type_id('json2__Decoder') || flat.source_type_id('_json2__Decoder') in flat.source_type_syntax(src.receiver_type).underscore_suffixes()) && normalized_path.ends_with('/vlib/json2/decode_sumtype.v')
}

// reset_lookup_memos discards the per-file name lookup memos. They are keyed
// by the bare name only, so they are valid for exactly one module and import
// context and must be reset whenever the parser switches to another one.
@[unsafe]
fn (mut g Parser) reset_lookup_memos() {
	g.unqualified_key_memo = map[string]string{}
	g.global_key_memo = map[string]string{}
	g.nonlocal_name_type_memo = flat.TypeTextBindings{}
	g.resolved_name_memo = map[string]string{}
	g.declared_type_key_memo = map[u32]FastcMemoEntry{}
	g.type_memo = map[i64]FastcTypeMemoEntry{}
	g.method_key_memo = map[u32]map[string]string{}
	g.field_memo = map[u32]map[string]&FastcStructField{}
	g.last_field = unsafe { nil }
	g.last_field_known = false
}

// parse_mono_instance reparses a concrete instance with its defining file's module,
// imports, translated status, and original source positions.
fn (mut g Parser) parse_mono_instance(instance FastcSourceFile) ! {
	file := token.File.unindexed(instance.path, instance.source.len)
	g.path = instance.path
	g.module_name = instance.header.module_name
	g.imports = instance.header.imports.clone()
	g.translated = instance.header.translated
	g.source_offset = instance.source_offset
	g.source_origins = instance.source_origins
	// The lookup memos are keyed by bare name and answer for the current
	// module and imports, so they must not carry over into another module.
	g.reset_lookup_memos()
	g.source_line_offset = instance.source_line_offset
	g.source_column_offset = instance.source_column_offset
	g.s = scanner.new_scanner(g.prefs, .normal)
	g.s.init(file, instance.source)
	g.next()
	if g.tok in [.key_pub, .key_static] {
		g.next()
	}
	if g.tok == .key_fn {
		previous_drain := g.in_mono_drain
		g.in_mono_drain = true
		g.parse_function(true)!
		g.in_mono_drain = previous_drain
	}
}

fn (mut g Parser) parse_top_level_items(stop_at_block_end bool) ! {
	for g.tok != .eof {
		g.skip_semicolons()
		if stop_at_block_end && g.tok == .rcbr {
			g.next()
			g.skip_semicolons()
			return
		}
		if g.tok == .eof {
			break
		}
		if g.selfhost && g.tok == .rcbr {
			g.next()
			continue
		}
		mut item_enabled := true
		g.pending_direct_array_access = false
		g.next_declaration_is_unsafe = false
		for g.tok == .attribute {
			item_enabled = g.skip_attribute()! && item_enabled
			g.skip_semicolons()
		}
		if g.tok == .key_module {
			g.parse_module()!
			continue
		}
		if g.tok == .key_import {
			g.skip_import()!
			continue
		}
		if g.tok == .hash {
			g.parse_c_directive()!
			continue
		}
		if g.selfhost && g.tok == .dollar {
			g.parse_top_level_comptime_if()!
			continue
		}
		if g.tok == .key_pub || g.tok == .key_static {
			g.next()
		}
		if g.tok in [.key_struct, .key_union, .key_enum, .key_interface, .key_type, .key_const,
			.key_global] {
			g.skip_top_level_declaration()!
			continue
		}
		if g.tok == .key_fn {
			out_start := g.out.len
			proto_start := g.protos.len
			g.parse_function(item_enabled)!
			g.record_function_span(out_start, proto_start)
			continue
		}
		if g.has_main {
			return g.unsupported('top-level `${g.token_source()}` after `main`')
		}
		if g.selfhost {
			return g.unsupported('unexpected top-level `${g.token_source()}` token `${g.tok.str()}`')
		}
		g.parse_script()!
		break
	}
	if stop_at_block_end {
		return g.unsupported('unfinished top-level compile-time block')
	}
}

fn (mut g Parser) parse_c_directive() ! {
	directive := g.lit.trim_space()
	g.next()
	if directive == 'flag' || directive.starts_with('flag ') || directive == 'pkgconfig' || directive.starts_with('pkgconfig ') {
		if directive.starts_with('flag ') {
			mut rest := directive['flag '.len..].trim_space()
			// A platform-qualified `#flag <os> ...` that names a different target is
			// inert for this build; skip it instead of rejecting the whole program,
			// mirroring the `#include <os>` target filtering below.
			qualifier := rest.all_before(' ')
			if enabled := fastc_directive_target_enabled(qualifier, g.prefs) {
				if !enabled {
					return
				}
				rest = rest.all_after(qualifier).trim_space()
			}
			expanded, enabled := fastc_expand_existing_path_macros(rest, g.prefs.vroot, g.path)!
			if !enabled {
				return
			}
			rest = expanded
			// Retain native inputs and link/header search flags for TinyCC.
			if fastc_flag_is_skippable(rest) {
				g.c_flags << fastc_c_flag_args(rest, g.prefs.vroot, g.path)!
				return
			}
			// A `#flag -DNAME` / `-DNAME=value` preprocessor define affects the C that
			// follows (e.g. the sqlite3 header/binding); emit it as a `#define` so the
			// definition is in effect, skipping any link/header flags mixed alongside.
			if defines := fastc_flag_defines(rest) {
				g.c_flags << fastc_c_flag_args(rest, g.prefs.vroot, g.path)!
				for define in defines {
					g.out.writeln(define)
				}
				return
			}
		}
		if directive == 'pkgconfig' || directive.starts_with('pkgconfig ') {
			packages := directive.all_after('pkgconfig').trim_space()
			g.c_flags << fastc_pkgconfig_flags(packages)!
			return
		}
		return g.unsupported('C build directive `#${directive}`')
	}
	mut c_directive := fastc_resolve_c_pseudo_paths(directive, g.prefs.vroot, g.path)
	if c_directive.starts_with('insert ') {
		c_directive = 'include ' + c_directive['insert '.len..]
	}
	// Ordinary headers already precede the generated V declarations.
	preinclude := c_directive.starts_with('preinclude ')
	if preinclude {
		c_directive = 'include ' + c_directive['preinclude '.len..]
	}
	if c_directive.starts_with('include ') {
		remainder := c_directive['include '.len..]
		qualifier := remainder.all_before(' ')
		if enabled := fastc_directive_target_enabled(qualifier, g.prefs) {
			if !enabled {
				return
			}
			c_directive = 'include ' + remainder.all_after(' ')
		}
	}
	if c_directive == '' {
		return g.unsupported('empty C directive')
	}
	if c_directive.starts_with('if') {
		// `#if`, `#ifdef` and `#ifndef` open a C conditional.
		g.c_conditional_depth++
	} else if c_directive.starts_with('endif') && g.c_conditional_depth > 0 {
		g.c_conditional_depth--
	}
	mut lines := ['#${c_directive}']
	if c_directive.starts_with('include ')
		&& c_directive.contains('/thirdparty/stdatomic/nix/atomic.h')
		&& g.prefs.target.arch == 'arm64' && g.prefs.ccompiler in ['tinyc', 'tcc'] {
		// TinyCC emits C99 extern-inline ARM64 support functions in each split
		// unit. Weak definitions let the linker share those identical helpers.
		// glibc can define __attribute__ as an empty macro for TinyCC.
		lines = ['#define inline __attribute((weak)) inline', '#${c_directive}', '#undef inline']
	}
	// A top-level preinclude goes to a list of its own, with the lines written around it, and
	// generate_source_pieces writes that list before the GC thread redirects, as the C backend
	// writes its preincludes before its own. One inside a C conditional, or of an Objective-C
	// implementation file, stays in place as an ordinary include.
	if preinclude && g.c_conditional_depth == 0
		&& !fastc_native_implementation_include('#${c_directive}') {
		g.preinclude_lines << lines
		return
	}
	for line in lines {
		g.out.writeln(line)
	}
}

fn fastc_c_flag_args(raw string, vroot string, source_file string) ![]string {
	selected, enabled := fastc_expand_existing_path_macros(raw, vroot, source_file)!
	if !enabled {
		return []string{}
	}
	expanded := fastc_resolve_c_pseudo_paths(selected, vroot, source_file)
	mut args := cmdexec.split_args(expanded) or {
		return error('fastc parser cannot split C build flag `${raw}`')
	}
	base_dir := if source_file.len > 0 { os.dir(os.real_path(source_file)) } else { os.getwd() }
	mut resolve_next_path := false
	for i, arg in args {
		if resolve_next_path {
			if !os.is_abs_path(arg) {
				args[i] = os.join_path(base_dir, arg)
			}
			resolve_next_path = false
			continue
		}
		if arg in ['-I', '-L', '-F', '-isystem', '-iquote', '-idirafter'] {
			resolve_next_path = true
			continue
		}
		for prefix in ['-I', '-L', '-F'] {
			if arg.starts_with(prefix) && arg.len > prefix.len {
				path := arg[prefix.len..]
				if !os.is_abs_path(path) {
					args[i] = prefix + os.join_path(base_dir, path)
				}
				break
			}
		}
		if fastc_flag_is_native_input(arg) && !os.is_abs_path(arg) {
			args[i] = os.join_path(base_dir, arg)
		}
		resolved_arg := args[i]
		if resolved_arg.ends_with('.o') && !os.is_file(resolved_arg) {
			c_source := resolved_arg[..resolved_arg.len - 2] + '.c'
			if os.is_file(c_source) {
				args[i] = c_source
			}
		}
	}
	return args
}

// fastc_expand_existing_path_macros selects the first existing native input or
// search path. An unmatched optional macro disables the entire flag directive.
fn fastc_expand_existing_path_macros(raw string, vroot string, source_file string) !(string, bool) {
	mut result := raw
	for {
		first_index := result.index(r'$first_existing') or { -1 }
		when_index := result.index(r'$when_first_existing') or { -1 }
		if first_index < 0 && when_index < 0 {
			return result, true
		}
		optional := when_index >= 0 && (first_index < 0 || when_index < first_index)
		index := if optional { when_index } else { first_index }
		macro_name := if optional { r'$when_first_existing' } else { r'$first_existing' }
		open_index := index + macro_name.len
		if open_index >= result.len || result[open_index] != `(` {
			return error('fastc parser requires parentheses after `${macro_name}`')
		}
		mut quote := u8(0)
		mut close_index := -1
		for i := open_index + 1; i < result.len; i++ {
			ch := result[i]
			if ch in [`'`, `"`] {
				if quote == 0 {
					quote = ch
				} else if quote == ch {
					quote = 0
				}
			} else if ch == `)` && quote == 0 {
				close_index = i
				break
			}
		}
		if close_index < 0 {
			return error('fastc parser cannot close `${macro_name}`')
		}
		mut selected := ''
		mut candidates := []string{}
		for value in fastc_existing_path_candidates(result[open_index + 1..close_index]) {
			path := fastc_resolve_c_pseudo_paths(value.trim(' \t\r\n\'"'), vroot, source_file)
			if path == '' {
				continue
			}
			candidates << path
			if selected == '' && os.exists(path) {
				selected = path
			}
		}
		if selected == '' {
			if optional {
				return '', false
			}
			return error('none of the paths ${candidates} exist')
		}
		result = result[..index] + os.quoted_path(selected) + result[close_index + 1..]
	}
	return result, true
}

// fastc_existing_path_candidates splits candidates at commas outside quoted filenames.
fn fastc_existing_path_candidates(text string) []string {
	mut values := []string{}
	mut quote := u8(0)
	mut start := 0
	for i, ch in text {
		if ch in [`'`, `"`] {
			if quote == 0 {
				quote = ch
			} else if quote == ch {
				quote = 0
			}
		} else if ch == `,` && quote == 0 {
			values << text[start..i]
			start = i + 1
		}
	}
	values << text[start..]
	return values
}

fn fastc_pkgconfig_flags(raw string) ![]string {
	args := pref.pkgconfig_flags_args(raw) or {
		return error('fastc parser cannot split `#pkgconfig ${raw}`')
	}
	if args.len == 0 {
		return error('fastc parser requires a package name after `#pkgconfig`')
	}
	// Native directive resolution can run after FastC has reserved a large
	// source graph. Use the lightweight POSIX spawn path instead of forking
	// the compiler's address space just to query package flags.
	result := os.exec(['pkg-config', ...args])
	if result.exit_code != 0 {
		return error('fastc parser cannot resolve `#pkgconfig ${raw}`: ${result.output.trim_space()}')
	}
	return cmdexec.split_args(result.output.trim_space()) or {
		return error('fastc parser cannot split flags for `#pkgconfig ${raw}`')
	}
}

// fastc_flag_is_native_input reports whether a flag is a native source or link input.
// A `.def` file names DLL exports for Windows TinyCC to import (math's fma).
pub fn fastc_flag_is_native_input(flag string) bool {
	return !flag.starts_with('-') && (flag.ends_with('.c') || flag.ends_with('.m') || flag.ends_with('.mm') || flag.ends_with('.o')
		|| flag.ends_with('.a') || flag.ends_with('.obj') || flag.ends_with('.lib')
		|| flag.ends_with('.def') || flag.ends_with('.dylib') || flag.ends_with('.so')
		|| flag.contains('.so.'))
}

// fastc_deduplicate_native_files keeps shared helper definitions out of the link twice.
fn fastc_deduplicate_native_files(flags []string) []string {
	if flags.len < 2 {
		return flags
	}
	mut result := []string{cap: flags.len}
	mut seen := map[string]bool{}
	mut operand := false
	for flag in flags {
		if operand {
			result << flag
			operand = false
			continue
		}
		if flag in ['-I', '-L', '-F', '-D', '-U', '-x', '-include', '-imacros', '-isystem', '-iquote',
			'-idirafter', '-iprefix', '-iwithprefix', '-iwithprefixbefore', '-isysroot', '--sysroot',
			'-target', '-arch', '-framework', '-weak_framework', '-Xlinker', '-force_load', '-o',
			'-MF', '-MT', '-MQ', '-l', '-weak_library', '-rpath'] {
			result << flag
			operand = true
			continue
		}
		if !flag.starts_with('-') && (flag.ends_with('.c') || flag.ends_with('.m')
			|| flag.ends_with('.mm') || flag.ends_with('.o') || flag.ends_with('.obj')) {
			if flag in seen {
				continue
			}
			seen[flag] = true
		}
		result << flag
	}
	return result
}

// fastc_flag_is_skippable reports whether a `#flag` payload only affects native
// compilation or linking, so the parser can leave it to the TinyCC driver.
fn fastc_flag_is_skippable(flag string) bool {
	tokens := cmdexec.split_args(flag) or { return false }
	if tokens.len == 0 {
		return false
	}
	mut i := 0
	for i < tokens.len {
		part := tokens[i]
		// Search-path / include / library flags whose operand can be a SEPARATE
		// token (`-I <path>`, `-l <lib>`): skip the flag and its operand.
		if part in ['-I', '-L', '-l', '-F', '-rpath', '-isystem', '-iquote', '-idirafter'] {
			i += 2
			continue
		}
		// `-ffp-contract=` only changes floating point code generation; TinyCC never
		// contracts, and Clang honors it.
		if part.starts_with('-l') || part.starts_with('-L') || part.starts_with('-Wl') || part.starts_with('-rpath') || part.starts_with('-I') || part.starts_with('-F') || part.starts_with('-ffp-contract=') || part in [
			'-pthread',
			'-fobjc-arc',
			'-fno-objc-arc',
			'-fblocks',
		] {
			i++
			continue
		}
		if part in ['-framework', '-weak_framework', '-weak_library', '-Xlinker'] {
			// Skip the operand that names the framework/library too.
			i += 2
			continue
		}
		// Warning options such as `-Wno-psabi` only change diagnostics.
		if part.starts_with('-W') && part.len > 2 {
			i++
			continue
		}
		// Bare native inputs are resolved and passed to the TinyCC driver.
		if fastc_flag_is_native_input(part) {
			i++
			continue
		}
		return false
	}
	return true
}

// fastc_directive_target_enabled reports, for a `#flag` or `#include` target prefix,
// whether it names this build's target, by the C backend's rule; none when the word
// is not a target prefix.
fn fastc_directive_target_enabled(prefix string, prefs &pref.Preferences) ?bool {
	if target_os := pref.directive_target_os(prefix) {
		return target_os == prefs.target.os
	}
	if target_arch := pref.directive_target_arch(prefix) {
		return target_arch == prefs.target.arch
	}
	return none
}

// fastc_flag_defines returns the `#define` and `#undef` lines for a `#flag` payload made
// up of `-DNAME` / `-DNAME=value` / `-UNAME` preprocessor options (link/header flags mixed
// in are skipped). Returns none if the payload has no such option or contains anything else.
fn fastc_flag_defines(flag string) ?[]string {
	tokens := flag.fields()
	if tokens.len == 0 {
		return none
	}
	mut defines := []string{}
	mut has_define := false
	mut i := 0
	for i < tokens.len {
		part := tokens[i]
		i++
		if part.starts_with('-D') {
			body := part[2..]
			if body == '' {
				return none
			}
			has_define = true
			if body.contains('=') {
				defines << '#define ${body.all_before('=')} ${body.all_after('=')}'
			} else {
				defines << '#define ${body} 1'
			}
			continue
		}
		if part.starts_with('-U') && part.len > 2 {
			has_define = true
			defines << '#undef ${part[2..]}'
			continue
		}
		// Link/header flags mixed in are skipped, including a SEPARATE operand
		// (`-l <lib>`, `-I <path>`), as in fastc_flag_is_skippable.
		if part in ['-I', '-L', '-l'] {
			i++
			continue
		}
		if part.starts_with('-l') || part.starts_with('-L') || part.starts_with('-I') || part.starts_with('-Wl') || part.starts_with('-rpath') || part == '-pthread' {
			continue
		}
		return none
	}
	if !has_define {
		return none
	}
	return defines
}

fn (mut g Parser) skip_attribute() !bool {
	if g.tok != .attribute {
		return true
	}
	g.next()
	mut depth := 1
	mut has_condition := false
	mut condition_value := true
	mut at_item_start := true
	mut has_noalloc := false
	mut has_allocator := false
	mut has_ffi := false
	mut has_nosuspend := false
	for depth > 0 {
		if g.tok == .eof {
			return g.unsupported('unfinished attribute')
		}
		if depth == 1 && at_item_start && g.tok == .key_if {
			if has_condition {
				return g.unsupported('multiple conditional attributes')
			}
			has_condition = true
			g.next()
			condition_value = g.parse_comptime_or()!
			if g.tok !in [.semicolon, .rsbr] {
				return g.unsupported('conditional attribute expression near `${g.token_source()}`')
			}
			continue
		}
		if depth == 1 && g.tok == .name && g.lit == 'direct_array_access' {
			g.pending_direct_array_access = true
		}
		if depth == 1 && at_item_start && g.tok == .name && g.lit == 'noalloc' {
			has_noalloc = true
		}
		if depth == 1 && at_item_start && g.tok == .name && g.lit == 'allocator' {
			has_allocator = true
		}
		if depth == 1 && at_item_start && g.tok == .name
			&& g.lit in ['nonnull', 'noescape', 'len_of', 'returns_owned', 'returns_borrowed'] {
			has_ffi = true
		}
		if depth == 1 && at_item_start && g.tok == .name && g.lit == 'nosuspend' {
			has_nosuspend = true
		}
		if depth == 1 && at_item_start && g.tok == .key_unsafe {
			// `@[unsafe]` marks the whole function body as an unsafe region.
			g.next_declaration_is_unsafe = true
		}
		if depth == 1 && g.tok == .semicolon {
			at_item_start = true
		} else if depth == 1 {
			at_item_start = false
		}
		if g.tok == .lsbr {
			depth++
		} else if g.tok == .rsbr {
			depth--
		}
		g.next()
	}
	if has_allocator {
		return g.unsupported('@[allocator] contexts; use the C backend')
	}
	if has_noalloc || has_nosuspend {
		// FastC emits C without the allocation-contract checker. Only foreign
		// declarations may carry trusted contracts on this backend.
		mut look := g.s
		mut next := g.tok
		for next == .semicolon || next == .attribute {
			next = if next == .attribute { fastc_skip_attribute(mut look)! } else { look.scan() }
		}
		if next in [.key_pub, .key_static] {
			next = look.scan()
		}
		if next != .key_fn || look.scan() != .name || look.lit != 'C' || look.scan() != .dot {
			if has_noalloc && has_nosuspend {
				return g.unsupported('@[noalloc, nosuspend] contracts; use the C backend')
			} else if has_nosuspend {
				return g.unsupported('@[nosuspend] contracts; use the C backend')
			}
			return g.unsupported('@[noalloc] contracts; use the C backend')
		}
	}
	if has_ffi {
		// FastC emits C without the FFI lifetime checker. Only foreign
		// declarations may carry trusted contracts on this backend.
		mut look := g.s
		mut next := g.tok
		for next == .semicolon || next == .attribute {
			next = if next == .attribute { fastc_skip_attribute(mut look)! } else { look.scan() }
		}
		if next in [.key_pub, .key_static] {
			next = look.scan()
		}
		if next != .key_fn || look.scan() != .name || look.lit != 'C' || look.scan() != .dot {
			return g.unsupported('@[ffi] contracts; use the C backend')
		}
	}
	return if has_condition { condition_value } else { true }
}

fn (mut g Parser) skip_top_level_declaration() ! {
	body_declaration := g.tok in [.key_struct, .key_union, .key_enum, .key_interface]
	type_declaration := g.tok == .key_type
	global_declaration := g.tok == .key_global
	mut brace_depth := 0
	mut paren_depth := 0
	mut bracket_depth := 0
	mut previous := token.Token.unknown
	for g.tok != .eof {
		if !body_declaration && !type_declaration && brace_depth == 0 && paren_depth == 0
			&& bracket_depth == 0 && previous in [.name, .number, .string, .char, .rpar, .rsbr,
			.rcbr, .not, .question, .key_true, .key_false, .key_none]
			&& g.tok in [.key_fn, .key_pub, .key_const, .key_global, .key_struct, .key_union,
				.key_enum, .key_interface, .key_type]
			&& !(global_declaration && previous == .name && g.tok == .key_fn) {
			// A `fn` right after a global's name is its function type.
			return
		}
		previous = g.tok
		if g.tok == .lcbr {
			brace_depth++
		} else if g.tok == .rcbr {
			if brace_depth == 0 {
				return
			}
			brace_depth--
			g.next()
			if body_declaration && brace_depth == 0 {
				g.skip_semicolons()
				return
			}
			continue
		} else if g.tok == .lpar {
			paren_depth++
		} else if g.tok == .rpar && paren_depth > 0 {
			paren_depth--
		} else if g.tok == .lsbr {
			bracket_depth++
		} else if g.tok == .rsbr && bracket_depth > 0 {
			bracket_depth--
		} else if g.tok == .semicolon && brace_depth == 0 && paren_depth == 0 && bracket_depth == 0 {
			g.next()
			if type_declaration && g.tok == .pipe {
				continue
			}
			// A constant or global value can continue on the next line with a leading
			// binary operator (`|| other`); no top-level item starts with one.
			if !body_declaration && !type_declaration && fastc_token_continues_top_level_value(g.tok) {
				continue
			}
			return
		}
		g.next()
	}
}

fn (mut g Parser) next() {
	g.tok = g.s.scan()
	g.lit = g.s.lit
}

fn (mut g Parser) temporary_name(_ string) string {
	name := '__v${g.temp_id}'
	g.temp_id++
	return name
}

// callback_signature_key separates callback metadata from emitted C temporary names.
fn (mut g Parser) callback_signature_key() string {
	return g.current_function + ':' + g.temporary_name('callback_signature')
}

fn (g &Parser) temporary_namespace(kind string) string {
	mut index := 0
	for {
		namespace := '__vf_${kind}' + if index == 0 { '' } else { '_${index}' }
		prefix := namespace + '_'
		mut collision := false
		for local_name in g.locals.keys() {
			if fastc_c_value_identifier(local_name).starts_with(prefix) {
				collision = true
				break
			}
		}
		if !collision {
			// Every candidate prefix starts with `__vf_`, so only the
			// program's few `__vf_`-prefixed function and global C names
			// can collide (see fastc_reserved_temporary_c_names); rescanning
			// every function key here made each temporary O(program).
			for c_name in g.fastc_prefixed_c_names {
				if c_name.starts_with(prefix) {
					collision = true
					break
				}
			}
		}
		if !collision {
			return namespace
		}
		index++
	}
	return ''
}

// fastc_reserved_temporary_c_names collects the generated function and global
// C names that begin with the `__vf_` temporary namespace prefix. Only
// these can collide with a temporary_namespace candidate.
fn fastc_reserved_temporary_c_names(functions map[string]FastcFunctionSignature, globals map[string]string) []string {
	mut names := []string{}
	for function_key in functions.keys() {
		// Only an unqualified key can collide with a C keyword or libc name and
		// so be renamed into the `__vf_` namespace: a module-qualified key
		// keeps its `module__name` spelling, and `C.` keys are emitted verbatim.
		if function_key.contains('.') {
			continue
		}
		function_c_name := fastc_c_function_name_for_key(function_key)
		if function_c_name.starts_with('__vf_') {
			names << function_c_name
		}
	}
	for c_name in globals.values() {
		if c_name.starts_with('__vf_') {
			names << c_name
		}
	}
	return names
}

fn (mut g Parser) skip_semicolons() {
	for g.tok == .semicolon {
		g.next()
	}
}

fn (g &Parser) unsupported(feature string) IError {
	offset := fastc_original_source_offset(g.source_origins, g.s.pos + g.source_offset)
	return error('fastc parser does not support ${feature} at byte ${offset} in ${g.path}')
}

fn (mut g Parser) expect(expected token.Token) ! {
	if g.tok != expected {
		return g.unsupported('`${expected.str()}` after `${g.token_source()}`')
	}
	g.next()
}

fn (mut g Parser) parse_module() ! {
	g.next()
	if (g.tok != .name && !g.tok.is_keyword()) || g.lit.starts_with('@') {
		return g.unsupported('module declaration')
	}
	if g.lit != g.module_name.all_after_last('.') {
		return g.unsupported('module `${g.lit}` in `${g.module_name}` source')
	}
	g.next()
	g.skip_semicolons()
}

fn (mut g Parser) skip_import() ! {
	g.next()
	if g.tok == .lpar {
		mut depth := 1
		g.next()
		for depth > 0 {
			if g.tok == .eof {
				return g.unsupported('unfinished import group')
			}
			if g.tok == .lpar {
				depth++
			} else if g.tok == .rpar {
				depth--
			}
			g.next()
		}
		g.skip_semicolons()
		return
	}
	mut selective_depth := 0
	for g.tok != .eof {
		if selective_depth == 0 && g.tok == .semicolon {
			g.next()
			return
		}
		if g.tok == .lcbr {
			selective_depth++
		} else if g.tok == .rcbr {
			if selective_depth == 0 {
				return
			}
			selective_depth--
		}
		previous_end := g.s.offset
		g.next()
		if selective_depth == 0 && g.s.pos > previous_end
			&& g.s.src[previous_end..g.s.pos].contains('\n') {
			return
		}
	}
}

fn (mut g Parser) parse_function(enabled bool) ! {
	g.last_function_c_name = ''
	g.type_memo.clear()
	g.locals = map[string]FastcLocal{}
	if g.option_origins.len > 0 { g.option_origins = map[string]FastcOptionOrigin{} }
	g.temp_id = 0
	g.direct_array_access = g.pending_direct_array_access
	g.pending_direct_array_access = false
	g.next()
	mut receiver_type := u32(0)
	mut receiver_key_id := u32(0)
	mut receiver_key := ''
	mut receiver_name := ''
	mut receiver_is_mut := false
	mut params := []string{}
	mut is_generic := false
	mut type_params := []string{}
	if g.tok == .lpar {
		// Detect a generic method receiver (`(x Foo[T])`): a `[` inside the receiver
		// clause names type parameters. Such a body is generated with `T` as a
		// `voidptr` placeholder, but if that lowering fails it is stubbed (below).
		mut receiver_look := g.s
		mut receiver_depth := 1
		mut in_type_args := false
		for receiver_depth > 0 {
			receiver_tok := receiver_look.scan()
			if receiver_tok == .eof {
				break
			}
			if receiver_tok == .lpar {
				receiver_depth++
			} else if receiver_tok == .rpar {
				receiver_depth--
			} else if receiver_tok == .lsbr && receiver_depth == 1 {
				is_generic = true
				in_type_args = true
			} else if receiver_tok == .rsbr && receiver_depth == 1 {
				in_type_args = false
			} else if receiver_tok == .name && in_type_args {
				type_params << receiver_look.lit
			}
		}
		g.next()
		if g.tok == .key_mut {
			receiver_is_mut = true
			g.next()
		}
		if g.tok != .name {
			return g.unsupported('method receiver')
		}
		receiver_name = g.lit
		receiver_name_end := g.s
		g.next()
		if g.tok == .rpar {
			// a type only receiver like `fn (Padding) marker() {}`: rewind, so that the single
			// name is parsed as the receiver type. The binding stays unnamed (`_`), matching
			// the V parser, but it must still occupy argument 0 for dispatch to line up.
			g.s = receiver_name_end
			g.tok = .name
			g.lit = receiver_name
			receiver_name = '_'
		}
		if g.tok == .name && g.lit != 'C' {
			receiver_key = fastc_type_key(g.module_name, g.lit)
			receiver_key_id = flat.source_type_id(receiver_key)
		} else if g.tok == .key_none {
			receiver_key = 'none'
			receiver_key_id = flat.source_type_none
		}
		receiver_type = g.parse_type()!
		if receiver_key == '' {
			receiver_key_id = g.semantic_type_key(receiver_type)
			receiver_key = flat.source_type_name(receiver_key_id)
		}
		g.expect(.rpar)!
		receiver_is_reference := receiver_is_mut && !flat.source_type_query(receiver_type).has(.c_pointer_suffix)
		receiver_parameter_type := if receiver_is_reference {
			flat.source_type_composition_two(.concat, receiver_type, flat.source_type_id('*'))
		} else {
			receiver_type
		}
		params << '${fastc_output_c_type(flat.source_type_name(receiver_parameter_type))} ${fastc_c_value_identifier(receiver_name)}'
		g.type_memo.clear()
		g.locals[receiver_name] = FastcLocal{
			is_mut:       receiver_is_mut
			is_reference: receiver_is_reference
			typ:          receiver_parameter_type
		}
	}
	if g.tok != .name && !(g.tok.is_overloadable() || g.tok.is_keyword()) {
		return g.unsupported('function declaration')
	}
	mut name := if g.tok == .name || g.tok.is_keyword() { g.lit } else { g.tok.str() }
	g.next()
	mut is_c_function := false
	mut is_static_method := false
	if receiver_type == u32(0) && name == 'C' && g.tok == .dot {
		is_c_function = true
		g.next()
		if g.tok != .name && !g.tok.is_keyword() {
			return g.unsupported('C function declaration')
		}
		name = g.lit
		g.next()
	} else if receiver_type == u32(0) && g.tok == .dot {
		type_key := fastc_type_key(g.module_name, name)
		if !fastc_source_type_key_exists(g.declared_types, type_key) {
			return g.unsupported('static method owner `${name}`')
		}
		receiver_type = flat.source_type_id(fastc_c_declared_type_name(type_key))
		receiver_key = type_key
		receiver_key_id = flat.source_type_id(type_key)
		is_static_method = true
		g.next()
		if g.tok != .name && !g.tok.is_keyword() {
			return g.unsupported('static method declaration')
		}
		name = g.lit
		g.next()
	}
	if g.tok == .lsbr {
		// Type parameters on a free function (`fn f[T](...)`): also generic. Emitted
		// with each `T` as a `voidptr` placeholder; `typeof(T).name`/`$if T is`
		// resolve against that. If the placeholder lowering fails the body is stubbed.
		is_generic = true
		g.next()
		for g.tok != .rsbr && g.tok != .eof {
			if g.tok == .name {
				type_params << g.lit
			}
			g.next()
		}
		g.expect(.rsbr)!
	}
	if is_c_function {
		g.skip_c_function_declaration()!
		return
	}
	function_key := if receiver_type == 0 {
		fastc_function_key(g.module_name, name)
	} else {
		'${receiver_key}.${name}'
	}
	g.expect(.lpar)!
	params << g.parse_parameters(function_key, params.len)!
	if fastc_signature_has_contract(g.s, g.tok) {
		return g.unsupported('function contracts; use the C backend')
	}
	mut return_type := flat.source_type_void
	mut return_types := []u32{}
	mut return_types_are_functions := []bool{}
	mut option_return_type := u32(0)
	if g.tok != .lcbr && g.tok != .semicolon {
		if g.tok in [.not, .question] {
			return_type = flat.source_type_id(if g.tok == .not { '__v_result' } else { 'Option' })
			g.next()
			if fastc_is_explicit_void_payload(g.tok, g.lit) {
				g.next()
			}
			if g.tok in [.lcbr, .semicolon] {
				option_return_type = flat.source_type_void
			} else if g.tok == .lpar {
				return_types, return_types_are_functions = g.parse_multi_return_types()!
				option_return_type = flat.source_type_id('MultiReturn')
			} else {
				option_return_type = g.parse_type()!
			}
		} else if g.tok == .lpar {
			return_types, return_types_are_functions = g.parse_multi_return_types()!
			return_type = flat.source_type_id('MultiReturn')
		} else {
			return_type = g.parse_type()!
		}
	}
	if fastc_signature_has_contract(g.s, g.tok) {
		return g.unsupported('function contracts; use the C backend')
	}
	return_type_is_function := g.pending_fn_pointer
	is_program_main := !is_static_method && receiver_type == 0 && g.module_name in ['', 'main']
		&& name == 'main'
	// A test build runs its tests from a main of its own; the program's is an ordinary function.
	is_main := is_program_main && !g.prefs.is_test
	if is_main {
		if params.len > 0 {
			return g.unsupported('main function with parameters')
		}
	}
	if g.tok == .semicolon {
		g.next()
		return
	}
	is_fastc_source := name.starts_with('fastc_') || g.path.ends_with('/fastc/fastc.v') || g.module_name.ends_with('fastc')
	if g.selfhost && name != 'fastc_collect_referenced_function_names' && name !in [
		'main',
		'init',
		'cleanup',
	] && name !in g.used_function_names && name.len > 0 && (name[0].is_letter() || name[0] == `_`) && !g.in_mono_drain {
		g.skip_balanced(.lcbr, .rcbr)!
		return
	}
	if signature := g.functions[function_key] {
		if signature.path != g.path && name != 'fastc_collect_referenced_function_names' && !is_fastc_source {
			g.skip_balanced(.lcbr, .rcbr)!
			return
		}
	}
	if (g.prefs.selfhost || g.prefs.target_libc_headers || 'nofloat' in g.prefs.user_defines) && !is_fastc_source && receiver_type != u32(0) && g.method_uses_undefined_receiver() {
		// A method reaching an undefined identifier as a method-call receiver is broken
		// dead code, kept only because its name collides with a genuinely-used method on
		// another type (name-grouped reachability). The mainline compiler drops it via
		// `-skip-unused`; do the same. A live reference would fail C validation instead.
		g.skip_balanced(.lcbr, .rcbr)!
		return
	}
	conventional_c_name := if receiver_type == u32(0) {
		fastc_c_function_name(g.module_name, name)
	} else {
		fastc_method_c_name(g.module_name, fastc_c_declared_type_name(receiver_key), name)
	}
	// The entry's target-specific name (`wmain` on Windows) is resolved here too,
	// so its definition and every reference to it share one symbol.
	c_name := g.c_function_name_or(function_key, conventional_c_name)
	g.last_function_c_name = c_name
	c_return_type := if is_main {
		'int'
	} else {
		fastc_output_c_type(flat.source_type_name(return_type))
	}
	c_params := if is_main && g.selfhost {
		fastc_c_main_parameters(g.prefs)
	} else if params.len == 0 {
		'void'
	} else {
		params.join(', ')
	}
	g.protos.writeln('${c_return_type} ${c_name}(${c_params});')

	if !enabled {
		g.write_line('${c_return_type} ${c_name}(${c_params}) {')
		g.indent++
		if return_type != flat.source_type_void {
			g.write_line('return (${fastc_output_c_type(flat.source_type_name(return_type))}){0};')
		}
		g.indent--
		g.write_line('}')
		g.out.writeln('')
		g.skip_balanced(.lcbr, .rcbr)!
		return
	}
	g.expect(.lcbr)!
	if is_main {
		g.has_main = true
	}
	g.write_line('${c_return_type} ${c_name}(${c_params}) {')
	g.indent++
	g.promote_spawn_parameter_storage()
	g.escaping_address_locals = g.scan_escaping_address_locals()
	if is_main && !g.prefs.target_libc_headers {
		for line in fastc_c_main_binary_stdio_lines(g.prefs) {
			g.write_line(line)
		}
		g.write_line('setvbuf(stdout, NULL, _IONBF, 0);')
		if g.selfhost {
			g.write_line('g_main_argc = argc;')
			g.write_line('g_main_argv = argv;')
		}
		if g.has_startup_inits {
			g.write_line('v_fastc_init_globals();')
		}
		if g.has_cleanup_hooks {
			g.write_line('atexit(v_fastc_cleanup_modules);')
		}
	}
	previous_in_main := g.in_main
	previous_return_type_is_function := g.return_type_is_function
	previous_return_type := g.return_type
	previous_return_types := g.return_types.ids.clone()
	previous_option_return_type := g.option_return_type
	previous_return_types_are_functions := g.return_types_are_functions
	previous_function := g.current_function
	previous_receiver := g.current_receiver
	previous_method_is_static := g.current_method_is_static
	previous_deferred_lines := g.deferred_lines.clone()
	previous_deferred_block_starts := g.deferred_block_starts.clone()
	previous_function_defer_blocks := g.function_defer_blocks.clone()
	previous_function_defer_declarations := g.function_defer_declarations.clone()
	previous_loop_defer_block_starts := g.loop_defer_block_starts.clone()
	previous_loop_has_breaks := g.loop_has_breaks.clone()
	previous_loop_labels := g.loop_labels.clone()
	previous_parsing_loop_labels := g.parsing_loop_labels.clone()
	previous_statement_reachable := g.statement_reachable
	previous_unsafe_depth := g.unsafe_depth
	// Defer-capture state must never span function boundaries; a render path that reads a
	// block value speculatively (and swallows an error) can otherwise leave
	// `capturing_defer` set, which would misroute a later function's statements.
	previous_capturing_defer := g.capturing_defer
	previous_captured_defer_lines := g.captured_defer_lines.clone()
	previous_defer_depth := g.defer_depth
	if g.next_declaration_is_unsafe {
		// `@[unsafe]` makes the entire body an unsafe region (`nil`, pointer
		// arithmetic, ...), matching V's semantics for the attribute.
		g.unsafe_depth = 1
	}
	g.in_main = is_main
	g.return_type_is_function = return_type_is_function
	g.return_type = return_type
	g.return_types = flat.TypeTextList{ ids: return_types.clone() }
	g.option_return_type = option_return_type
	g.return_types_are_functions = return_types_are_functions
	g.current_function = name
	g.current_receiver = receiver_key_id
	g.current_method_is_static = is_static_method
	g.deferred_lines.clear()
	g.deferred_block_starts.clear()
	g.function_defer_blocks.clear()
	g.function_defer_declarations.clear()
	g.loop_defer_block_starts.clear()
	g.loop_has_breaks.clear()
	g.loop_labels.clear()
	g.parsing_loop_labels.clear()
	g.capturing_defer = false
	g.captured_defer_lines.clear()
	g.defer_depth = 0
	g.statement_reachable = true
	function_body_start := g.out.len
	mut terminates := false
	if is_generic {
		// Locate the end of the body (the matching `}`) so a failed placeholder
		// lowering can skip past it, then try to generate the body.
		out_checkpoint := g.out.len
		saved_indent := g.indent
		mut body_end := g.s
		mut body_depth := 1
		// A generic instantiation `Name[T]` on an unbound type parameter (as in orm's
		// `new_query[T]` → `struct_meta[T]()`/`QueryBuilder[T]{}`) leaks `T` into the C
		// without raising an error, so detect a type-parameter token right after `[`
		// and force the body to be stubbed.
		mut force_stub := false
		// A parameter typed by a type parameter (`config &T`) is erased to `voidptr`; its
		// members (`config.field`) have no C spelling until the function is specialized.
		mut erased_params := []string{}
		for param in params {
			param_type := param.all_before_last(' ').trim_space()
			if param_type in ['voidptr', 'voidptr*', 'voidptr *'] {
				erased_params << param.all_after_last(' ').trim_left('*')
			}
		}
		mut prev_was_erased_param := false
		mut prev_was_lsbr := false
		mut prev_was_type_param := false
		mut prev_was_sizeof := false
		mut sizeof_depth := 0
		if g.tok == .lcbr {
			body_depth++
		} else if g.tok == .rcbr {
			body_depth--
		}
		for body_depth > 0 {
			body_tok := body_end.scan()
			if body_tok == .eof {
				break
			}
			if body_tok == .lcbr {
				body_depth++
			} else if body_tok == .rcbr {
				body_depth--
			}
			if prev_was_lsbr && body_tok == .name && body_end.lit in type_params {
				force_stub = true
			}
			// A struct literal on an unbound type parameter (`T{...}`, as in orm's
			// `map_row`'s `mut instance := T{}`): the placeholder lowering can miscount
			// the literal's `}` and end the body early, leaking a stray statement to the
			// top level. Type-parameter reflection (`T.name`, `T.fields`, ...) and a cast
			// or construction on the type parameter (`T(x)`, as in sync.pool's
			// `*(&T(items[idx]))`) likewise have no valid C spelling until this function is
			// monomorphized. Force the whole placeholder body to stub in every case.
			if prev_was_type_param && body_tok in [.lcbr, .dot, .lpar] {
				force_stub = true
			}
			// An unbound type inside sizeof has no concrete layout. The real
			// instance substitutes it before this pass; only its erased template
			// must use the existing unsupported-generic diagnostic body.
			if body_tok == .lpar && (prev_was_sizeof || sizeof_depth > 0) {
				sizeof_depth++
			} else if body_tok == .rpar && sizeof_depth > 0 {
				sizeof_depth--
			}
			if sizeof_depth > 0 && body_tok == .name && body_end.lit in type_params {
				force_stub = true
			}
			if prev_was_erased_param && body_tok == .dot {
				force_stub = true
			}
			prev_was_erased_param = body_tok == .name && body_end.lit in erased_params
			prev_was_lsbr = body_tok == .lsbr
			prev_was_type_param = body_tok == .name && body_end.lit in type_params
			prev_was_sizeof = body_tok == .key_sizeof
		}
		previous_placeholder := g.in_generic_placeholder
		g.in_generic_placeholder = true
		terminates = g.parse_generic_body_or_stub(return_type, out_checkpoint, saved_indent, body_end, force_stub)
		g.in_generic_placeholder = previous_placeholder
	} else {
		terminates = g.parse_block_body()!
	}
	if !terminates {
		g.write_function_deferred_blocks()
	}
	if return_type != flat.source_type_void && !terminates {
		if !g.selfhost {
			return g.unsupported('non-void function `${name}` that can fall through')
		}
		// Self-host input was already accepted by the bootstrap compiler. Keep C's
		// control-flow rules satisfied when the streaming parser cannot prove that
		// every nested source branch terminates.
		g.write_line('return (${fastc_output_c_type(flat.source_type_name(return_type))}){0};')
	}
	if is_main {
		g.write_line('return 0;')
	}
	if g.function_defer_declarations.len > 0 {
		function_body := g.out.cut_to(function_body_start)
		for declaration in g.function_defer_declarations {
			g.write_line(declaration)
		}
		g.out.write_string(function_body)
	}
	g.in_main = previous_in_main
	g.return_type_is_function = previous_return_type_is_function
	g.return_type = previous_return_type
	g.return_types = flat.TypeTextList{ ids: previous_return_types.clone() }
	g.option_return_type = previous_option_return_type
	g.return_types_are_functions = previous_return_types_are_functions
	g.current_function = previous_function
	g.current_receiver = previous_receiver
	g.current_method_is_static = previous_method_is_static
	g.deferred_lines = previous_deferred_lines.clone()
	g.deferred_block_starts = previous_deferred_block_starts.clone()
	g.function_defer_blocks = previous_function_defer_blocks.clone()
	g.function_defer_declarations = previous_function_defer_declarations.clone()
	g.loop_defer_block_starts = previous_loop_defer_block_starts.clone()
	g.loop_has_breaks = previous_loop_has_breaks.clone()
	g.loop_labels = previous_loop_labels.clone()
	g.parsing_loop_labels = previous_parsing_loop_labels.clone()
	g.capturing_defer = previous_capturing_defer
	g.captured_defer_lines = previous_captured_defer_lines.clone()
	g.defer_depth = previous_defer_depth
	g.statement_reachable = previous_statement_reachable
	g.unsafe_depth = previous_unsafe_depth
	g.indent--
	g.write_line('}')
	g.out.writeln('')
	g.emit_native_pair_wrapper(function_key, c_name)
	g.emit_export_wrapper(function_key, c_name, params)!
}

fn (mut g Parser) emit_native_pair_wrapper(function_key string, c_name string) {
	signature := g.functions[function_key] or { return }
	if !g.has_native_pair_return(signature) {
		return
	}
	mut params := []string{cap: signature.parameter_types.ids.len}
	mut arguments := []string{cap: signature.parameter_types.ids.len}
	for i, parameter_type in signature.parameter_types.ids {
		name := '__vf_native_arg_${i}'
		params << '${fastc_output_c_type(flat.source_type_name(parameter_type))} ${name}'
		arguments << name
	}
	c_params := if params.len == 0 { 'void' } else { params.join(', ') }
	wrapper_name := fastc_native_pair_wrapper_name(c_name)
	g.protos.writeln('static v_fastc_native_pair_u64 ${wrapper_name}(${c_params});')
	g.write_line('static v_fastc_native_pair_u64 ${wrapper_name}(${c_params}) {')
	g.indent++
	g.write_line('return v_fastc_native_pair_from_multi(${c_name}(${arguments.join(', ')}));')
	g.indent--
	g.write_line('}')
	g.out.writeln('')
}

fn (mut g Parser) emit_export_wrapper(function_key string, c_name string, params []string) ! {
	signature := g.functions[function_key] or { return }
	if signature.export_name == '' || signature.is_disabled {
		return
	}
	export_name := signature.export_name
	if export_name == c_name {
		return g.unsupported('export `${export_name}` has no distinct internal function name')
	}
	if signature.is_variadic {
		return g.unsupported('variadic exported function `${export_name}`')
	}
	abi := g.functions['C.${export_name}'] or { signature }
	parameter_types := abi.parameter_types.ids
	if parameter_types.len != params.len {
		return g.unsupported('export `${export_name}` does not match its C parameter count')
	}
	mut wrapper_params := []string{cap: params.len}
	mut arguments := []string{cap: params.len}
	for i, parameter_type in parameter_types {
		name := '__vf_export_arg_${i}'
		// Target libc headers describe the unqualified V export definition. Hosted
		// exports instead match the declared C prototype, including pointee constness.
		constness := if !g.prefs.target_libc_headers && i < abi.parameter_constness.len
			&& abi.parameter_constness[i] {
			'const '
		} else {
			''
		}
		wrapper_params << '${constness}${g.export_c_abi_type(parameter_type)} ${name}'
		arguments << '(${fastc_output_c_type(flat.source_type_name(signature.parameter_types.ids[i]))})${name}'
	}
	return_type := g.export_c_abi_type(abi.return_type)
	c_params := if wrapper_params.len == 0 { 'void' } else { wrapper_params.join(', ') }
	prototype := '${return_type} ${export_name}(${c_params});'
	g.protos.writeln(prototype)
	g.export_prototypes << prototype
	g.write_line('${return_type} ${export_name}(${c_params}) {')
	g.indent++
	call := '${c_name}(${arguments.join(', ')})'
	g.write_line(if return_type == 'void' { '${call};' } else { 'return ${call};' })
	g.indent--
	g.write_line('}')
	g.out.writeln('')
}

fn (g &Parser) export_c_abi_type(typ u32) string {
	base := g.underlying_alias_type(typ)
	return match base {
		flat.source_type_voidptr { 'void*' }
		fastc_type_byteptr { 'u8*' }
		fastc_type_charptr { 'char*' }
		else { flat.source_type_name(base) }
	}
}

fn fastc_target_startup_definition(prefs &pref.Preferences, has_startup_inits bool) string {
	if !prefs.target_libc_headers {
		return ''
	}
	mut result := strings.new_builder(128)
	result.writeln('void _vinit(int argc, void *argv) {')
	result.writeln('\t(void)argc; (void)argv;')
	if has_startup_inits {
		result.writeln('\tv_fastc_init_globals();')
	}
	result.writeln('}')
	return result.str()
}

// parse_generic_body_or_stub emits a generic (un-monomorphized) function body with
// each `T` treated as a `voidptr` placeholder. Most generic bodies lower fine that
// way (e.g. `typeof(T).name` reflection). When one cannot (e.g. orm's
// `QueryBuilder[T]`, which interpolates a `T`-typed struct), the partial output is
// discarded and a stub is emitted instead, which keeps the surrounding module compiling.
// A call that reaches the stub had no instance made for it; the stub reports the call
// and exits rather than return a zero value as if the body had run.
// `body_end` is a scanner positioned just past the body's closing `}`, used to
// resume after a discarded body. Returns whether the emitted body terminates.
fn (mut g Parser) parse_generic_body_or_stub(return_type_source_id u32, out_checkpoint int, saved_indent int, body_end scanner.Scanner, force_stub bool) bool {
	if force_stub {
		g.emit_generic_body_stub(out_checkpoint, saved_indent, body_end, return_type_source_id)
		return true
	}
	local_scope_start := g.local_scope_changes.len
	local_scope_depth := g.local_scope_depth
	statement_reachable := g.statement_reachable
	terminates := g.parse_block_body() or {
		g.restore_local_scope(local_scope_start)
		g.local_scope_depth = local_scope_depth
		g.statement_reachable = statement_reachable
		g.emit_generic_body_stub(out_checkpoint, saved_indent, body_end, return_type_source_id)
		return true
	}
	return terminates
}

// emit_generic_body_stub discards any partially-generated body, repositions the
// scanner just past the body, and emits a trivial `return (T){0};` stub.
fn (mut g Parser) emit_generic_body_stub(out_checkpoint int, saved_indent int, body_end scanner.Scanner, return_type_source_id u32) {
	discard := g.out.len - out_checkpoint
	if discard > 0 {
		g.out.go_back(discard)
	}
	g.indent = saved_indent
	g.capturing_defer = false
	g.function_defer_blocks.clear()
	g.function_defer_declarations.clear()
	g.s = body_end
	g.next()
	if g.selfhost {
		// A call site no instance was made for reaches this stub; say so rather than
		// return a zero value as if the body had run.
		g.write_line('fprintf(stderr, "fastc: generic function `%s` was called without a concrete instance\\n", "${g.current_function}"); exit(1);')
	}
	if return_type_source_id != flat.source_type_void {
		g.write_line('return (${fastc_output_c_type(flat.source_type_name(return_type_source_id))}){0};')
	}
}

// record_function_span notes the C definition the last parse_function wrote
// to `out` (and its prototype in `protos`) for the reachability prune.
fn (mut g Parser) record_function_span(out_start int, proto_start int) {
	if g.last_function_c_name == '' || g.in_mono_drain || g.function_id_table.len == 0 {
		return
	}
	g.function_ids << g.function_id_table[g.last_function_c_name] or { -1 }
	g.function_spans << out_start
	g.function_spans << g.out.len
	g.proto_spans << proto_start
	g.proto_spans << g.protos.len
}

fn fastc_method_c_name(module_name string, receiver_type string, name string) string {
	module_prefix := if module_name in ['', 'main'] {
		''
	} else {
		module_name.replace('.', '__') + '__'
	}
	// A composite receiver (`[]Any`/`map[string]Any` → `Array_json2__Any`/`Map_..._Any`)
	// must keep its `Array_`/`Map_` prefix, otherwise `all_after_last('__')` collapses it to
	// the element type (`Any`) and its method C name collides with the element type's own
	// method (`json2__Any_str` defined for both `Any` and `[]Any` → C redefinition).
	mut receiver_base := receiver_type.trim_right('*')
	if receiver_base == 'usize' {
		receiver_base = 'uint'
	}
	mut composite_prefix := ''
	for {
		if receiver_base.starts_with('Array_') {
			composite_prefix += 'Array_'
			receiver_base = receiver_base['Array_'.len..]
		} else if receiver_base.starts_with('Map_') {
			composite_prefix += 'Map_'
			receiver_base = receiver_base['Map_'.len..]
		} else {
			break
		}
	}
	receiver := composite_prefix + receiver_base.all_after_last('__')
	method := match name {
		'+' { 'plus' }
		'-' { 'minus' }
		'*' { 'mul' }
		'**' { 'pow' }
		'/' { 'div' }
		'%' { 'mod' }
		'&' { 'and' }
		'|' { 'or' }
		'^' { 'xor' }
		'<<' { 'left_shift' }
		'>>' { 'right_shift' }
		'[]' { 'op_index' }
		'[]=' { 'op_index_set' }
		'==' { 'eq' }
		'!=' { 'ne' }
		'<' { 'lt' }
		'<=' { 'le' }
		'>' { 'gt' }
		'>=' { 'ge' }
		else { naming.sanitize(name) }
	}
	c_name := '${module_prefix}${receiver}_${method}'
	// An operator is spelled as a word that an ordinary method can also be named
	// (`Vec.+` and `Vec.plus`), so operators get their names in the internal C
	// namespace, as cgen names them. The builtin `string` operators keep the names
	// that FastC's runtime helpers call (`builtin__string_eq`).
	if naming.is_operator_method_name('${receiver}.${name}')
		&& !(module_name == 'builtin' && receiver == 'string') {
		return naming.operator_method_c_prefix + c_name
	}
	return c_name
}

fn (mut g Parser) skip_balanced(open token.Token, close token.Token) ! {
	if g.tok != open {
		return g.unsupported('`${open.str()}` group')
	}
	mut depth := 0
	for {
		if g.tok == open {
			depth++
		} else if g.tok == close {
			depth--
			g.next()
			if depth == 0 {
				return
			}
			continue
		} else if g.tok == .eof {
			return g.unsupported('unfinished `${open.str()}` group')
		}
		g.next()
	}
}

fn (mut g Parser) skip_c_function_declaration() ! {
	mut parens := 0
	for g.tok != .eof {
		if g.tok == .lpar {
			parens++
		} else if g.tok == .rpar {
			parens--
		} else if g.tok == .semicolon && parens == 0 {
			g.next()
			return
		} else if g.tok == .lcbr && parens == 0 {
			g.skip_balanced(.lcbr, .rcbr)!
			return
		}
		g.next()
	}
}

fn (mut g Parser) parse_script() ! {
	g.type_memo.clear()
	g.locals = map[string]FastcLocal{}
	if g.option_origins.len > 0 { g.option_origins = map[string]FastcOptionOrigin{} }
	g.has_main = true
	main_name := fastc_c_main_name(g.prefs)
	g.protos.writeln('int ${main_name}(void);')
	g.write_line('int ${main_name}(void) {')
	g.indent++
	if !g.prefs.target_libc_headers {
		for line in fastc_c_main_binary_stdio_lines(g.prefs) {
			g.write_line(line)
		}
		g.write_line('setvbuf(stdout, NULL, _IONBF, 0);')
		if g.has_startup_inits {
			g.write_line('v_fastc_init_globals();')
		}
		if g.has_cleanup_hooks {
			g.write_line('atexit(v_fastc_cleanup_modules);')
		}
	}
	g.in_main = true
	g.skip_semicolons()
	for g.tok != .eof {
		if g.tok in [.key_module, .key_pub, .key_static, .key_fn] {
			return g.unsupported('declaration after top-level statements')
		}
		_ = g.parse_statement()!
		g.skip_semicolons()
	}
	g.write_line('return 0;')
	g.indent--
	g.write_line('}')
	g.out.writeln('')
}

fn (mut g Parser) parse_parameters(function_key string, parameter_offset int) ![]string {
	mono_signature := g.mono_functions[function_key] or { FastcFunctionSignature{} }
	mut params := []string{}
	mut blank_index := 0
	g.skip_semicolons()
	for g.tok != .rpar {
		mut is_mut := false
		if g.tok == .key_mut || (g.tok == .key_shared && !fastc_shared_parameter_is_name(g.s, g.path, g.module_name, g.imports, g.declared_types, g.prefs.building_v)) {
			is_mut = true
			g.next()
		}
		if !fastc_token_can_be_decl_name(g.tok) {
			return g.unsupported('function parameters')
		}
		name := g.lit
		g.next()
		mut names := [name]
		for g.tok == .comma {
			g.next()
			if !fastc_token_can_be_decl_name(g.tok) {
				return g.unsupported('grouped parameter names')
			}
			names << g.lit
			g.next()
		}
		channel_element := if g.tok == .name && g.lit == 'chan' {
			fastc_peek_chan_element(g.s, g.path, g.module_name, g.imports, g.declared_types, g.selfhost)
		} else {
			u32(0)
		}
		mut type_name := g.parse_type()!
		option_value_type := g.pending_option_value_type
		is_fn_pointer := g.pending_fn_pointer
		fn_return_type := g.pending_fn_return_type
		fn_option_value_type := g.pending_fn_option_value_type
		fn_parameters := g.pending_fn_parameters
		fn_type := g.pending_fn_type
		parameter_index := parameter_offset + params.len
		is_generic_value := g.in_mono_drain && parameter_index < mono_signature.parameter_generic_values.len && mono_signature.parameter_generic_values[parameter_index]
		is_reference := is_mut && (!flat.source_type_query(type_name).has(.c_pointer_suffix) || is_generic_value)
		if is_reference {
			type_name = flat.source_type_composition_two(.concat, type_name, flat.source_type_id('*'))
		}
		for parameter_name in names {
			// Two blank `_` parameters (`fn f(_ A, _ B)`) would both render as the C name
			// `_`, which C rejects as a redeclaration. `_` is never referenced in the body,
			// so give each a distinct throwaway name.
			c_name := if parameter_name == '_' {
				blank_index++
				'_fastc_unused_${blank_index}'
			} else {
				fastc_c_value_identifier(parameter_name)
			}
			if is_fn_pointer {
				// Declare a real function pointer with the type's prototype, so `f(x)`
				// converts its arguments and result as a direct call does.
				params << '${fastc_output_c_type(flat.source_type_name(fn_return_type))} (*${c_name})(${fn_parameters})'
				g.type_memo.clear()
				g.locals[parameter_name] = FastcLocal{
					is_mut:               is_mut
					typ:                  if fn_type != 0 { fn_type } else { type_name }
					fn_return_type:       fn_return_type
					fn_option_value_type: fn_option_value_type
				}
			} else {
				params << '${fastc_output_c_type(flat.source_type_name(type_name))} ${c_name}'
				g.type_memo.clear()
				g.locals[parameter_name] = FastcLocal{
					is_mut:            is_mut
					is_reference:      is_reference
					typ:               type_name
					option_value_type: option_value_type
					chan_element_type: channel_element
				}
			}
		}
		g.skip_semicolons()
		if g.tok == .comma {
			g.next()
			g.skip_semicolons()
			continue
		}
		if g.tok != .rpar {
			return g.unsupported('function parameter separator')
		}
	}
	g.next()
	return params
}

fn (mut g Parser) parse_type() !u32 {
	first_lit := g.lit
	g.pending_option_value_type = u32(0)
	g.pending_fn_pointer = false
	g.pending_fn_return_type = u32(0)
	g.pending_fn_option_value_type = u32(0)
	g.pending_fn_parameters = ''
	g.pending_fn_type = 0
	if g.tok == .question {
		// Peek the wrapped value type of an option type `?T` before the main scan
		// erases it to `Option`, so a caller can record it on the declared local.
		mut look := g.s
		value_tok := look.scan()
		if value_tok !in [.lcbr, .eof] {
			g.pending_option_value_type = g.peek_option_value_type(mut look, value_tok)
		}
	}
	if g.tok == .key_fn {
		// Peek a function type's signature (`fn (params) R`) before the main scan erases
		// it to `voidptr`, so a fn-typed parameter can be declared as a real function
		// pointer and its call results inferred.
		g.peek_fn_pointer_signature()
	}
	type_name_source_id, next_token := fastc_scan_type(mut g.s, g.tok, g.path, g.module_name, g.imports, g.declared_types, g.selfhost) or { return g.unsupported(err.msg()) }
	type_name := type_name_source_id

	g.tok = next_token
	g.lit = g.s.lit
	if !g.selfhost && (first_lit in ['charptr', 'rune'] || type_name == fastc_type_char_pointer) {
		return g.unsupported('type `${first_lit}`')
	}
	fastc_register_composite_type(type_name, mut g.composite_types)
	fastc_register_composite_type(g.pending_option_value_type, mut g.composite_types)
	return type_name
}

// peek_option_value_type scans an option type's wrapped value type from a lookahead
// scanner, returning '' if it cannot be determined.
fn (g &Parser) peek_option_value_type(mut look scanner.Scanner, first token.Token) u32 {
	value_type_source_id, _ := fastc_scan_type(mut look, first, g.path, g.module_name, g.imports, g.declared_types, g.selfhost) or { return u32(0) }
	value_type := value_type_source_id

	return value_type
}

// peek_fn_pointer_signature records a function type's C return type (and, for an
// `!`/`?R` return, its wrapped value type) into the `pending_fn_*` fields. Called with
// `g.tok == .key_fn`; it works on a scanner copy and does not consume the real stream.
fn (mut g Parser) peek_fn_pointer_signature() {
	mut look := g.s
	mut tok := look.scan()
	if tok != .lpar {
		return
	}
	mut depth := 1
	for depth > 0 {
		tok = look.scan()
		if tok == .eof {
			return
		} else if tok == .lpar {
			depth++
		} else if tok == .rpar {
			depth--
		}
	}
	tok = look.scan()
	mut return_type := flat.source_type_void
	if tok in [.not, .question] {
		return_type = flat.source_type_id(if tok == .not { '__v_result' } else { 'Option' })
		value_tok := look.scan()
		if fastc_is_void_return_boundary(value_tok) || fastc_is_explicit_void_payload(value_tok, look.lit) {
			g.pending_fn_option_value_type = flat.source_type_void
		} else {
			g.pending_fn_option_value_type = g.peek_option_value_type(mut look, value_tok)
		}
	} else if !fastc_is_void_return_boundary(tok) {
		scanned_source_id, _ := fastc_scan_type(mut look, tok, g.path, g.module_name, g.imports, g.declared_types, g.selfhost) or { return }
		scanned := scanned_source_id

		return_type = scanned
	}
	g.pending_fn_pointer = true
	g.pending_fn_return_type = return_type
	if signature := fastc_peek_function_type(g.s, g.path, g.module_name, g.imports, g.declared_types,
		g.selfhost)
	{
		g.pending_fn_parameters = fastc_c_prototype_parameters(signature.parameter_types.ids.clone())
		g.pending_fn_type = flat.source_type_id(fastc_callable_type_name(signature))
		fastc_register_composite_type(g.pending_fn_type, mut g.composite_types)
	}
}

// fastc_c_prototype_parameters spells a function type's parameter types as a C prototype's
// parameter list: `void` for none, V `int` as its C type.
fn fastc_c_prototype_parameters(parameter_types []u32) string {
	if parameter_types.len == 0 {
		return 'void'
	}
	mut c_types := []string{cap: parameter_types.len}
	for parameter_type in parameter_types {
		c_types << fastc_output_c_type(flat.source_type_name(parameter_type))
	}
	return c_types.join(', ')
}

fn (mut g Parser) parse_multi_return_types() !([]u32, []bool) {
	g.expect(.lpar)!
	mut types := []u32{}
	mut functions := []bool{}
	for g.tok != .rpar {
		g.skip_semicolons()
		if g.tok == .rpar {
			break
		}
		types << g.parse_type()!
		functions << g.pending_fn_pointer
		if g.tok == .comma {
			g.next()
		} else if g.tok != .rpar {
			return g.unsupported('multi-return type separator')
		}
	}
	g.expect(.rpar)!
	return types, functions
}

// Primitive scalar spellings that may appear as sum-type variants and therefore
// need a stable `__v_typeid_<name>`. `string` is intentionally excluded: in the
// self-host runtime it is a declared struct and already gets a type id. The C
// spelling equals the V spelling for each of these, so it doubles as the smart-
// cast type in a `match` branch.
const fastc_boxed_primitive_types = ['int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64',
	'f32', 'f64', 'bool', 'rune', 'isize', 'uint', 'usize', 'char', 'voidptr']

// fastc_output_c_type maps a semantic FastC type string to the C spelling that
// is physically written into a declaration or cast. Only the platform-width
// `int` differs from its semantic key: it is emitted as `i64`/`i32` per the
// target, while staying `int` for method-name mangling and type inference (so
// `int` and `i64` keep distinct methods). Pointer suffixes are preserved.
fn fastc_output_c_type(t string) string {
	base := t.trim_right('*')
	if base == 'uint' {
		return 'usize' + t[base.len..]
	}
	if base == 'int' {
		return fastc_platform_int_c_type + t[base.len..]
	}
	return t
}

// fastc_output_c_type_id maps semantic spellings to their physical C type identities.
fn fastc_output_c_type_id(type_id u32) u32 {
	syntax := flat.source_type_syntax(type_id)
	base := syntax.c_pointer_raw_base()
	if base == flat.source_type_uint {
		return fastc_with_pointer_depth(flat.source_type_usize, syntax.c_pointer_depth())
	}
	if base == flat.source_type_int {
		return fastc_with_pointer_depth(flat.source_type_id(fastc_platform_int_c_type), syntax.c_pointer_depth())
	}
	return type_id
}

const fastc_primitive_float_literal = flat.source_type_id('float_literal')
const fastc_primitive_int_literal = flat.source_type_id('int_literal')
const fastc_primitive_any = flat.source_type_id('any')

// fastc_primitive_c_type_id maps the exact primitive spelling IDs accepted by the scanner.
fn fastc_primitive_c_type_id(raw_type u32) ?u32 {
	if raw_type in [flat.source_type_bool, flat.source_type_char, flat.source_type_f32,
		flat.source_type_f64, flat.source_type_i8, flat.source_type_i16, flat.source_type_i32,
		flat.source_type_i64, flat.source_type_int, flat.source_type_isize, flat.source_type_rune,
		flat.source_type_string, flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
		flat.source_type_u64, flat.source_type_usize, flat.source_type_voidptr,
		flat.source_type_byteptr, flat.source_type_charptr, fastc_type_chan, fastc_type_array,
		fastc_type_map, fastc_type_option, fastc_type_result] {
		return raw_type
	}
	if raw_type == fastc_primitive_float_literal { return flat.source_type_f64 }
	if raw_type == fastc_primitive_int_literal { return flat.source_type_i64 }
	if raw_type == flat.source_type_uint { return flat.source_type_usize }
	if raw_type == fastc_primitive_any { return flat.source_type_voidptr }
	return none
}

// fastc_scalar_zero_literal_type returns the C type of `name{}` for a number, bool,
// rune or pointer type, whose zero value is a plain `0`.
fn fastc_scalar_zero_literal_type(name string) ?string {
	if name in ['string', 'array', 'map', 'chan', 'Option', '__v_result'] {
		return none
	}
	mapped := fastc_primitive_c_type(name) or { return none }
	if mapped in ['string', 'array', 'map', 'chan', 'Option', '__v_result'] {
		return none
	}
	return fastc_output_c_type(mapped)
}

// fastc_primitive_c_type accepts V primitive spellings, excluding removed aliases.
// The emitter still uses its private C storage identities internally.
// It is asked about most identifiers of every expression, so it compares the
// spelling directly: interning each probed name contended on the shared type table.
fn fastc_primitive_c_type(raw_type string) ?string {
	match raw_type.len {
		2 {
			if raw_type == 'i8' { return 'i8' }
			if raw_type == 'u8' { return 'u8' }
		}
		3 {
			match raw_type[0] {
				`f` {
					if raw_type == 'f32' { return 'f32' }
					if raw_type == 'f64' { return 'f64' }
				}
				`i` {
					if raw_type == 'i16' { return 'i16' }
					if raw_type == 'i32' { return 'i32' }
					if raw_type == 'i64' { return 'i64' }
					if raw_type == 'int' { return 'int' }
				}
				`u` {
					if raw_type == 'u16' { return 'u16' }
					if raw_type == 'u32' { return 'u32' }
					if raw_type == 'u64' { return 'u64' }
				}
				`m` {
					if raw_type == 'map' { return 'map' }
				}
				`a` {
					if raw_type == 'any' { return 'voidptr' }
				}
				else {}
			}
		}
		4 {
			if raw_type == 'bool' { return 'bool' }
			if raw_type == 'char' { return 'char' }
			if raw_type == 'rune' { return 'rune' }
			if raw_type == 'chan' { return 'chan' }
			if raw_type == 'uint' { return 'usize' }
		}
		5 {
			if raw_type == 'array' { return 'array' }
		}
		6 {
			if raw_type == 'string' { return 'string' }
			if raw_type == 'Option' { return 'Option' }
		}
		7 {
			if raw_type == 'voidptr' { return 'voidptr' }
			if raw_type == 'byteptr' { return 'byteptr' }
			if raw_type == 'charptr' { return 'charptr' }
		}
		10 {
			if raw_type == '__v_result' { return '__v_result' }
		}
		11 {
			if raw_type == 'int_literal' { return 'i64' }
		}
		13 {
			if raw_type == 'float_literal' { return 'f64' }
		}
		else {}
	}
	return none
}

fn fastc_expression_tokens_contain(tokens []FastcExpressionToken, wanted token.Token) bool {
	for item in tokens {
		if item.tok == wanted {
			return true
		}
	}
	return false
}

fn fastc_expression_tokens_contain_boolean_operator(tokens []FastcExpressionToken) bool {
	for item in tokens {
		if item.tok in [.eq, .ne, .gt, .lt, .ge, .le, .and, .logical_or, .not, .key_in, .not_in] {
			return true
		}
	}
	return false
}

fn fastc_expression_tokens_contain_assignment_or_mutation(tokens []FastcExpressionToken) bool {
	for item in tokens {
		if item.tok.is_assignment() || item.tok in [.inc, .dec] {
			return true
		}
	}
	return false
}

fn fastc_expression_tokens_contain_statement_method(tokens []FastcExpressionToken) bool {
	for item in tokens {
		if item.tok == .name && item.lit in ['set', 'clear'] {
			return true
		}
	}
	return false
}

fn fastc_expression_tokens_debug(tokens []FastcExpressionToken) string {
	mut details := []string{cap: tokens.len}
	for item in tokens {
		details << '${item.tok.str()}:${item.lit}'
	}
	return details.join(',')
}

fn fastc_all_true(values []bool) bool {
	for value in values {
		if !value {
			return false
		}
	}
	return true
}

fn fastc_removed_integer_type(name string) string {
	replacement := if name == 'isize' { 'int' } else { 'uint' }
	return 'type `${name}`; use `${replacement}` instead'
}
