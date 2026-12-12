module c

import os
import v.cmdexec
import v.flat
import v.pref
import v.types

// run_source_directive_probe preserves the flags of the requested target compiler.
fn run_source_directive_probe(args []string) os.Result {
	// Some probes generate Linux C, which MSVC cannot target.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
}

fn test_cached_builtin_request_keeps_its_header_owned_declaration() {
	mut a := flat.FlatAst.new()
	header := '/cache/builtin.vh'
	a.cached_header_sources[header] = os.join_path(@VEXEROOT, 'vlib', 'builtin', 'array.v')
	mut g := FlatGen.new()
	g.a = &a
	g.compiler_vroot = @VEXEROOT
	assert !g.should_emit_c_extern_decl_from_file('request', os.join_path(@VEXEROOT, 'vlib', 'builtin', 'cfns.c.v'), 'builtin')
	assert !g.should_emit_c_extern_decl_from_file('request', header, 'builtin')
	// A project's C.request still needs its normal prototype when no header owns it.
	user := '/project/binding.c.v'
	g.files_linking_c_sources[user] = true
	assert g.should_emit_c_extern_decl_from_file('request', user, 'main')
}

fn test_pipe2_prototype_survives_unrelated_system_headers() {
	mut g := FlatGen.new()
	g.compiler_vroot = @VEXEROOT
	source := os.join_path(@VEXEROOT, 'vlib', 'os', 'process_nix.c.v')
	g.add_c_directive('os', '#include <unistd.h>', false)
	g.note_c_include_directive('os', source)
	assert g.c_directives_use_system_libc()
	assert g.should_emit_c_extern_decl_from_file('pipe2', source, 'os')
	assert g.c_extern_decl_line(flat.Node{}, 'pipe2') == 'i32 pipe2(i32 fds[2], i32 flags);'
	assert !g.should_emit_c_extern_decl_from_file('unrelated_external', source, 'os')
}

fn test_late_source_does_not_reemit_multiline_header_context() {
	header := '#if defined(HEADER_IMPL)\n' + 'typedef struct { int value; } header_value;\n' + '#endif'
	directives := [
		header,
		'#ifdef __APPLE__',
		'#define OBJC_HELPER 1',
		'#include "/tmp/helper.m"',
		'#undef OBJC_HELPER',
		'#endif',
	]
	emission := c_source_directive_emission(directives, map[string]bool{})

	assert 0 !in emission.emit_late
	for i in 1 .. directives.len {
		assert i in emission.emit_late
	}
	assert 3 in emission.skip_early
}

fn test_multiline_inlined_c_function_definition_is_collected() {
	mut g := FlatGen.new()
	g.collect_inlined_c_fns('bool qrcodegen_encodeText(const char *text, uint8_t tempBuffer[],\n' + '\tenum qrcodegen_Ecc ecl, bool boostEcl) {\n' + '\treturn text != 0 && boostEcl;\n' + '}')
	g.collect_inlined_c_fns('void declared_with_anon_param(\n' + '\tstruct { int value; } item);')

	assert 'qrcodegen_encodeText' in g.inlined_c_fns
	assert 'declared_with_anon_param' !in g.inlined_c_fns
}

fn test_header_backed_declarations_do_not_get_a_second_prototype() {
	root := os.join_path(os.vtmp_dir(), 'v3_postinclude_prototype_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	header := os.join_path(root, 'api.h')
	source := os.join_path(root, 'main.v')
	os.write_file(header, 'int postinclude_api(void);\n')!
	os.write_file(source, 'fn main() {}\n')!

	// A postincluded header is emitted after every declaration and call site, so it
	// cannot be the declaration they use and the prototype has to stay.
	mut postinclude_g := FlatGen.new()
	postinclude_g.collect_c_directive('main', flat.Node{
		kind:  .directive
		value: 'postinclude'
		typ:   flat.source_type_id('"${header}"')
	}, source, false)
	assert 'postinclude_api' !in postinclude_g.inlined_c_declared_fns
	assert '#include "${header}"' in postinclude_g.postinclude_directives
	assert postinclude_g.should_emit_c_extern_decl_from_file('postinclude_api', source, 'main')

	// A preincluded header comes first, so it owns what it declares.
	mut preinclude_g := FlatGen.new()
	preinclude_g.collect_c_directive('main', flat.Node{
		kind:  .directive
		value: 'preinclude'
		typ:   flat.source_type_id('"${header}"')
	}, source, false)
	assert 'postinclude_api' !in preinclude_g.inlined_c_declared_fns
	assert !preinclude_g.should_emit_c_extern_decl_from_file('postinclude_api', source, 'main')
	assert '#include "${header}"' in preinclude_g.preinclude_directives
}

fn test_include_preserves_header_without_scanning_declarations() {
	root := os.join_path(os.vtmp_dir(), 'v3_unscanned_header_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	header := os.join_path(root, 'api.h')
	os.write_file(source, 'fn main() {}\n')!
	os.write_file(header, 'typedef struct api_type api_type;\nint header_api(void);\n')!

	mut g := FlatGen.new()
	g.collect_c_directive('main', flat.Node{
		kind:  .directive
		value: 'include'
		typ:   flat.source_type_id('"${header}"')
	}, source, false)

	assert g.c_directives.len == 1
	assert g.c_directives[0].text == '#include "${header}"'
	assert 'api_type' !in g.inlined_c_typedef_names
	assert 'header_api' !in g.inlined_c_declared_fns
	// The header is not scanned, so V3 cannot tell `header_api` from `unrelated_api`.
	// It declares neither: whatever the file includes owns both names.
	assert !g.should_emit_c_extern_decl_from_file('unrelated_api', source, 'main')
	assert !g.should_emit_c_extern_decl_from_file('header_api', source, 'main')

	// The same declaration in a file that links a C object instead keeps its prototype.
	mut linked := FlatGen.new()
	linked.note_c_flag_directive('main', source, '@VMODROOT/api.o')
	assert linked.should_emit_c_extern_decl_from_file('header_api', source, 'main')
}

fn test_include_from_cflag_directory_keeps_portable_spelling() {
	root := os.join_path(os.vtmp_dir(), 'v3_cflag_header_include_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	include_dir := os.join_path(root, 'include')
	os.mkdir_all(include_dir)!
	header := os.join_path(include_dir, 'api.h')
	source := os.join_path(root, 'main.v')
	os.write_file(header, 'int api(void);\n')!
	os.write_file(source, 'fn main() {}\n')!

	mut g := FlatGen.new()
	g.c_flags = ['-I', include_dir]
	assert g.c_include_directive_text(0, '', '"api.h"', source) == '#include "api.h"'

	local_header := os.join_path(root, 'local.h')
	os.write_file(local_header, 'int local(void);\n')!
	assert g.c_include_directive_text(0, '', '"local.h"', source) == c_native_source_context_include(local_header)
}

fn test_preinclude_does_not_scan_macro_state() {
	root := os.join_path(os.vtmp_dir(), 'v3_preinclude_macro_state_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	config_header := os.join_path(root, 'config.h')
	api_header := os.join_path(root, 'api.h')
	source := os.join_path(root, 'main.v')
	os.write_file(config_header, '#define ENABLE_CHAINED_API 1\n')!
	os.write_file(api_header, '#ifdef ENABLE_CHAINED_API\n#define chained_api(x) ((x) + 1)\n#endif\n')!
	os.write_file(source, 'fn main() {}\n')!

	mut g := FlatGen.new()
	g.collect_c_directive('main', flat.Node{
		kind:  .directive
		value: 'preinclude'
		typ:   flat.source_type_id('"${config_header}"')
	}, source, false)
	g.collect_c_directive('main', flat.Node{
		kind:  .directive
		value: 'preinclude'
		typ:   flat.source_type_id('"${api_header}"')
	}, source, false)

	assert 'chained_api' !in g.inlined_c_active_macros
	assert g.preinclude_directives == ['#include "${config_header}"', '#include "${api_header}"']
}

fn test_builtin_abi_helper_matches_only_exact_headers() {
	root := '/root'
	// The genuinely superseded helpers are matched only when they resolve under the
	// active VROOT (`@VEXEROOT/...` in the directive expands to `vroot` + suffix).
	assert c_include_arg_is_builtin_abi_helper('"/root/vlib/builtin/prealloc_atomics.h"', root)
	assert c_include_arg_is_builtin_abi_helper('"/root/vlib/os/filelock/filelock_helpers.h"', root)
	assert c_include_arg_is_builtin_abi_helper('"/root/vlib/sync/stdatomic/tcc_compat_aliases.h"', root)
	assert c_include_arg_is_builtin_abi_helper('"/root/thirdparty/stdatomic/nix/atomic.h"', root)
	assert c_include_arg_is_builtin_abi_helper('"C:\\root\\thirdparty\\stdatomic\\win\\atomic.h"', 'C:\\root')
	// A trailing slash on VROOT resolves to the same anchored path.
	assert c_include_arg_is_builtin_abi_helper('"/root/vlib/builtin/prealloc_atomics.h"', '/root/')
	// When VROOT is unknown the unexpanded pseudo-path still identifies the helper.
	assert c_include_arg_is_builtin_abi_helper('"@VEXEROOT/vlib/builtin/prealloc_atomics.h"', '')

	// An unrelated absolute user header that merely ends in a helper-shaped suffix,
	// but lives outside the active VROOT, keeps its declarations.
	assert !c_include_arg_is_builtin_abi_helper('"/tmp/vlib/os/filelock/filelock_helpers.h"', root)
	// The same header under a different VROOT is likewise not the active helper.
	assert !c_include_arg_is_builtin_abi_helper('"/root/vlib/os/filelock/filelock_helpers.h"', '/other')

	// A user header that merely shares a basename must not be dropped, even when the
	// basename is exactly one of V's helper headers.
	assert !c_include_arg_is_builtin_abi_helper('"src/filelock_helpers.h"', root)
	assert !c_include_arg_is_builtin_abi_helper('"prealloc_atomics.h"', root)
	assert !c_include_arg_is_builtin_abi_helper('"my_stdatomic_wrapper.h"', root)
	assert !c_include_arg_is_builtin_abi_helper('"vendor/atomic.h"', root)
	// This regression-test header declares a callable probe and must remain included.
	assert !c_include_arg_is_builtin_abi_helper('"/root/vlib/sync/stdatomic/stdatomic_include_after_compat.h"',
		root)
	// The `/` boundary keeps a `.../myvlib/...` path from matching `/vlib/...`.
	assert !c_include_arg_is_builtin_abi_helper('"/home/user/myvlib/os/filelock/filelock_helpers.h"', root)
	// The real system header is not one of the superseded inline helpers either.
	assert !c_include_arg_is_builtin_abi_helper('<stdatomic.h>', root)
}

fn test_cache_tracks_omitted_native_function_definitions() {
	assert !c_cache_condition_is_negated_implementation_guard('!defined(FOO_IMPLEMENTATION) && FEATURE')
	assert !c_cache_condition_is_negated_implementation_guard('!!FOO_IMPLEMENTATION')
	mut g := FlatGen.new()
	g.cache_split = true
	g.collect_inlined_c_fns_for_cache('int native_source_fn(void) { return 1; }', true, false)
	g.collect_inlined_c_fns_for_cache('int native_header_fn(void) { return 2; }', false, true)
	g.collect_inlined_c_fns_for_cache('#ifdef FONTSTASH_IMPLEMENTATION\nint omitted_header_fn(void) { return 4; }\n#endif', false, true)
	g.collect_inlined_c_fns_for_cache('#ifndef FOO_IMPLEMENTATION\nint else_implementation_fn(void);\n#else\nint else_implementation_fn(void) { return 5; }\n#endif', false, true)
	g.collect_inlined_c_fns_for_cache('#if !defined(BAR_IMPLEMENTATION)\nint negated_guard_fn(void);\n#else\nint negated_guard_fn(void) { return 6; }\n#endif', false, true)
	g.collect_inlined_c_fns_for_cache('#if ( ! defined ( BAZ_IMPLEMENTATION ) )\nint spaced_negated_guard_fn(void);\n#else\nint spaced_negated_guard_fn(void) { return 7; }\n#endif', false, true)
	g.collect_inlined_c_fns_for_cache('static int native_static_fn(void) { return 3; }', false, true)
	g.collect_inlined_c_fns_for_cache('static int static_source_fn(void) { return 8; }', true, false)

	assert 'native_source_fn' in g.cache_omitted_c_fns
	assert 'native_header_fn' !in g.cache_omitted_c_fns
	assert 'omitted_header_fn' in g.cache_omitted_c_fns
	assert 'else_implementation_fn' in g.cache_omitted_c_fns
	assert g.should_emit_c_extern_decl('else_implementation_fn')
	assert 'negated_guard_fn' in g.cache_omitted_c_fns
	assert g.should_emit_c_extern_decl('negated_guard_fn')
	assert 'spaced_negated_guard_fn' in g.cache_omitted_c_fns
	assert g.should_emit_c_extern_decl('spaced_negated_guard_fn')
	assert 'native_static_fn' in g.inlined_c_static_fns
	assert 'static_source_fn' in g.cache_omitted_c_fns
	assert g.should_emit_c_extern_decl('static_source_fn')
	assert g.c_extern_decl_is_cached_object_fallback('static_source_fn')
}

fn test_cache_extern_declaration_avoids_tgmath_macro_expansion() {
	// A <tgmath.h> function-like macro can be pulled in by any build (e.g. gg's
	// Objective-C `gg_darwin.m`), so the parenthesized form is emitted regardless
	// of cache-split mode; only the listed math externs are affected.
	assert c_macro_safe_extern_decl('exp', 'double exp(double x);') == 'double (exp)(double x);'
	assert c_macro_safe_extern_decl('custom', 'int custom(int x);') == 'int custom(int x);'
}

fn test_cross_bootstrap_pipe_macro_does_not_expand_in_c_prototype() {
	assert c_macro_safe_extern_decl('v_os_process_pipe_cloexec_cross',
		'i32 v_os_process_pipe_cloexec_cross(i32* fds);') == 'i32 (v_os_process_pipe_cloexec_cross)(i32* fds);'
}

fn test_cache_extern_filter_uses_pthread_v_declarations() {
	mut preamble_gen := FlatGen.new()
	preamble_gen.preamble()
	preamble := preamble_gen.sb.str()
	assert !preamble.contains('int pthread_key_create(pthread_key_t* key, void (*dtor)(void*));')
	assert !preamble.contains('void* pthread_getspecific(pthread_key_t key);')
	assert !preamble.contains('int pthread_setspecific(pthread_key_t key, const void* const_ptr);')
	assert !preamble.contains('pthread_key_delete(')

	mut g := FlatGen.new()
	g.set_cache_split(true)

	assert g.should_emit_c_extern_decl('pthread_key_create')
	assert g.should_emit_c_extern_decl('pthread_getspecific')
	assert g.should_emit_c_extern_decl('pthread_setspecific')
	assert g.should_emit_c_extern_decl('pthread_key_delete')
	assert g.should_emit_c_extern_decl('pthread_once')
	assert g.should_emit_c_extern_decl('pthread_attr_setdetachstate')

	g.collect_c_directive('main', flat.Node{
		kind:  .directive
		value: 'include'
		typ:   flat.source_type_id('<pthread.h>')
	}, '/tmp/main.c.v', false)
	assert !g.should_emit_c_extern_decl('pthread_once')
	assert !g.should_emit_c_extern_decl('pthread_attr_setdetachstate')
}

fn posix_declaration_filter_gen(target_os string, system_libc bool) FlatGen {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.set_target(pref.target_from(target_os, 'amd64') or { panic(err) })
	if system_libc {
		g.add_c_directive('main', '#include <semaphore.h>', false)
	}
	return g
}

fn test_linux_family_system_libc_owns_itimerspec_and_semaphore_declarations() {
	for target_os in ['linux', 'android', 'termux'] {
		g := posix_declaration_filter_gen(target_os, true)
		assert g.c_directives_use_system_libc()
		assert g.skip_builtin_struct('C.itimerspec'), target_os
		for name in ['sem_destroy', 'sem_init', 'sem_post', 'sem_timedwait', 'sem_trywait', 'sem_wait'] {
			assert !g.should_emit_c_extern_decl(name), '${target_os}: ${name}'
		}
	}
}

fn test_pollfd_sdk_struct_ownership_keeps_headerless_user_layouts() {
	for target_os in ['linux', 'macos', 'freebsd', 'openbsd'] {
		for system_libc in [false, true] {
			g := posix_declaration_filter_gen(target_os, system_libc)
			assert g.skip_builtin_struct('C.pollfd') == system_libc, '${target_os}: system_libc=${system_libc}'
		}
	}
	// The Windows SDK does not declare the POSIX pollfd tag.
	windows := posix_declaration_filter_gen('windows', true)
	assert !windows.skip_builtin_struct('C.pollfd')
}

fn test_headerless_linux_family_keeps_itimerspec_and_semaphore_declarations() {
	for target_os in ['linux', 'android', 'termux'] {
		headerless := posix_declaration_filter_gen(target_os, false)
		assert !headerless.c_directives_use_system_libc()
		assert !headerless.skip_builtin_struct('C.itimerspec'), target_os
		for name in ['sem_destroy', 'sem_init', 'sem_post', 'sem_timedwait', 'sem_trywait', 'sem_wait'] {
			assert headerless.should_emit_c_extern_decl(name), '${target_os}: ${name}'
		}
	}
}

fn test_linux_family_target_headers_own_itimerspec_in_freestanding_builds() {
	for target_os in ['linux', 'android', 'termux'] {
		mut g := posix_declaration_filter_gen(target_os, false)
		g.set_target_libc_headers(true)
		g.compile_defines = ['freestanding']
		assert !g.c_directives_use_system_libc()
		assert g.skip_builtin_struct('C.itimerspec'), target_os
	}
}

fn test_bsd_semaphore_declarations_follow_system_headers() {
	for target_os in ['freebsd', 'openbsd'] {
		for system_libc in [false, true] {
			for cache_split in [false, true] {
				mut g := posix_declaration_filter_gen(target_os, system_libc)
				g.set_cache_split(cache_split)
				assert g.c_directives_use_system_libc() == system_libc
				assert !g.skip_builtin_struct('C.itimerspec'), target_os
				for name in ['sem_destroy', 'sem_init', 'sem_post', 'sem_timedwait', 'sem_trywait',
					'sem_wait'] {
					assert g.should_emit_c_extern_decl(name) == !system_libc, '${target_os}: ${name}: system_libc=${system_libc}, cache_split=${cache_split}'
				}
				assert g.should_emit_c_extern_decl('user_semaphore_api')
			}
		}
	}
}

fn test_cache_split_uses_system_sigaction_declaration() {
	mut g := posix_declaration_filter_gen('macos', false)
	g.set_cache_split(true)
	assert g.skip_builtin_struct('C.sigaction')
}

fn test_cache_split_omits_only_non_windows_stat64_compatibility_stub() {
	for target_os in ['macos', 'linux'] {
		mut cached := posix_declaration_filter_gen(target_os, false)
		cached.set_cache_split(true)
		assert cached.skip_builtin_struct('C.__stat64'), target_os
		assert !cached.skip_builtin_struct('C.ProjectStat'), target_os

		headerless := posix_declaration_filter_gen(target_os, false)
		assert !headerless.skip_builtin_struct('C.__stat64'), target_os
		mut custom_libc := posix_declaration_filter_gen(target_os, false)
		custom_libc.set_cache_split(true)
		custom_libc.set_target_libc_headers(true)
		assert !custom_libc.skip_builtin_struct('C.__stat64'), target_os
	}
	for cache_split in [false, true] {
		mut windows := posix_declaration_filter_gen('windows', false)
		windows.set_cache_split(cache_split)
		assert !windows.skip_builtin_struct('C.__stat64')
		windows.add_c_directive('main', '#include <sys/stat.h>', false)
		assert windows.skip_builtin_struct('C.__stat64')
	}
}

fn test_cocoa_nsfont_binding_uses_the_framework_class() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.target = pref.target_from('macos', 'arm64') or { panic(err) }
	g.register_struct_decl_info('C.NSFont', 'C.NSFont', 'ui', 'ui_darwin.c.v', flat.Node{})
	// Without an AppKit include, `C.NSFont` is an ordinary header-owned C struct.
	assert g.header_c_struct_needs_compat_typedef('C.NSFont')
	for include in ['#include <Cocoa/Cocoa.h>', '#import <AppKit/AppKit.h>',
		'# include <AppKit/NSFont.h>'] {
		g.c_directives = [CDirective{
			module: 'ui'
			text:   include
		}]
		assert g.skip_builtin_struct('C.NSFont'), include
		assert !g.header_c_struct_needs_compat_typedef('C.NSFont'), include
	}
	g.c_directives = [CDirective{
		module: 'ui'
		text:   '#include <MyCocoa/types.h>'
	}]
	assert g.header_c_struct_needs_compat_typedef('C.NSFont')
	g.c_directives.clear()
	g.preinclude_directives << '#include <Cocoa/Cocoa.h>'
	assert !g.header_c_struct_needs_compat_typedef('C.NSFont')
	g.target = pref.target_from('linux', 'arm64') or { panic(err) }
	assert g.header_c_struct_needs_compat_typedef('C.NSFont')
}

fn test_cocoa_nsfont_binding_accepts_a_target_qualified_cocoa_include() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.set_target(pref.target_from('macos', 'arm64') or { panic(err) })
	// Portable output keeps a target-qualified include under its preprocessor guard,
	// as a build for macOS on another host does.
	g.set_output_cross_c(true)
	g.register_struct_decl_info('C.NSFont', 'C.NSFont', 'ui', 'ui_darwin.c.v', flat.Node{})
	g.collect_c_directive('ui', flat.Node{
		kind:  .directive
		value: 'include'
		typ:   flat.source_type_id('macos <Cocoa/Cocoa.h>')
	}, '', false)
	directives := g.ordered_c_directives(false)
	assert directives.len == 1 && directives[0].starts_with('#if '), directives.str()
	assert !g.header_c_struct_needs_compat_typedef('C.NSFont')
	// The guard of another target does not make NSFont the Cocoa class.
	g.c_directives.clear()
	g.collect_c_directive('ui', flat.Node{
		kind:  .directive
		value: 'include'
		typ:   flat.source_type_id('linux <Cocoa/Cocoa.h>')
	}, '', false)
	assert g.ordered_c_directives(false).len == 1
	assert g.header_c_struct_needs_compat_typedef('C.NSFont')
}

fn test_cocoa_nsfont_binding_respects_ordered_conditional_directives() {
	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.set_target(pref.target_from('macos', 'arm64') or { panic(err) })
	g.register_struct_decl_info('C.NSFont', 'C.NSFont', 'main', 'main.c.v', flat.Node{})
	for source in [
		'#if 0\n#include <Cocoa/Cocoa.h>\n#endif',
		'#if 1\n#else\n#import <AppKit/AppKit.h>\n#endif',
		'#if 0\n#if 1\n#include <AppKit/NSFont.h>\n#endif\n#endif',
		'#if 0\n#elif 0\n#include <Cocoa/Cocoa.h>\n#endif',
		'#define USE_COCOA 0\n#if USE_COCOA\n#include <Cocoa/Cocoa.h>\n#endif',
		'#define USE_COCOA 1\n#undef USE_COCOA\n#ifdef USE_COCOA\n#include <Cocoa/Cocoa.h>\n#endif',
	] {
		g.c_directives.clear()
		for line in source.split_into_lines() {
			g.add_c_directive('main', line, false)
		}
		assert g.header_c_struct_needs_compat_typedef('C.NSFont'), source
	}
	for source in [
		'#if 0\n#else\n#include <Cocoa/Cocoa.h>\n#endif',
		'#if 0\n#elif 1\n#import <AppKit/AppKit.h>\n#endif',
		'#define USE_COCOA 1\n#if USE_COCOA\n#include <AppKit/NSFont.h>\n#endif',
	] {
		g.c_directives.clear()
		for line in source.split_into_lines() {
			g.add_c_directive('main', line, false)
		}
		assert !g.header_c_struct_needs_compat_typedef('C.NSFont'), source
	}
	g.c_directives.clear()
	for line in ['#if USE_COCOA', '#include <Cocoa/Cocoa.h>', '#endif'] {
		g.add_c_directive('main', line, false)
	}
	g.c_flags = ['-DUSE_COCOA=0']
	assert g.header_c_struct_needs_compat_typedef('C.NSFont')
	g.c_flags = ['-D', 'USE_COCOA=1']
	assert !g.header_c_struct_needs_compat_typedef('C.NSFont')
	g.c_flags = ['-DUSE_COCOA=1', '-UUSE_COCOA']
	assert g.header_c_struct_needs_compat_typedef('C.NSFont')
	g.c_flags.clear()
	g.c_directives.clear()
	g.preinclude_directives = ['#if 0\n#include <Cocoa/Cocoa.h>\n#endif']
	assert g.header_c_struct_needs_compat_typedef('C.NSFont')
	g.preinclude_directives.clear()
	// An import is emitted between its importer's before- and after-import directives.
	g.module_imports['main'] = ['child']
	g.add_c_directive('main', '#if 0', true)
	g.add_c_directive('main', '#endif', false)
	g.add_c_directive('child', '#include <Cocoa/Cocoa.h>', false)
	assert g.header_c_struct_needs_compat_typedef('C.NSFont')
}

fn test_c_struct_declared_in_platform_binding_stays_header_owned() {
	dir := os.join_path(os.vtmp_dir(), 'v3_c_struct_source_owner_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	header_backed_file := os.join_path(dir, 'header_backed.v')
	headerless_file := os.join_path(dir, 'headerless.v')
	os.write_file(header_backed_file, 'module main\n#include "types.h"\n')!
	os.write_file(headerless_file, 'module main\n')!

	mut ast := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(ast)
	mut g := FlatGen.new()
	g.a = ast
	g.tc = &tc
	g.register_struct_decl_info('C.NSFont', 'C.NSFont', 'uiold', 'ui_darwin.c.v', flat.Node{})
	assert g.skip_builtin_struct('C.NSFont')

	g.register_struct_decl_info('C.HeaderOwned', 'C.HeaderOwned', 'main', header_backed_file, flat.Node{})
	assert g.skip_builtin_struct('C.HeaderOwned')

	g.register_struct_decl_info('C.Local', 'C.Local', 'main', headerless_file, flat.Node{})
	assert !g.skip_builtin_struct('C.Local')

	g.register_struct_decl_info('C.Alias', 'C.Alias', 'main', headerless_file, flat.Node{})
	tc.c_typedef_structs[flat.source_type_id('C.Alias')] = true
	assert g.skip_builtin_struct('C.Alias')
}

fn test_top_level_include_deduplication_resets_after_preprocessor_state_changes() {
	macro_directives := dedupe_top_level_c_includes(['#include <types.h>', '#include <types.h>',
		'#define FEATURE 1', '#include <types.h>'])
	assert macro_directives == ['#include <types.h>', '#define FEATURE 1', '#include <types.h>']

	conditional_directives := dedupe_top_level_c_includes(['#include <types.h>', '#if FEATURE',
		'#include <types.h>', '#endif', '#include <types.h>'])
	assert conditional_directives == ['#include <types.h>', '#if FEATURE', '#include <types.h>',
		'#endif', '#include <types.h>']
}

fn test_multiline_guard_does_not_make_following_includes_conditional() {
	guard := '#ifndef INSERTED_GUARD\n#define INSERTED_GUARD\n#endif'
	header := '#include "unguarded.h"'
	assert dedupe_top_level_c_includes([guard, header, header]) == [guard, header]
	// An inline block can change the macro state observed by an earlier header.
	assert dedupe_top_level_c_includes([header, guard, header]) == [header, guard, header]
	// The containing guard remains active while an inline block is emitted.
	conditional := ['#ifdef FIRST', guard, header, '#endif', '#ifdef SECOND', header, '#endif',
		header, header]
	assert dedupe_top_level_c_includes(conditional) == conditional[..conditional.len - 1]
}

fn test_multiline_directives_preserve_open_conditionals_and_ignore_comments() {
	header := '#include "unguarded.h"'
	for separator in [' ', '\t'] {
		opener := '#if${separator}defined(FIRST) \\\n|| defined(SECOND)'
		conditional := [opener, header, header, '#else', header, header, '#endif', header, header]
		assert dedupe_top_level_c_includes(conditional) == conditional[..conditional.len - 1]
	}
	guard := '/*\n#if COMMENTED_OUT\n*/\n#ifndef INLINE_GUARD\n#define INLINE_GUARD\n#endif'
	assert dedupe_top_level_c_includes([guard, header, header]) == [guard, header]
	// Comments may span directive entries as well as lines in an inline header.
	commented := ['/*', '#if COMMENTED_OUT\n#endif', '*/', header, header]
	assert dedupe_top_level_c_includes(commented) == commented[..commented.len - 1]
}

fn test_headerless_preamble_keeps_explicit_puts_declaration() {
	mut headerless := FlatGen.new()
	assert !headerless.c_directives_use_system_libc()
	assert headerless.should_emit_c_extern_decl('puts')
	assert headerless.should_emit_c_extern_decl('sendfile')

	mut system_libc := FlatGen.new()
	system_libc.add_c_directive('main', '#include <stdio.h>', false)
	assert system_libc.c_directives_use_system_libc()
	assert !system_libc.should_emit_c_extern_decl('puts')
	assert !system_libc.should_emit_c_extern_decl('sendfile')
}

fn test_headerless_application_platform_bindings_keep_their_declarations() {
	mut g := FlatGen.new()
	source := '/project/main.c.v'
	for name in ['task_info', 'mach_task_self', 'getppid'] {
		assert g.should_emit_c_extern_decl_from_file(name, source, 'main'), name
	}
	// An explicit SDK header remains authoritative for the application bindings.
	g.add_c_directive('main', '#include <mach/mach.h>', false)
	g.note_c_include_directive('main', source)
	for name in ['task_info', 'mach_task_self', 'getppid'] {
		assert !g.should_emit_c_extern_decl_from_file(name, source, 'main'), name
	}
}

fn test_darwin_task_api_runs_with_headerless_and_explicit_sdk_bindings() ! {
	$if !macos {
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'v3_mach_task_api_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	program := '@[typedef]\nstruct C.task_t {}\nstruct C.task_basic_info { resident_size u64 }\nfn C.mach_task_self() C.task_t\nfn C.task_info(C.task_t, i32, &int, &u32) i32\nfn main() {\n mut info := C.task_basic_info{}\n mut count := u32(C.MACH_TASK_BASIC_INFO_COUNT)\n status := C.task_info(C.mach_task_self(), C.TASK_BASIC_INFO, unsafe { &int(&info) }, &count)\n assert status == C.KERN_SUCCESS\n assert info.resident_size > 0\n println("\${sizeof(C.task_basic_info)}:\${__offsetof(C.task_basic_info, resident_size)}:\${u32(C.MACH_TASK_BASIC_INFO_COUNT)}:\${i32(C.TASK_BASIC_INFO)}")\n}\n'
	mut layouts := []string{}
	for explicit_header in [false, true] {
		prefix := if explicit_header { '#include <mach/mach.h>\n' } else { '' }
		os.write_file(source, prefix + program)!
		ran := run_source_directive_probe(['-cc', cc, '-cstrict', '-gc', 'none', '-nocache',
			'-no-retry-compilation', 'run', source])
		assert ran.exit_code == 0, ran.output
		layouts << ran.output.trim_space()
	}
	assert layouts[0] == layouts[1], 'headerless layout ${layouts[0]} differs from SDK ${layouts[1]}'
}

fn test_target_libc_headers_own_their_c_extern_declarations() {
	mut g := FlatGen.new()
	g.set_target_libc_headers(true)
	source := '/project/include_less.v'
	for name in ['strlen', 'puts', 'fseeko', 'pthread_sigmask', 'clock_gettime', 'nanosleep', 'sqrtf',
		'readdir', 'syscall'] {
		assert !g.should_emit_c_extern_decl_from_file(name, source, 'main'), name
	}
	assert g.should_emit_c_extern_decl_from_file('target_specific_api', source, 'main')
}

fn test_target_libc_headers_own_errno_accessor_declarations() {
	mut g := FlatGen.new()
	source := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'cfns.c.v')
	g.compiler_vroot = @VEXEROOT
	for name in ['__error', '__errno', '__errno_location', '___errno', '_errno', '_errnop',
		'__get_errno_ptr'] {
		g.set_target_libc_headers(false)
		assert g.should_emit_c_extern_decl_from_file(name, source, 'builtin'), name
		g.set_target_libc_headers(true)
		assert !g.should_emit_c_extern_decl_from_file(name, source, 'builtin'), name
	}
}

fn test_target_libc_headers_own_generated_errno_declarations() ! {
	dir := os.join_path(os.vtmp_dir(), 'target_errno_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	output := os.join_path(dir, 'main.c')
	os.write_file(source, 'fn main() { println(1) }\n')!
	// Pin a supported Linux bare runtime. Writing `.c` output only generates C;
	// no Linux toolchain is needed, even when the host is Windows or macOS.
	for freestanding in [false, true] {
		for target_headers in [false, true] {
			mut args := ['-no-retry-compilation', '-gc', 'none', '-nocache', '-os', 'linux', '-arch',
				'amd64']
			if freestanding {
				args << '-freestanding'
			}
			if target_headers {
				args << '-target-libc-headers'
			}
			args << ['-o', output, source]
			result := run_source_directive_probe(args)
			assert result.exit_code == 0, result.output
			generated := os.read_file(output)!
			// Bare native facade headers also select SDK declaration ownership.
			headers_own_libc := target_headers || freestanding
			assert generated.contains('#include <errno.h>') == headers_own_libc
			assert generated.contains('libc_posix.h') == freestanding
			// The local V export remains defined with a macro-safe declarator.
			expected_bodies := if freestanding { 1 } else { 0 }
			assert generated.count('i32* (__errno_location)(void) {') == expected_bodies
			assert !generated.contains('i32* __errno_location(void) {')
			for name in ['__error', '__errno', '__errno_location', '___errno', '_errno', '_errnop',
				'__get_errno_ptr'] {
				local_export := freestanding && name == '__errno_location'
				declaration := if local_export {
					'i32* (${name})(void);'
				} else {
					'i32* ${name}(void);'
				}
				expected_count := if !headers_own_libc || local_export { 1 } else { 0 }
				assert generated.count(declaration) == expected_count, '${freestanding}/${target_headers}: ${name}'
				other_declaration := if local_export {
					'i32* ${name}(void);'
				} else {
					'i32* (${name})(void);'
				}
				assert !generated.contains(other_declaration), '${freestanding}/${target_headers}: ${name}'
			}
		}
	}
}

fn test_freestanding_errno_export_matches_linux_header() ! {
	$if !linux || (!amd64 && !arm64) {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	dir := os.join_path(os.vtmp_dir(), 'freestanding_errno_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.c.v')
	executable := os.join_path(dir, 'main')
	// Let the C compiler check the runtime's exported accessor against the real
	// Linux header. Both the macro and the function must address the same cell.
	os.write_file(source, '#include <errno.h>
fn main() {
	p := C.__errno_location()
	unsafe { *p = 22 }
	assert C.errno == 22
	C.errno = 2
	assert unsafe { *p } == 2
	println("errno ok")
}
')!
	built := run_source_directive_probe(['-no-retry-compilation', '-nocache', '-freestanding',
		'-gc', 'none', '-cstrict', '-cc', cc, '-o', executable, source])
	assert built.exit_code == 0, built.output
	ran := os.exec([executable])
	assert ran.exit_code == 0, ran.output
	assert ran.output == 'errno ok\n', ran.output
}

fn test_builtin_boehm_directives_use_system_libc() {
	mut boehm := FlatGen.new()
	boehm.add_c_directive('builtin', '#include <gc.h>', false)
	assert boehm.c_directives_use_system_libc()

	mut closure := FlatGen.new()
	closure.add_c_directive('closure', '#include <sys/mman.h>\n#include <pthread.h>', false)
	assert !closure.c_directives_use_system_libc()
}

fn test_target_libc_headers_preserve_explicit_pthread_include() {
	mut target := FlatGen.new()
	target.set_target_libc_headers(true)
	target.add_c_directive('binding', '#include <pthread.h>', false)
	assert target.ordered_c_directives(false) == ['#include <pthread.h>']

	mut headerless := FlatGen.new()
	headerless.add_c_directive('closure', '#include <sys/mman.h>\n#include <pthread.h>', false)
	assert headerless.ordered_c_directives(false) == ['#include <sys/mman.h>']
}

fn test_target_libc_headers_preserve_explicit_ptrace_include() {
	mut target := FlatGen.new()
	target.set_target_libc_headers(true)
	target.c_extern_refs_ready = true
	target.add_c_directive('os', '#include <sys/ptrace.h>', false)
	target.emit_preserved_c_directives(false)
	assert target.sb.str().contains('#include <sys/ptrace.h>')

	mut headerless := FlatGen.new()
	headerless.c_extern_refs_ready = true
	headerless.add_c_directive('os', '#include <sys/ptrace.h>', false)
	headerless.emit_preserved_c_directives(false)
	assert !headerless.sb.str().contains('#include <sys/ptrace.h>')
}

fn test_builtin_abi_compat_macros_precede_late_c_source() {
	mut g := FlatGen.new()
	g.has_builtins = true
	g.add_c_directive('main', '#include "/tmp/helper.m"', false)
	g.preamble()
	g.emit_c_source_directives()
	code := g.sb.str()
	alias_pos := code.index('#define builtin__string_clone string__clone') or { -1 }
	source_pos := code.index('#include "/tmp/helper.m"') or { -1 }

	assert alias_pos >= 0
	assert source_pos > alias_pos
}

fn test_preprocessor_scan_tracks_comments_after_source_code() {
	first, in_comment := c_preprocessor_directive_scan_line('int value; /* comment starts', false)
	assert first == ''
	assert in_comment
	commented, still_in_comment := c_preprocessor_directive_scan_line('  #define HIDDEN 1', in_comment)
	assert commented == ''
	assert still_in_comment
	visible, comment_ended := c_preprocessor_directive_scan_line('*/ #define VISIBLE "//" // tail', still_in_comment)
	assert visible == '#define VISIBLE "//"'
	assert !comment_ended
	trailing, _ := c_preprocessor_directive_scan_line('#if defined(ENABLED) // explanation', false)
	assert trailing == '#if defined(ENABLED)'
	not_a_directive, _ := c_preprocessor_directive_scan_line('int other; #define LATE 1', false)
	assert not_a_directive == ''
}

// A `#include linux <x.h>` is dropped when building for another target, so it must
// not make the file look header backed there and swallow the prototype of a
// declaration that only a linked C source can supply.
fn test_target_inactive_include_does_not_claim_header_ownership() {
	root := os.join_path(os.vtmp_dir(), 'v3_inactive_include_ownership_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	inactive_target := if os.user_os() == 'windows' { 'linux' } else { 'windows' }

	mut g := FlatGen.new()
	g.set_target(pref.target_from(os.user_os(), 'amd64') or { panic(err) })
	g.note_c_flag_directive('main', source, '@VMODROOT/helper.o')
	for kind in ['include', 'preinclude'] {
		g.collect_c_directive('main', flat.Node{
			kind:  .directive
			value: kind
			typ:   flat.source_type_id('${inactive_target} <ownership_probe.h>')
		}, source, false)
	}
	assert source !in g.files_with_c_includes
	assert 'main' !in g.mods_with_c_includes
	assert g.should_emit_c_extern_decl_from_file('helper_fn', source, 'main')

	// The same include for the target being built does claim ownership.
	mut active_g := FlatGen.new()
	active_g.set_target(pref.target_from(os.user_os(), 'amd64') or { panic(err) })
	active_g.note_c_flag_directive('main', source, '@VMODROOT/helper.o')
	active_g.collect_c_directive('main', flat.Node{
		kind:  .directive
		value: 'include'
		typ:   flat.source_type_id('${os.user_os()} <ownership_probe.h>')
	}, source, false)
	assert source in active_g.files_with_c_includes
	assert !active_g.should_emit_c_extern_decl_from_file('helper_fn', source, 'main')
}

fn test_cross_os_target_include_is_guarded_for_the_c_compiler() {
	host := pref.host_target()
	target_os := if host.os == 'linux' { 'macos' } else { 'linux' }
	target := pref.target_from(target_os, host.arch) or { panic(err) }
	mut g := FlatGen.new()
	g.set_target(target)
	g.collect_c_directive('main', flat.Node{
		kind:  .directive
		value: 'include'
		typ:   flat.source_type_id('${target_os} <target_only.h>')
	}, '', false)
	condition := pref.cross_target_c_condition(target_os) or { panic('missing target condition') }
	directives := g.ordered_c_directives(false)
	assert directives == [
		'#if ${condition}\n#include <target_only.h>\n#endif',
	], 'unexpected directives: ${directives}'
}

fn test_portable_output_keeps_other_target_linkage_metadata() {
	source := '/project/bindings.c.v'
	for flag in ['windows @DIR/helper.o', 'windows -lhelper', 'amd64 @DIR/libhelper.a'] {
		mut ast := &flat.FlatAst{}
		ast.add_val(.file, source)
		ast.add_val(.module_decl, 'bindings')
		ast.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id(flag) })
		mut g := FlatGen.new()
		g.a = ast
		g.set_target(pref.target_from('linux', 'arm64') or { panic(err) })
		g.set_output_cross_c(true)
		g.collect_c_flags_from_directives()
		assert g.c_flags.len == 0, flag
		assert g.should_emit_c_extern_decl_from_file('native_api', source, 'bindings'), flag
		g.note_c_include_directive('bindings', source)
		assert !g.should_emit_c_extern_decl_from_file('native_api', source, 'bindings'), flag
		mut selected := FlatGen.new()
		selected.a = ast
		selected.set_target(pref.target_from('linux', 'arm64') or { panic(err) })
		selected.collect_c_flags_from_directives()
		// A selected target drops the other target's link inputs, so they do not make the
		// file need a prototype beside its headers. (A unit without any headers declares
		// every binding it calls, whatever its link inputs.)
		assert !selected.c_extern_decl_has_no_header(source, 'bindings'), flag
	}
}

fn test_heap_guard_does_not_select_system_headers_or_own_builtin_declarations() {
	mut g := FlatGen.new()
	g.compiler_vroot = @VEXEROOT
	g.set_target(pref.host_target())
	helper := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h')
	assert c_include_arg_is_heap_guard('"${helper}"', @VEXEROOT)
	g.c_directives << CDirective{ module: 'builtin', text: '#include "${helper}"' }
	assert !g.c_directives_use_system_libc()
}

fn test_objective_cpp_prototypes_ignore_headers_from_other_modules() {
	mut g := FlatGen.new()
	g.c_directives << CDirective{ module: 'other', text: '#include "missing.h"' }
	g.objective_cpp_source_requests << ObjectiveCppSourceRequest{
		module:      'sample'
		source_path: '/project/impl.mm'
		defined_fns: ['sample_answer']
	}
	g.materialize_objective_cpp_sources()
	assert g.c_extern_forced_decls['sample_answer']
}
