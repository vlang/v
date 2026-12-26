module c

import os
import v.cmdexec
import v.flat
import v.pref
import v.types

fn windows_preamble_test_gen() FlatGen {
	mut g := FlatGen.new()
	g.a = &flat.FlatAst{}
	g.target = pref.target_from('windows', 'amd64') or { panic(err) }
	return g
}

fn test_windows_translation_unit_preserves_configuration_preincludes() {
	mut g := windows_preamble_test_gen()
	g.preinclude_directives = ['#include "winapi_config.h"', '#include <shellapi.h>',
		'#include <bcrypt.h>', '#include <synchapi.h>', '#include <windows.h>']
	g.emit_translation_unit_include_directives()
	c_code := g.sb.str()
	config_index := c_code.index('#include "winapi_config.h"')?
	assert c_code.index('#ifndef UNICODE\n#define UNICODE\n#endif')? < config_index
	assert c_code.index('#ifndef _UNICODE\n#define _UNICODE\n#endif')? < config_index
	assert config_index < c_code.index('#include <windows.h>')?
	assert c_code.index('#include <windows.h>')? < c_code.index('#include <shellapi.h>')?
	assert c_code.index('#include <windows.h>')? < c_code.index('#include <bcrypt.h>')?
	assert c_code.index('#include <windows.h>')? < c_code.index('#include <synchapi.h>')?
	assert c_code.count('#include <windows.h>') == 1
}

fn test_cross_c_translation_unit_guards_windows_unicode_apis() {
	for target_os in ['linux', 'windows'] {
		mut g := FlatGen.new()
		g.a = &flat.FlatAst{}
		g.set_target(pref.target_from(target_os, 'amd64') or { panic(err) })
		g.set_output_cross_c(true)
		g.preinclude_directives = ['#include "winapi_config.h"']
		g.emit_translation_unit_include_directives()
		c_code := g.sb.str()
		unicode_guard := '#if defined(_WIN32)\n#ifndef UNICODE\n#define UNICODE\n#endif\n#ifndef _UNICODE\n#define _UNICODE\n#endif\n#endif\n'
		assert c_code.starts_with(unicode_guard), target_os
		assert c_code.index('#include "winapi_config.h"')? >= unicode_guard.len
	}
}

fn test_windows_translation_unit_adds_windows_header_after_configuration_preincludes() {
	mut g := windows_preamble_test_gen()
	g.preinclude_directives = ['#include "winapi_config.h"']
	g.emit_translation_unit_include_directives()
	c_code := g.sb.str()
	assert c_code.index('#include "winapi_config.h"')? < c_code.index('#include <windows.h>')?
}

fn test_windows_translation_unit_keeps_preserved_winsock_headers_before_windows_header() {
	mut g := windows_preamble_test_gen()
	g.preinclude_directives = ['#include "winapi_config.h"']
	g.add_c_directive('net', '#include <winsock2.h>', false)
	g.add_c_directive('net', '#include <ws2tcpip.h>', false)
	g.emit_translation_unit_include_directives()
	c_code := g.sb.str()
	config_index := c_code.index('#include "winapi_config.h"')?
	winsock_index := c_code.index('#include <winsock2.h>')?
	ws2tcpip_index := c_code.index('#include <ws2tcpip.h>')?
	windows_index := c_code.index('#include <windows.h>')?
	assert config_index < winsock_index
	assert winsock_index < ws2tcpip_index
	assert ws2tcpip_index < windows_index
	assert c_code.count('#include <windows.h>') == 1
}

fn test_windows_translation_unit_interposes_windows_header_before_dependent_headers() {
	mut g := windows_preamble_test_gen()
	g.preinclude_directives = ['#include "winapi_config.h"']
	g.add_c_directive('crypto.rand.internal', '#include <bcrypt.h>', false)
	g.add_c_directive('sync', '#include <synchapi.h>', false)
	g.add_c_directive('os', '#include <shellapi.h>', false)
	g.add_c_directive('net', '#include <winsock2.h>', false)
	g.add_c_directive('net', '#include <ws2tcpip.h>', false)
	g.emit_translation_unit_include_directives()
	c_code := g.sb.str()
	config_index := c_code.index('#include "winapi_config.h"')?
	winsock_index := c_code.index('#include <winsock2.h>')?
	ws2tcpip_index := c_code.index('#include <ws2tcpip.h>')?
	windows_index := c_code.index('#include <windows.h>')?
	bcrypt_index := c_code.index('#include <bcrypt.h>')?
	synchapi_index := c_code.index('#include <synchapi.h>')?
	shellapi_index := c_code.index('#include <shellapi.h>')?
	assert config_index < winsock_index
	assert winsock_index < ws2tcpip_index
	assert ws2tcpip_index < windows_index
	assert windows_index < bcrypt_index
	assert windows_index < synchapi_index
	assert windows_index < shellapi_index
	assert c_code.count('#include <windows.h>') == 1
}

// legacy_winsock_guarded is the C that keeps the windows.h of the Windows SDK from
// loading the legacy winsock.h while `directive` is included, and releases the macro
// again afterwards.
fn legacy_winsock_guarded(directive string) string {
	return '#if defined(_MSC_VER) && !defined(_WINSOCKAPI_)\n#define _WINSOCKAPI_\n#define V_LEGACY_WINSOCK_GUARD\n#endif\n${directive}\n#ifdef V_LEGACY_WINSOCK_GUARD\n#undef V_LEGACY_WINSOCK_GUARD\n#ifndef _WINSOCK2API_\n#undef _WINSOCKAPI_\n#endif\n#endif\n'
}

fn test_windows_translation_unit_keeps_legacy_winsock_out_of_headers_that_include_windows_header() {
	// builtin is ordered before every module that uses sockets, and with the Boehm GC
	// its <gc.h> includes windows.h itself. That loaded the legacy winsock.h first, and
	// MSVC then rejected `os`'s winsock2.h with `'sockaddr': 'struct' type redefinition`
	// for every program importing `os`.
	mut g := windows_preamble_test_gen()
	g.add_c_directive('builtin', '#include <gc.h>', false)
	g.add_c_directive('os', '#include <io.h>', false)
	g.add_c_directive('os', '#include <winsock2.h>', false)
	g.add_c_directive('net', '#include <ws2tcpip.h>', false)
	g.emit_translation_unit_include_directives()
	c_code := g.sb.str()
	assert c_code.contains(legacy_winsock_guarded('#include <gc.h>') + '#include <io.h>\n'), c_code
	// No header moves: the guard alone keeps winsock.h out of gc.h's windows.h.
	gc_index := c_code.index('#include <gc.h>')?
	io_index := c_code.index('#include <io.h>')?
	winsock_index := c_code.index('#include <winsock2.h>')?
	ws2tcpip_index := c_code.index('#include <ws2tcpip.h>')?
	windows_index := c_code.index('#include <windows.h>')?
	assert gc_index < io_index
	assert io_index < winsock_index
	assert winsock_index < ws2tcpip_index
	assert ws2tcpip_index < windows_index
	assert c_code.count('#define _WINSOCKAPI_') == 1
	assert c_code.count('#include <winsock2.h>') == 1
	assert c_code.count('#include <windows.h>') == 1
}

fn test_windows_translation_unit_leaves_headers_alone_before_conditional_winsock_includes() {
	// Only the C preprocessor knows whether a conditional winsock2.h include is
	// active. When it is not, the headers after windows.h rely on the winsock.h that
	// it loads (`SOCKET`, `sockaddr_in`, ...), so nothing may be suppressed on a guess.
	conditional_includes := [
		['#if 0\n#include <winsock2.h>\n#endif'],
		['#ifdef USE_WINSOCK2', '#include <winsock2.h>', '#endif'],
		['#define FD_SETSIZE 1024', '#ifndef NO_WINSOCK2', '#include <ws2tcpip.h>', '#endif'],
	]
	for includes in conditional_includes {
		mut g := windows_preamble_test_gen()
		g.add_c_directive('builtin', '#include <gc.h>', false)
		g.add_c_directive('main', '#include <windows.h>', false)
		g.add_c_directive('main', '#include <project/uses_socket.h>', false)
		for directive in includes {
			g.add_c_directive('main', directive, false)
		}
		g.emit_translation_unit_include_directives()
		c_code := g.sb.str()
		assert !c_code.contains('WINSOCK_GUARD'), c_code
		assert !c_code.contains('_WINSOCKAPI_'), c_code
		assert c_code.contains('#include <gc.h>\n#include <windows.h>\n#include <project/uses_socket.h>\n'), c_code
	}
}

fn test_windows_translation_unit_guards_before_the_last_unconditional_winsock_include() {
	// A conditional include does not hide an unconditional one: winsock2.h is certain
	// to follow every header up to the latter.
	mut g := windows_preamble_test_gen()
	g.add_c_directive('builtin', '#include <gc.h>', false)
	g.add_c_directive('os', '#include <winsock2.h>', false)
	g.add_c_directive('term', '#include <windows.h>', false)
	g.add_c_directive('net', '#define FD_SETSIZE 1024', false)
	g.add_c_directive('net', '#include <winsock2.h>\n#include <ws2tcpip.h>', false)
	g.add_c_directive('main', '#include <gc/gc.h>', false)
	g.add_c_directive('main', '#if 0\n#include <winsock2.h>\n#endif', false)
	g.emit_translation_unit_include_directives()
	c_code := g.sb.str()
	assert c_code.contains(legacy_winsock_guarded('#include <gc.h>')), c_code
	assert c_code.contains(legacy_winsock_guarded('#include <windows.h>')), c_code
	assert !c_code.contains(legacy_winsock_guarded('#include <gc/gc.h>')), c_code
	assert c_code.count('#define V_LEGACY_WINSOCK_GUARD') == 2
}

fn test_windows_translation_unit_keeps_winsock_prerequisite_headers_in_place() {
	// A header that configures Winsock (FD_SETSIZE, ...) has to stay ahead of the
	// winsock2.h it configures, with or without a windows.h-including header before it.
	for with_gc in [true, false] {
		mut g := windows_preamble_test_gen()
		if with_gc {
			g.add_c_directive('builtin', '#include <gc.h>', false)
		}
		g.add_c_directive('main', '#include <project/socket_config.h>', false)
		g.add_c_directive('main', '#define FD_SETSIZE 1024', false)
		g.add_c_directive('main', '#include <winsock2.h>', false)
		g.emit_translation_unit_include_directives()
		c_code := g.sb.str()
		assert c_code.contains('#include <project/socket_config.h>\n#define FD_SETSIZE 1024\n#include <winsock2.h>\n'), c_code
		assert c_code.contains(legacy_winsock_guarded('#include <gc.h>')) == with_gc, c_code
		assert c_code.contains('_WINSOCKAPI_') == with_gc, c_code
		if with_gc {
			assert c_code.index('#include <gc.h>')? < c_code.index('#include <project/socket_config.h>')?
		}
	}
}

fn test_windows_translation_unit_guards_every_windows_header_including_form() {
	mut g := windows_preamble_test_gen()
	g.add_c_directive('builtin', '#if defined(_WIN32)\n#include <gc/gc.h>\n#endif', false)
	g.add_c_directive('term', '#ifdef USE_CONSOLE', false)
	g.add_c_directive('term', '#include <windows.h>', false)
	g.add_c_directive('term', '#endif', false)
	// ws2tcpip.h includes winsock2.h itself.
	g.add_c_directive('net', '#include <ws2tcpip.h>', false)
	g.emit_translation_unit_include_directives()
	c_code := g.sb.str()
	block := legacy_winsock_guarded('#if defined(_WIN32)\n#include <gc/gc.h>\n#endif')
	// The guard stays inside the lifted context of the include that it protects.
	guarded := '#ifdef USE_CONSOLE\n' + legacy_winsock_guarded('#include <windows.h>') + '#endif\n'
	assert c_code.contains(block), c_code
	assert c_code.contains(guarded), c_code
	assert c_code.index(block)? < c_code.index(guarded)?
	assert c_code.index(guarded)? < c_code.index('#include <ws2tcpip.h>')?
	assert c_code.count('#include <windows.h>') == 1
}

fn test_translation_unit_leaves_headers_alone_without_a_later_winsock_include() {
	// Nothing to protect: no winsock2.h, or winsock2.h already ahead of gc.h.
	mut plain := windows_preamble_test_gen()
	plain.add_c_directive('builtin', '#include <gc.h>', false)
	plain.add_c_directive('os', '#include <io.h>', false)
	plain.emit_translation_unit_include_directives()
	plain_code := plain.sb.str()
	assert !plain_code.contains('WINSOCK'), plain_code
	assert !plain_code.contains('<winsock.h>'), plain_code

	mut ordered := windows_preamble_test_gen()
	ordered.add_c_directive('builtin', '#include <winsock2.h>', false)
	ordered.add_c_directive('builtin', '#include <gc.h>', false)
	ordered.emit_translation_unit_include_directives()
	ordered_code := ordered.sb.str()
	assert !ordered_code.contains('WINSOCK'), ordered_code
	assert !ordered_code.contains('<winsock.h>'), ordered_code

	mut linux := FlatGen.new()
	linux.a = &flat.FlatAst{}
	linux.target = pref.target_from('linux', 'amd64') or { panic(err) }
	linux.add_c_directive('builtin', '#include <gc.h>', false)
	linux.add_c_directive('os', '#include <winsock2.h>', false)
	linux.emit_translation_unit_include_directives()
	linux_code := linux.sb.str()
	assert !linux_code.contains('WINSOCK'), linux_code
	assert linux_code.index('#include <gc.h>')? < linux_code.index('#include <winsock2.h>')?
}

fn test_thread_local_decl_uses_portable_c_dialects() {
	mut g := FlatGen.new()
	g.emit_thread_local_decl_after_tinyc('int state;')
	c_code := g.sb.str()
	assert c_code.contains('#elif defined(_MSC_VER)\n__declspec(thread) int state;')
	assert c_code.contains('#elif defined(__cplusplus)\nthread_local int state;')
	assert c_code.contains('#else\n_Thread_local int state;\n#endif')
}

fn test_tinyc_windows_thread_local_slot_uses_win32_tls() {
	mut g := FlatGen.new()
	g.emit_tinyc_windows_thread_local_slot('state', 'int', '')
	c_code := g.sb.str()
	windows_code := c_code.all_before('#elif defined(__TINYC__)')
	assert windows_code.contains('#if defined(__TINYC__) && defined(_WIN32)')
	assert windows_code.contains('GetProcAddress(kernel32, "FlsAlloc")')
	assert windows_code.contains('GetProcAddress(kernel32, "FlsGetValue")')
	assert windows_code.contains('GetProcAddress(kernel32, "FlsSetValue")')
	assert windows_code.contains('fls_alloc(state_slot_free)')
	assert windows_code.contains('state_fls_get(state_key)')
	assert windows_code.contains('state_fls_set(state_key, p)')
	assert !windows_code.contains('FlsAlloc(state_slot_free)')
	assert !windows_code.contains('FlsGetValue(state_key)')
	assert !windows_code.contains('FlsSetValue(state_key, p)')
	assert windows_code.contains('state_slot_free(void* p) { free(p); }')
	assert !windows_code.contains('pthread_')
	// TinyCC never runs `__attribute__((constructor))`, so the slot has to
	// allocate the TLS index itself on first use - and exactly once, or a
	// second index would strand the storage threads already hold in the first.
	assert !windows_code.contains('__attribute__((constructor))')
	assert windows_code.contains('state_slot(void) { state_key_init();')
	// The ready check runs on every slot access; on x86 it must be a plain
	// load, not a locked read-modify-write shared by every thread.
	assert windows_code.contains('#if defined(__x86_64__) || defined(__i386__)\n#define state_key_is_ready() (*(volatile unsigned int*)&state_key_ready)\n#else\n#define state_key_is_ready() __atomic_add_fetch(&state_key_ready, 0, 5)\n#endif')
	assert windows_code.contains('if (state_key_is_ready()) { return; }')
	assert !windows_code.contains('__atomic_add_fetch(&state_key_ready, 0, 5)) { return; }')
	assert windows_code.contains('if (__atomic_add_fetch(&state_key_claim, 1, 5) == 1) {')
	assert windows_code.contains('__atomic_add_fetch(&state_key_ready, 1, 5);')
	assert windows_code.contains('while (!state_key_is_ready()) { Sleep(0); }')
	assert windows_code.contains('}\n#undef state_key_is_ready\n')
	// The key and the resolved Fls* pointers are only read after the publish.
	claim_index := windows_code.index('__atomic_add_fetch(&state_key_claim, 1, 5)')?
	publish_index := windows_code.index('__atomic_add_fetch(&state_key_ready, 1, 5)')?
	alloc_index := windows_code.index('fls_alloc(state_slot_free)')?
	assert claim_index < alloc_index
	assert alloc_index < publish_index
}

fn test_tinyc_pthread_value_slot_creates_its_own_key_lazily() {
	mut g := FlatGen.new()
	g.emit_tinyc_pthread_value_slot('state', 'State', '')
	c_code := g.sb.str()
	assert c_code.contains('static pthread_key_t state_key;')
	assert c_code.contains('static pthread_once_t state_key_once = PTHREAD_ONCE_INIT;')
	assert c_code.contains('static void state_key_create(void) { pthread_key_create(&state_key, free); }')
	assert c_code.contains('static void state_key_init(void) { pthread_once(&state_key_once, state_key_create); }')
	assert c_code.contains('static State* state_slot(void) { state_key_init(); void* p = pthread_getspecific(state_key);')
	assert c_code.contains('#define state (*state_slot())')
	// A constructor-initialized key stays 0 under TinyCC and aliases the first
	// key the process really creates, so one slot writes through another's
	// storage.
	assert !c_code.contains('__attribute__((constructor))')
}

fn test_tinyc_pthread_value_slot_supports_fixed_arrays() {
	mut g := FlatGen.new()
	g.emit_tinyc_pthread_value_slot('stack', 'i64', '[64]')
	c_code := g.sb.str()
	assert c_code.contains('static i64 (*stack_slot(void))[64] { stack_key_init(); void* p = pthread_getspecific(stack_key);')
	assert c_code.contains('calloc(1, sizeof(*stack_slot()))')
	assert !c_code.contains('__attribute__((constructor))')
}

fn test_tinyc_pthread_pointer_slot_does_not_rely_on_constructor() {
	mut g := FlatGen.new()
	g.emit_tinyc_pthread_pointer_slot('state', 'State*')
	c_code := g.sb.str()
	assert c_code.contains('static pthread_once_t state_key_once = PTHREAD_ONCE_INIT;')
	assert c_code.contains('static void state_key_create(void) { pthread_key_create(&state_key, 0); }')
	assert c_code.contains('static void state_key_init(void) { pthread_once(&state_key_once, state_key_create); }')
	assert c_code.contains('state_key_init();')
	assert !c_code.contains('__attribute__((constructor))')
}

fn test_autostr_thread_local_matching_is_restricted_to_builtin_global() {
	mut g := FlatGen.new()
	g.global_modules['g_autostr_addr_state'] = 'builtin'
	g.global_modules['foo.g_autostr_addr_state'] = 'foo'
	assert g.is_builtin_autostr_addr_state('g_autostr_addr_state')
	assert !g.is_builtin_autostr_addr_state('foo.g_autostr_addr_state')
	g.global_modules['g_autostr_addr_state'] = 'main'
	assert !g.is_builtin_autostr_addr_state('g_autostr_addr_state')
}

fn test_vinix_globals_do_not_require_elf_tls() {
	mut g := FlatGen.new()
	g.target = pref.target_from('vinix', 'arm64') or { panic(err) }
	g.global_modules['g_autostr_addr_state'] = 'builtin'
	assert !g.global_is_thread_local('g_autostr_addr_state')
	assert !g.global_is_thread_local('__anon_fn_1_capture')

	g.target = pref.target_from('linux', 'arm64') or { panic(err) }
	assert g.global_is_thread_local('g_autostr_addr_state')
	assert g.global_is_thread_local('__anon_fn_1_capture')
}

fn test_arena_stack_top_is_thread_local_only_in_builtin() {
	mut g := FlatGen.new()
	g.target = pref.target_from('linux', 'arm64') or { panic(err) }
	g.global_modules['g_arena_top'] = 'builtin'
	assert g.global_is_thread_local('g_arena_top')
	g.global_modules['g_arena_top'] = 'main'
	assert !g.global_is_thread_local('g_arena_top')
}

fn test_supported_freestanding_runtimes_keep_thread_local_globals() {
	for target_os in ['linux', 'macos'] {
		for arch in ['amd64', 'arm64'] {
			mut g := FlatGen.new()
			g.target = pref.target_from(target_os, arch) or { panic(err) }
			g.compile_defines = ['freestanding']
			for name in ['g_arena_top', 'g_autostr_addr_state', 'g_panic_state', 'bf_native_errno_cell',
				'bf_last_errno_cell'] {
				g.global_modules[name] = 'builtin'
				assert g.global_is_thread_local(name)
				g.global_modules[name] = 'main'
				assert !g.global_is_thread_local(name)
			}
			assert g.global_is_thread_local('__anon_fn_1_capture')
		}
	}
	mut unsupported := FlatGen.new()
	unsupported.target = pref.target_from('freebsd', 'amd64') or { panic(err) }
	unsupported.compile_defines = ['freestanding']
	unsupported.global_modules['g_arena_top'] = 'builtin'
	assert !unsupported.global_is_thread_local('g_arena_top')
}

fn test_manual_stdlib_headers_clear_fortified_memory_macros() {
	headers := manual_stdlib_c_headers()
	for name in ['memcpy', 'memmove', 'memset'] {
		assert headers.contains('#ifdef ${name}\n#undef ${name}\n#endif'), name
	}
}

fn test_manual_stdlib_header_problem_accepts_the_embedded_header() {
	assert manual_stdlib_header_problem(manual_c_headers_source) == ''
	assert manual_stdlib_c_headers_error() == none
}

fn test_manual_stdlib_header_problem_reports_truncated_headers() {
	cut := manual_c_headers_source.index('};\n#endif') or { panic('no RAND_MAX enum close') }
	assert manual_stdlib_header_problem(manual_c_headers_source[..cut]).contains('unterminated `#ifndef RAND_MAX`')
	assert manual_stdlib_header_problem(manual_c_headers_source[..manual_c_headers_source.len - 1]).contains('newline')
	assert manual_stdlib_header_problem('#endif\n').contains('unmatched `#endif`')
}

fn test_manual_stdlib_header_problem_follows_preprocessor_comments_and_continuations() {
	for text in ['/*\n#if IGNORE\n*/\n', '#if(1)\n#endif/*closed*/\n',
		'# /* comment */ if 1\n# /* comment */ endif\n', '#i\\\nf 1\n#en\\\ndif\n',
		'// ignored \\\n#if ignored\n', 'char* comment = "/*";\n#if 1\n#endif\n',
		'#if 1\n#elif 2\n#else\n#if 3\n#else\n#endif\n#endif\n'] {
		assert manual_stdlib_header_problem(text) == '', text
	}
	assert manual_stdlib_header_problem('#if(1)\n').contains('unterminated')
	assert manual_stdlib_header_problem('/*\n#endif\n').contains('block comment')
	for text in ['#else\n', '#elif 1\n', '#if 1\n#else\n#else\n#endif\n', '#if 1\n#else\n#elif 2\n#endif\n'] {
		assert manual_stdlib_header_problem(text) != '', text
	}
}

fn test_manual_stdlib_header_usage_matches_headerless_and_target_header_modes() {
	mut ast := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&ast)
	mut prefs := pref.new_preferences()
	prefs.target = pref.host_target()
	assert !uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], false)
	ast.add_node(flat.Node{ kind: .module_decl, value: 'builtin' })
	ast.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('<pthread.h>') })
	assert !uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], false)
	ast.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('<stdio.h>') })
	assert uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], false)
	prefs.target_libc_headers = true
	assert !uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], false)
}

fn test_manual_stdlib_header_usage_matches_include_collection() {
	for kind in ['include', 'preinclude', 'insert'] {
		for header in ['<stdio.h>', '"local_header.h"', 'windows <windows.h>'] {
			mut ast := flat.FlatAst.new()
			mut tc := types.TypeChecker.new(&ast)
			mut prefs := pref.new_preferences()
			prefs.target = pref.host_target()
			ast.add_node(flat.Node{ kind: .file, value: '/project/main.v' })
			ast.add_node(flat.Node{ kind: .module_decl, value: 'main' })
			ast.add_node(flat.Node{ kind: .directive, value: kind, typ: flat.source_type_id(header) })
			assert uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], false) == (header != 'windows <windows.h>'
				|| prefs.target.os == 'windows')
			// Portable C includes retain a preprocessor guard for the target C compiler.
			prefs.output_cross_c = true
			assert uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], false)
			prefs.target_libc_headers = true
			assert !uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], false)
		}
	}
}

fn test_manual_stdlib_header_usage_resolves_native_sources_with_cli_include_dirs() {
	root := os.join_path(os.vtmp_dir(), 'manual_header_usage_${os.getpid()}')
	include_dir := os.join_path(root, 'includes')
	os.mkdir_all(include_dir)!
	defer { os.rmdir_all(root) or {} }
	for has_include in [false, true] {
		source := if has_include {
			'#include <stdio.h>\n'
		} else {
			'int helper(void) { return 1; }\n'
		}
		os.write_file(os.join_path(include_dir, 'helper.c'), source)!
		for portable in [false, true] {
			mut ast := flat.FlatAst.new()
			mut tc := types.TypeChecker.new(&ast)
			mut prefs := pref.new_preferences()
			prefs.target = pref.host_target()
			prefs.output_cross_c = portable
			ast.add_node(flat.Node{ kind: .file, value: os.join_path(root, 'main.v') })
			ast.add_node(flat.Node{ kind: .module_decl, value: 'main' })
			ast.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"helper.c"') })
			// Portable runtime helpers require compatibility headers even when the
			// application's native source has no includes of its own.
			assert uses_manual_stdlib_c_headers(&ast, &tc, prefs, ['-I', include_dir], false)
			mut g := FlatGen.new()
			g.a = &ast
			g.tc = &tc
			g.target = prefs.target
			g.output_cross_c = portable
			g.compiler_vroot = prefs.vroot
			g.c_flags = ['-I', include_dir]
			assert g.collect_c_directive_at(ast.nodes.len - 1, 'main', ast.nodes.last(),
				os.join_path(root, 'main.v'), true)
			assert g.c_directives.len == 1
			// Both output modes leave source-local header lookup to the C compiler.
			assert g.c_directives[0].text.contains(os.real_path(os.join_path(include_dir, 'helper.c')).replace('\\', '/'))
			assert g.inlined_c_fns['helper'] == !has_include
		}
	}
}

fn test_manual_stdlib_headers_identify_gcc_without_matching_clang_or_tcc() {
	headers := manual_stdlib_c_headers()
	assert headers.contains('#if defined(__GNUC__) && !defined(__TINYC__) && !defined(__cplusplus) && !defined(__clang__)')
	assert headers.contains('#define __V_GCC__')
	assert headers.index('#define __V_GCC__')? < headers.index('defined(__V_GCC__)')?
}

fn test_system_libc_thread_preamble_uses_native_windows_api() {
	mut g := FlatGen.new()
	g.system_libc_preamble()
	c_code := g.sb.str()
	windows_start := c_code.index('#ifdef _WIN32') or { panic('missing Windows guard') }
	posix_start := c_code.index('#else\ntypedef struct { pthread_t handle; } __v_thread;') or {
		panic('missing POSIX fallback')
	}
	windows_code := c_code[windows_start..posix_start]
	assert windows_code.contains('CreateThread('), windows_code
	assert windows_code.contains('WaitForSingleObject('), windows_code
	assert windows_code.contains('CloseHandle('), windows_code
	assert windows_code.contains('return a.handle == b.handle;'), windows_code
	assert windows_code.contains('static __v_thread __v_thread_spawn_detached(__v_thread_start_fn start, void* arg, void (*cleanup)(void*)) {'), windows_code
	// The detached thread frees its own context and result; its handle is closed at once.
	assert windows_code.contains('__v_thread_free(raw_context); void* result = context.start(context.arg); if (result) __v_thread_free(result); return 0; }'), windows_code
	assert windows_code.contains('HANDLE handle = CreateThread(NULL, __v_thread_stack_size, __v_windows_detached_thread_start, context, 0, NULL);'), windows_code
	assert windows_code.contains('if (!CloseHandle(handle))'), windows_code
	assert !windows_code.contains('pthread_'), windows_code
	posix_code := c_code[posix_start..]
	assert posix_code.contains('pthread_equal(a.handle, b.handle) != 0'), posix_code
	assert posix_code.contains('pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED)'), posix_code
	assert posix_code.contains('__v_thread_free(raw_context); void* result = context.start(context.arg); if (result) __v_thread_free(result); return NULL; }'), posix_code
}

fn test_headerless_thread_runtime_can_spawn_detached_threads() {
	mut g := FlatGen.new()
	g.headerless_libc_preamble()
	c_code := g.sb.str()
	assert !c_code.contains('int pthread_detach(void* thread);'), c_code
	assert c_code.contains('HANDLE handle = CreateThread(NULL, __v_thread_stack_size, __v_windows_detached_thread_start, context, 0, NULL);'), c_code
	assert c_code.contains('pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED)'), c_code
}

fn test_boehm_windows_spawn_threads_are_created_by_gc_create_thread() {
	// Every Windows spawn thread under Boehm goes through GC_CreateThread, which registers
	// it with the collector. Each preamble emits three spawn creates: __v_thread_spawn,
	// __v_thread_spawn_detached and __v_thread_spawn_comparable. A partial change fails the count.
	for preamble in ['system', 'headerless'] {
		mut g := windows_preamble_test_gen()
		g.compile_defines << 'gcboehm'
		if preamble == 'system' {
			g.system_libc_preamble()
		} else {
			g.headerless_libc_preamble()
		}
		c_code := g.sb.str()
		assert !c_code.contains('= CreateThread(NULL'), '${preamble}: raw CreateThread spawn remains'
		assert c_code.count('GC_CreateThread(NULL, __v_thread_stack_size') == 3, '${preamble}: ${c_code.count('GC_CreateThread(NULL, __v_thread_stack_size')} spawn creates through GC_CreateThread'
		assert c_code.contains('HANDLE WINAPI GC_CreateThread('), preamble
		// libgc exports the stdcall name with an underscore when built with GC_UNDERSCORE_STDCALL.
		// Mirror gc.h's rename, so the declaration matches that export.
		assert c_code.contains('#if defined(GC_UNDERSCORE_STDCALL)\n#define GC_CreateThread _GC_CreateThread\n#endif'), preamble
	}
}

fn test_vgc_windows_spawn_threads_are_created_by_vgc() {
	// vgc's function registers the thread before it runs. It is part of builtin: without that,
	// the threads come from CreateThread.
	for preamble in ['system', 'headerless'] {
		for has_builtins in [true, false] {
			mut g := windows_preamble_test_gen()
			g.compile_defines << 'vgc'
			g.has_builtins = has_builtins
			if preamble == 'system' {
				g.system_libc_preamble()
			} else {
				g.headerless_libc_preamble()
			}
			c_code := g.sb.str()
			through_vgc := c_code.count('= __v_vgc_create_thread(NULL, __v_thread_stack_size')
			plain := c_code.count('= CreateThread(NULL, __v_thread_stack_size')
			assert [through_vgc, plain] == if has_builtins { [3, 0] } else { [0, 3] }, '${preamble} ${has_builtins}'
			assert c_code.contains('#define __v_vgc_create_thread(') == has_builtins, '${preamble} ${has_builtins}'
			assert c_code.contains('vgc_root_free(ptr);') == has_builtins, '${preamble} ${has_builtins}'
		}
	}
}

fn test_cross_c_system_libc_preamble_keeps_posix_environ() {
	mut g := windows_preamble_test_gen()
	g.set_output_cross_c(true)
	g.system_libc_preamble()
	c_code := g.sb.str()
	assert c_code.contains('#ifndef _WIN32\nextern char** environ;\n#endif')
}

fn test_strict_iso_c_flags_request_linux_posix_feature_macros() {
	for flags in [['-std=c99'], ['-std=c11'], ['--std=c17'], ['-std', 'c99'], ['-ansi']] {
		mut g := FlatGen.new()
		g.c_flags = flags
		g.c99_feature_test_macros()
		c_code := g.sb.str()
		assert c_code.contains('#if defined(__linux__) && !defined(_GNU_SOURCE)\n#define _GNU_SOURCE\n#endif'), '${flags}: ${c_code}'
		assert c_code.contains('#define _POSIX_C_SOURCE 200809L'), '${flags}: ${c_code}'
	}
}

fn test_gnu_c_flags_keep_default_feature_macros() {
	for flags in [[]string{}, ['-std=gnu11'], ['-std=c99', '-std=gnu99'], ['-O2']] {
		mut g := FlatGen.new()
		g.c_flags = flags
		g.c99_feature_test_macros()
		c_code := g.sb.str()
		assert !c_code.contains('_GNU_SOURCE'), '${flags}: ${c_code}'
		assert !c_code.contains('_POSIX_C_SOURCE'), '${flags}: ${c_code}'
	}
}

fn test_syncfs_binding_requests_linux_gnu_feature_macros() {
	for flags in [[]string{}, ['-std=gnu11'], ['-std=c99', '-std=gnu99']] {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		tc.fn_ret_types['C.syncfs'] = types.Type(types.int_)
		mut g := FlatGen.new()
		g.tc = &tc
		g.c_flags = flags
		g.c99_feature_test_macros()
		c_code := g.sb.str()
		assert c_code.contains('#if defined(__linux__) && !defined(_GNU_SOURCE)\n#define _GNU_SOURCE\n#endif'), '${flags}: ${c_code}'
	}
}

fn test_headerless_pthread_fallback_respects_darwin_type_guards() {
	mut g := FlatGen.new()
	g.headerless_libc_preamble()
	c_code := g.sb.str()
	guard := c_code.all_before('typedef void* pthread_t;')
	assert guard.contains('!defined(_SYS__PTHREAD_TYPES_H_)'), guard
	assert guard.contains('!defined(_PTHREAD_T)'), guard
	assert c_code.contains('#if defined(__APPLE__) && defined(_SYS__PTHREAD_TYPES_H_)'), c_code
	assert c_code.contains('#define V_HEADERLESS_DARWIN_PTHREAD_TYPES 1'), c_code
	assert c_code.contains('typedef __darwin_pthread_t pthread_t;'), c_code
	assert c_code.contains('typedef __darwin_pthread_key_t pthread_key_t;'), c_code
	assert c_code.contains('#define PTHREAD_MUTEX_INITIALIZER { 0x32AAABA7, { 0 } }'), c_code
	assert c_code.contains('#define PTHREAD_ONCE_INIT { 0x30B1BCBA, { 0 } }'), c_code
	assert !c_code.contains('int pthread_once(pthread_once_t* once_control, void (*init_routine)(void));'), c_code
	assert !c_code.contains('int pthread_equal(pthread_t t1, pthread_t t2);'), c_code
	assert c_code.contains('pthread_equal(a.handle, b.handle) != 0'), c_code
}

fn test_headerless_darwin_pthread_storage_matches_the_sdk() ! {
	$if !macos {
		return
	}
	mut g := FlatGen.new()
	g.headerless_darwin_pthread_storage()
	mut source := '#include <pthread.h>\n'
	pthread_types := ['pthread_attr_t', 'pthread_mutex_t', 'pthread_cond_t', 'pthread_rwlock_t',
		'pthread_rwlockattr_t', 'pthread_condattr_t', 'pthread_once_t']
	for typ in pthread_types {
		source += '#define ${typ} v_test_${typ}\n'
	}
	source += g.sb.str()
	for typ in pthread_types {
		source += '#undef ${typ}\n'
		source += '_Static_assert(sizeof(v_test_${typ}) == sizeof(${typ}), "${typ} size");\n'
		source += '_Static_assert(_Alignof(v_test_${typ}) == _Alignof(${typ}), "${typ} alignment");\n'
	}
	root := os.join_path(os.vtmp_dir(), 'darwin_pthread_storage_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'storage.c')
	os.write_file(path, source)!
	for arch in ['arm64', 'x86_64'] {
		result := os.exec(['cc', '-arch', arch, '-std=c11', '-fsyntax-only', path])
		assert result.exit_code == 0, '${arch}: ${result.output}'
	}
}

fn test_headerless_libc_preamble_leaves_library_prototypes_to_v_bindings() {
	mut g := FlatGen.new()
	g.headerless_libc_preamble()
	c_code := g.sb.str()
	assert !c_code.contains('int printf(const char* format, ...);'), c_code
	assert !c_code.contains('void perror(const char* message);'), c_code
	assert !c_code.contains('void* memchr(const void* s, int c, size_t n);'), c_code
	assert !c_code.contains('DWORD WINAPI FlsAlloc('), c_code
	assert !c_code.contains('void* WINAPI FlsGetValue('), c_code
	assert !c_code.contains('BOOL WINAPI FlsSetValue('), c_code
}

fn test_headerless_libc_preamble_keeps_qsort_callback_type() {
	mut g := FlatGen.new()
	g.headerless_libc_preamble()
	c_code := g.sb.str()
	assert c_code.contains('typedef int (*qsort_callback_func)(const void*, const void*);'), c_code
}

fn test_target_libc_preamble_uses_target_header_declarations() {
	mut g := FlatGen.new()
	g.set_target_libc_headers(true)
	g.add_spawn_wrapper_def('static void closure_wrapper(void) {}')
	g.preamble()
	c_code := g.sb.str()
	for header in ['stdint.h', 'stddef.h', 'stdatomic.h', 'errno.h', 'fcntl.h', 'signal.h', 'stdio.h',
		'stdlib.h', 'string.h', 'math.h', 'time.h', 'unistd.h', 'sys/stat.h', 'sys/time.h'] {
		assert c_code.contains('#include <${header}>'), header
	}
	assert c_code.contains('#if __has_include(<stdatomic.h>)')
	assert c_code.contains('#if __has_include(<sys/stat.h>)')
	compat_guard := '#if defined(__OBJC__) && defined(__GNUC__) && !defined(__clang__)'
	assert c_code.contains('${compat_guard}\n#define _Atomic volatile\n#endif\n#include <stdatomic.h>')
	assert c_code.contains('#include <stdatomic.h>\n${compat_guard}\n#undef _Atomic\n#endif')
	assert !c_code.contains('#include <pthread.h>')
	assert c_code.contains('typedef uint64_t u64;')
	assert !c_code.contains('typedef long long time_t;')
	assert !c_code.contains('typedef __SIZE_TYPE__ size_t;')
	assert !c_code.contains('typedef __UINTPTR_TYPE__ uintptr_t;')
	assert !c_code.contains('typedef struct FILE FILE;')
	assert c_code.contains('int backtrace(void** __array, int __size);')
	assert c_code.contains('char** backtrace_symbols(void* const* __array, int __size);')
	assert c_code.contains('void backtrace_symbols_fd(void* const* __array, int __size, int __fd);')
	assert !c_code.contains('static __v_thread __v_thread_spawn(')
	for name in ['open', 'read', 'close', 'pipe', 'signal', 'sysconf', 'setbuf', 'fseeko', 'memmem',
		'mempcpy', 'chmod', 'lstat', 'mkdir', 'opendir', 'readdir', 'syscall', 'gettimeofday'] {
		assert !g.should_emit_c_extern_decl(name), name
	}
}

fn test_system_libc_preamble_uses_system_pointer_types() {
	mut g := FlatGen.new()
	g.add_c_directive('main', '#include <stdint.h>', false)
	g.preamble()
	c_code := g.sb.str()
	assert c_code.contains('#include <stdint.h>')
	assert c_code.contains('#include <stddef.h>')
	assert c_code.contains('typedef uint64_t u64;')
	assert !c_code.contains('typedef __SIZE_TYPE__ size_t;')
	assert !c_code.contains('typedef __UINTPTR_TYPE__ uintptr_t;')
}

fn test_preamble_clears_fortified_macros_after_system_and_target_headers() {
	for target_headers in [false, true] {
		mut g := FlatGen.new()
		g.set_target_libc_headers(target_headers)
		g.add_c_directive('main', '#include <stdint.h>', false)
		g.preamble()
		c_code := g.sb.str()
		header := c_code.last_index('#include <string.h>') or { panic('missing string header') }
		for name in ['memcpy', 'memmove', 'memset', 'snprintf'] {
			undef := c_code.last_index('#undef ${name}') or { panic('missing undef for ${name}') }
			assert undef > header, 'target_headers=${target_headers}, name=${name}'
		}
	}
}

fn test_target_libc_preamble_emits_only_thread_type_for_type_only_usage() {
	mut g := FlatGen.new()
	g.set_target_libc_headers(true)
	g.needs_thread_type = true
	g.preamble()
	c_code := g.sb.str()
	assert c_code.contains('#include <pthread.h>')
	assert c_code.contains('typedef struct { pthread_t handle; } __v_thread;')
	assert !c_code.contains('static __v_thread __v_thread_spawn(')
	assert !c_code.contains('static void* __v_thread_join(')
	assert !c_code.contains('pthread_equal(a.handle, b.handle)')
}

fn test_target_libc_preamble_emits_pthread_runtime_when_threads_are_used() {
	mut g := FlatGen.new()
	g.set_target_libc_headers(true)
	g.needs_thread_runtime = true
	g.preamble()
	c_code := g.sb.str()
	assert c_code.contains('#include <pthread.h>')
	assert c_code.contains('static __v_thread __v_thread_spawn(')
	assert c_code.contains('static void* __v_thread_join(')
	assert c_code.contains('pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED)')
	assert c_code.contains('pthread_equal(a.handle, b.handle) != 0')
	assert c_code.contains('void* p = v_gc_malloc_uncollectable(size);')
	assert c_code.contains('v_gc_free(ptr);')
}

fn test_object_file_boehm_declares_gc_helpers_before_thread_allocation() {
	mut g := FlatGen.new()
	g.compile_defines = ['gcboehm']
	g.set_object_file_mode(true)
	g.needs_thread_runtime = true
	g.preamble()
	c_code := g.sb.str()
	alloc := c_code.index('static void* __v_thread_alloc(') or { -1 }
	assert alloc >= 0
	// The helper definitions are embedded as `static` in object-file mode, so their
	// prototypes must be `static` too and must precede the first call site.
	alloc_decl := c_code.index('static void* v_gc_malloc_uncollectable(size_t size);') or { -1 }
	assert alloc_decl >= 0 && alloc_decl < alloc
	free_decl := c_code.index('static void v_gc_free(void* ptr);') or { -1 }
	assert free_decl >= 0 && free_decl < alloc
}

fn test_vinix_target_libc_thread_runtime_uses_freestanding_pthread_abi() {
	mut g := FlatGen.new()
	g.target = pref.target_from('vinix', 'arm64') or { panic(err) }
	g.set_target_libc_headers(true)
	g.needs_thread_runtime = true
	g.preamble()
	c_code := g.sb.str()
	assert c_code.contains('pthread_create(&result.handle, NULL, (void*)start, arg)')
	assert c_code.contains('pthread_create(&handle, NULL, (void*)__v_detached_thread_start, context)')
	assert c_code.contains('if (pthread_detach(handle) != 0) exit(1);')
	// Detached spawn wrappers free their argument block with it.
	assert c_code.contains('static void __v_thread_free(void* ptr) { free(ptr); }')
	assert !c_code.contains('pthread_attr_init(&attr)')
	assert !c_code.contains('fprintf(stderr, "V thread')
	assert !c_code.contains('abort();')
}

fn test_target_libc_preamble_includes_pthread_for_direct_calls_without_thread_runtime() {
	mut g := FlatGen.new()
	g.set_target_libc_headers(true)
	g.c_extern_refs['pthread_mutex_lock'] = true
	g.preamble()
	c_code := g.sb.str()
	assert c_code.contains('#include <pthread.h>')
	assert !c_code.contains('static __v_thread __v_thread_spawn(')
}

fn test_target_libc_preamble_includes_pthread_for_pthread_backed_types() {
	mut g := FlatGen.new()
	g.set_target_libc_headers(true)
	g.needs_pthread_header = true
	g.preamble()
	c_code := g.sb.str()
	assert c_code.contains('#include <pthread.h>')
	assert !c_code.contains('typedef struct { pthread_t handle; } __v_thread;')
	assert !c_code.contains('static __v_thread __v_thread_spawn(')
}

fn test_headerless_linux_stat_preamble_supports_s390x() {
	mut g := FlatGen.new()
	g.headerless_linux_stat_struct()
	c_code := g.sb.str()
	s390_guard := '#elif defined(__s390x__)'
	s390_layout := 'struct stat { u64 st_dev; u64 st_ino; u64 st_nlink; u32 st_mode; u32 st_uid; u32 st_gid; int __glibc_reserved0; u64 st_rdev; i64 st_size; i64 st_atime; unsigned long st_atimensec; i64 st_mtime; unsigned long st_mtimensec; i64 st_ctime; unsigned long st_ctimensec; i64 st_blksize; i64 st_blocks; i64 __glibc_reserved[3]; };'
	assert c_code.contains('${s390_guard}\n${s390_layout}'), c_code
}

fn test_arch_macros_cover_all_supported_targets() {
	mut g := FlatGen.new()
	g.write_arch_macros()
	c_code := g.sb.str()
	for architecture, id in {
		'amd64':       1
		'arm64':       2
		'arm32':       3
		'rv64':        4
		'rv32':        5
		'x86':         6
		's390x':       7
		'ppc64le':     8
		'loongarch64': 9
		'sparc64':     10
		'ppc64':       11
		'ppc':         12
	} {
		assert c_code.contains('#define __V_${architecture} 1'), architecture
		assert c_code.contains('#define __V_architecture ${id}'), architecture
	}
}

fn test_libc_compat_gettid_supports_s390x() {
	mut g := FlatGen.new()
	g.libc_compat_fns['gettid'] = true
	g.libc_compat_decls()
	c_code := g.sb.str()
	assert c_code.contains('#elif defined(__s390x__)\n#define SYS_gettid 236'), c_code
}

fn test_headerless_libc_preamble_uses_v_mach_timebase_declaration() {
	mut g := FlatGen.new()
	g.headerless_libc_preamble()
	assert g.should_emit_c_extern_decl('mach_timebase_info')
	// Compiler builtins never get a prototype; clang rejects redeclaring them.
	assert !g.should_emit_c_extern_decl('__atomic_fetch_add')
	assert !g.should_emit_c_extern_decl('__builtin_expect')
}

fn test_headerless_platform_constants_include_process_errno_values() {
	mut g := FlatGen.new()
	g.headerless_platform_constants()
	c_code := g.sb.str()
	for definition in ['#define EPERM 1', '#define ESRCH 3', '#define EACCES 13'] {
		assert c_code.contains(definition), definition
	}
}

fn test_manual_stdlib_headers_define_l_tmpnam_for_glibc() {
	// The v3 backend embeds and reuses the v1 c_headers prelude (see manual_stdlib_c_headers).
	// Make sure the glibc L_tmpnam define is inherited, so a module header that pulls <stdio.h>
	// in on glibc still finds L_tmpnam; see https://github.com/vlang/v/issues/28108 .
	headers := manual_stdlib_c_headers()
	assert headers.contains('#if defined(__GLIBC__) || defined(__GNU_LIBRARY__)'), headers#[-500..]
	assert headers.contains('#ifndef L_tmpnam\n#define L_tmpnam 20\n#endif'), headers#[-500..]
}

fn test_builtin_abi_decls_reuse_tcc_x64_stdatomic_fence_declaration() {
	mut g := FlatGen.new()
	g.atomic_thread_fence_compat_decls()
	c_code := g.sb.str()
	assert c_code.contains('#if defined(_WIN32) && (defined(__TINYC__) || (defined(_MSC_VER) && !defined(__clang__)))\n/* V atomic.h supplies atomic_thread_fence on Windows TCC and MSVC. */')
	assert c_code.contains('#define atomic_thread_fence(order) __atomic_thread_fence(order)')
	assert c_code.contains('#elif defined(__TINYC__) && (defined(__FreeBSD__) || defined(__OpenBSD__)) && defined(__x86_64__)\n#if !defined(atomic_thread_fence) && !defined(__atomic_thread_fence)\nextern void __atomic_thread_fence(int order);')
	// a <stdatomic.h> included first already defines the macro; defining it again is a warning
	assert c_code.contains('#elif !defined(atomic_thread_fence)\n#define atomic_thread_fence(order) __atomic_thread_fence(order)')
}

fn test_map_equality_fallback_does_not_infer_value_type_from_size() {
	mut g := FlatGen.new()
	g.map_equality_fallback_decls()
	c_code := g.sb.str()
	assert c_code.contains('v_map_value_eq(void* a, void* b, int value_bytes) { return memcmp(a, b, value_bytes) == 0; }')
	assert !c_code.contains('value_bytes == sizeof(map)')
	assert !c_code.contains('value_bytes == sizeof(string)')
}

fn test_builtin_heap_tracking_fallbacks_do_not_redefine_user_hooks() {
	mut fallback := FlatGen.new()
	fallback.heap_tracking_fallback_decls()
	assert fallback.sb.str().contains('V_WEAK void vheap_alloc')

	mut tracked := FlatGen.new()
	tracked.set_track_heap(true)
	tracked.heap_tracking_fallback_decls()
	assert tracked.sb.len == 0
}

fn test_system_libc_headers_make_stdatomic_compatible_with_gnu_objective_c() {
	mut g := FlatGen.new()
	g.system_libc_headers()
	c_code := g.sb.str()
	assert c_code.contains('#if defined(__has_include)\n#if __has_include(<wchar.h>)\n#include <wchar.h>\n#endif\n#else\n#include <wchar.h>\n#endif')
	assert c_code.contains('#if defined(_WIN32) && (defined(__TINYC__) || (defined(_MSC_VER) && !defined(__clang__)))')
	assert c_code.contains('thirdparty/stdatomic/win/atomic.h"\n#else')
	compat_guard := '#if defined(__OBJC__) && defined(__GNUC__) && !defined(__clang__)'
	assert c_code.contains('${compat_guard}\n#define _Atomic volatile\n#endif\n#include <stdatomic.h>')
	assert c_code.contains('#include <stdatomic.h>\n${compat_guard}\n#undef _Atomic\n#endif')
}

fn test_system_libc_headers_provide_posix_file_lock_flags() ! {
	$if windows || freestanding {
		return
	}
	mut g := FlatGen.new()
	g.compiler_vroot = @VEXEROOT
	g.system_libc_headers()
	dir := os.join_path(os.vtmp_dir(), 'system_file_lock_headers_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'lock.c')
	os.write_file(source, g.sb.str() + '\nint (*lock_file)(int, int) = flock;\nint main(void) { return (LOCK_EX | LOCK_NB | LOCK_SH | LOCK_UN) == 0; }\n')!
	compiled := os.exec(['cc', '-D_GNU_SOURCE=1', '-std=gnu11', '-Werror', '-fsyntax-only', source])
	assert compiled.exit_code == 0, compiled.output
}

fn test_system_libc_headers_leave_the_msvc_only_headers_to_the_c_preprocessor() {
	// The generated C is compiled by whatever C compiler the user picked, which is
	// not the one V generated it for: `vc/v_win.c` comes out of
	// `-cross -os windows -cc msvc` (gen_vc_ci.yml) and is then built by tcc, clang
	// and gcc (makev.bat). Choosing the MSVC-only headers at generation time baked
	// <intrin.h> and <dbghelp.h> into every Windows snapshot, and the bundled
	// TinyCC ships neither, so `makev.bat` died on
	// `include file 'intrin.h' not found` before compiling any line of V.
	// See #29146.
	mut g := FlatGen.new()
	// Generated exactly the way gen_vc_ci.yml generates the Windows snapshot.
	g.set_ccompiler('msvc')
	g.system_libc_headers()
	c_code := g.sb.str()
	// Only MSVC has these two, so the guard is the whole story: pinned as one block,
	// because a bare include of either one is exactly the regression.
	emitted := c_code.split_into_lines().filter(it.trim_space() in [
		'#include <intrin.h>',
		'#include <dbghelp.h>',
	]).map(it.trim_space())
	assert c_code_is_guarded_msvc_only(c_code), 'the snapshot emits ${emitted} unguarded, but only MSVC has those headers, so a snapshot built by tcc, clang or gcc fails with `include file not found`'
}

// c_code_is_guarded_msvc_only reports whether <intrin.h> and <dbghelp.h> are emitted
// as one `#if defined(_MSC_VER)` block, which is the only shape that lets a snapshot
// built by tcc, clang or gcc skip headers they do not have.
fn c_code_is_guarded_msvc_only(c_code string) bool {
	return c_code.contains('#if defined(_MSC_VER)\n#include <intrin.h>\n#include <dbghelp.h>\n#endif')
}

fn test_system_libc_headers_do_not_depend_on_the_c_compiler_v_was_generated_for() {
	// A snapshot is generated for one C compiler and compiled by another, so the
	// header set must not vary with `g.ccompiler`. Branches on it belong in the C
	// preprocessor instead: see #29146, where `if g.ccompiler == 'msvc'` made
	// `-cc msvc` the only spelling that could build a Windows snapshot, even
	// though <intrin.h>/<dbghelp.h> exist nowhere but under MSVC anyway.
	mut reference := []string{}
	for ccompiler in ['msvc', 'gcc', 'clang', 'tcc', 'tinyc'] {
		mut g := FlatGen.new()
		g.set_ccompiler(ccompiler)
		g.system_libc_headers()
		includes := g.sb.str().split_into_lines().filter(it.trim_space().starts_with('#include'))
			.map(it.trim_space())
		if reference.len == 0 {
			reference = includes.clone()
			continue
		}
		// Report the difference rather than both full lists: a header that is
		// missing from one spelling of the same snapshot is the whole finding.
		only_here := includes.filter(it !in reference)
		only_there := reference.filter(it !in includes)
		assert only_here.len == 0 && only_there.len == 0, '-cc ${ccompiler} emits ${only_here} but the msvc spelling emits ${only_there} instead'
	}
}

fn test_manual_windows_crt_declares_compiler_environment_setup() {
	headers := manual_stdlib_c_headers()
	declaration := 'V_CRT_LINKAGE int V_CRT_CALL _putenv_s(const char *name, const char *value);'
	assert headers.contains(declaration)
	mut g := windows_preamble_test_gen()
	g.compiler_vexe_env_setup = true
	g.compiler_vexe = 'C:/v/v.exe'
	g.compiler_vroot = 'C:/v'
	g.gen_compiler_vexe_env_setup()
	assert g.sb.str().contains('_putenv_s("VEXE", v_vexe);')
}

fn test_manual_header_preflight_matches_portable_no_builtin_and_object_generation() {
	for portable in [false, true] {
		for no_builtin in [false, true] {
			for object_file_mode in [false, true] {
				for target_libc_headers in [false, true] {
					mut ast := flat.FlatAst.new()
					mut tc := types.TypeChecker.new(&ast)
					mut prefs := pref.new_preferences()
					prefs.target = pref.host_target()
					prefs.output_cross_c = portable
					prefs.no_builtin = no_builtin
					prefs.target_libc_headers = target_libc_headers
					expected := !target_libc_headers && (portable || no_builtin || object_file_mode)
					assert uses_manual_stdlib_c_headers(&ast, &tc, prefs, [], object_file_mode) == expected
					mut g := FlatGen.new()
					g.a = &ast
					g.tc = &tc
					g.set_target(prefs.target)
					g.set_target_libc_headers(target_libc_headers)
					g.set_output_cross_c(portable)
					g.set_no_builtin(no_builtin)
					g.set_object_file_mode(object_file_mode)
					g.preamble()
					assert g.sb.str().contains('#define V_MANUAL_STDLIB_HEADERS 1') == expected
				}
			}
		}
	}
}

fn test_arm32_output_undefines_tinycc_identifier_macros() {
	mut g := FlatGen.new()
	g.set_target(pref.target_from('linux', 'amd64')!)
	g.undef_target_identifier_macros()
	assert g.sb.len == 0, '64-bit output is unchanged'
	g.set_target(pref.target_from('linux', 'arm32')!)
	g.undef_target_identifier_macros()
	assert g.sb.str() == '#undef arm\n#undef arm_elf\n'
	$if !macos && !linux {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'arm32_identifier_macros_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	os.write_file(source, 'fn main() {\n\tarm := 3\n\tarm_elf := 4\n\tprintln(arm + arm_elf)\n}\n')!
	generated := os.exec([@VEXE, '-nocache', '-gc', 'none', '-os', 'linux', '-arch', 'arm32', '-cross',
		'-d', 'v3_headerless_bootstrap', '-o', c_file, source])
	assert generated.exit_code == 0, generated.output
	// TinyCC predefines both macros on 32-bit ARM.
	checked := os.exec([clang, '-target', 'armv7-unknown-linux-gnueabihf', '-std=c99', '-fsyntax-only',
		'-Wno-everything', '-Darm=1', '-Darm_elf=1', c_file])
	assert checked.exit_code == 0, checked.output
}

fn test_x86_64_sdk_symbols_are_only_written_for_macos_and_portable_c() {
	mut g := FlatGen.new()
	g.set_target(pref.target_from('macos', 'amd64') or { panic(err) })
	assert (g.c_extern_darwin_x64_symbol('stat') or { '' }) == '_stat$INODE64'
	// arm64 output gets the same text; the C preprocessor picks the plain prototype.
	g.set_target(pref.target_from('macos', 'arm64') or { panic(err) })
	assert (g.c_extern_darwin_x64_symbol('readdir') or { '' }) == '_readdir$INODE64'
	assert g.c_extern_darwin_x64_symbol('closedir') == none
	g.set_target(pref.target_from('linux', 'amd64') or { panic(err) })
	assert g.c_extern_darwin_x64_symbol('stat') == none
	// A portable snapshot such as vc/v.c is compiled on Intel Macs too.
	g.output_cross_c = true
	assert (g.c_extern_darwin_x64_symbol('stat') or { '' }) == '_stat$INODE64'
	g.output_cross_c = false
	g.set_target(pref.target_from('ios', 'arm64') or { panic(err) })
	assert g.c_extern_darwin_x64_symbol('stat') == none
}

// The table is checked against the installed SDK: its headers have to link every
// available function to the listed symbol on x86_64.
fn test_x86_64_sdk_symbol_table_matches_the_installed_sdk() {
	$if !macos {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'darwin_x64_sdk_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	// Query the compiler's SDK, which may differ from the running macOS version.
	version_source := os.join_path(dir, 'sdk_version.c')
	os.write_file(version_source, '#include <AvailabilityMacros.h>\nV_DARWIN_SDK_MAX __MAC_OS_X_VERSION_MAX_ALLOWED\n')!
	version := cmdexec.run('cc', ['-arch', 'x86_64', '-E', '-P', version_source])
	assert version.exit_code == 0, version.output
	assert version.output.contains('V_DARWIN_SDK_MAX '), version.output
	sdk_version := version.output.all_after('V_DARWIN_SDK_MAX ').trim_space().int()
	assert sdk_version > 0, version.output
	mut sdk_symbols := map[string]string{}
	for name, symbol in c_darwin_x64_sdk_symbols {
		// These dirent APIs were added in the macOS 26.4 SDK. Older SDKs still
		// validate every other entry instead of failing on undeclared names.
		if sdk_version < 260400 && name in ['fdscandir', 'fdscandir_b', 'scandirat', 'scandirat_b'] {
			continue
		}
		sdk_symbols[name] = symbol
	}
	mut code := ''
	for header in ['dirent.h', 'fts.h', 'ftw.h', 'glob.h', 'stdlib.h', 'syslog.h', 'unistd.h',
		'sys/mount.h', 'sys/select.h', 'sys/stat.h'] {
		code += '#include <${header}>\n'
	}
	code += 'void* v_sdk_symbols[] = {\n'
	for name, _ in sdk_symbols {
		code += '\t(void*)&${name},\n'
	}
	code += '};\n'
	source := os.join_path(dir, 'sdk.c')
	object := os.join_path(dir, 'sdk.o')
	os.write_file(source, code)!
	build := cmdexec.run('cc', ['-arch', 'x86_64', '-w', '-c', '-o', object, source])
	assert build.exit_code == 0, build.output
	result := cmdexec.run('nm', ['-u', object])
	assert result.exit_code == 0, result.output
	symbols := result.output.split_into_lines().map(it.trim_space())
	for name, symbol in sdk_symbols {
		assert symbol in symbols, '${name}: ${symbols}'
	}
}

fn test_freestanding_threads_use_canonical_kernel_runtime() {
	for target in ['linux:amd64', 'linux:arm64', 'macos:amd64'] {
		for preamble in ['system', 'headerless', 'target'] {
			mut g := FlatGen.new()
			parts := target.split(':')
			g.target = pref.target_from(parts[0], parts[1]) or { panic(err) }
			g.compile_defines = ['freestanding']
			g.needs_thread_runtime = true
			match preamble {
				'system' { g.system_libc_preamble() }
				'headerless' { g.headerless_thread_runtime() }
				else { g.target_libc_thread_runtime() }
			}
			code := g.sb.str()
			assert code.contains('v_bare_thread_create(start, arg,'), preamble
			assert code.contains('v_bare_thread_join(thread.handle)'), preamble
			assert code.contains('v_bare_thread_detach(thread.handle)'), preamble
			assert !code.contains('pthread_create'), preamble
			assert !code.contains('return (void*)0;'), preamble
		}
	}
}

fn test_freestanding_macos_arm_and_shared_host_keep_real_pthreads() {
	for target in ['macos:amd64:shared', 'linux:amd64:shared', 'macos:arm64:standalone'] {
		parts := target.split(':')
		mut g := FlatGen.new()
		g.target = pref.target_from(parts[0], parts[1]) or { panic(err) }
		g.compile_defines = ['freestanding']
		if parts[2] == 'shared' { g.compile_defines << 'v_bare_no_startup' }
		g.needs_thread_runtime = true
		g.system_libc_preamble()
		code := g.sb.str()
		assert code.contains('pthread_create(&result.handle,'), target
		assert code.contains('pthread_join(thread.handle,'), target
		assert !code.contains('v_bare_thread_create'), target
	}
}

fn test_unsupported_freestanding_thread_runtime_is_consistent_and_keeps_vinix() {
	for preamble in ['system', 'headerless', 'target'] {
		for target in ['freebsd', 'linux'] {
			mut g := FlatGen.new()
			g.target = pref.target_from(target, if target == 'linux' { 'riscv64' } else { 'amd64' }) or { panic(err) }
			g.compile_defines = ['freestanding']
			g.needs_thread_runtime = true
			match preamble {
				'system' { g.system_libc_preamble() }
				'headerless' { g.headerless_thread_runtime() }
				else { g.target_libc_thread_runtime() }
			}
			code := g.sb.str()
			assert code.contains('#error "V spawn is unsupported'), '${target}: ${preamble}'
			assert !code.contains('pthread_create'), '${target}: ${preamble}'
		}
	}
	mut kernel := FlatGen.new()
	kernel.target = pref.target_from('vinix', 'amd64') or { panic(err) }
	kernel.compile_defines = ['freestanding']
	assert !kernel.unsupported_freestanding_threads()
}

fn test_preamble_defines_c23_null_pointer_macro() {
	mut g := FlatGen.new()
	g.a = &flat.FlatAst{}
	g.target = pref.host_target()
	g.preamble()
	c_code := g.sb.str()
	assert c_code.contains('#define V_NULL nullptr'), c_code
	assert c_code.contains('#define V_NULL ((void*)0)'), c_code
	assert c_code.contains('#define V_NULL 0'), c_code
	assert c_code.contains('__cplusplus >= 201103L'), c_code
	assert c_code.contains('__STDC_VERSION__ >= 202311L'), c_code
}

fn test_preamble_defines_version_keyed_compat_macros() {
	mut g := FlatGen.new()
	g.a = &flat.FlatAst{}
	g.target = pref.host_target()
	g.preamble()
	c_code := g.sb.str()
	assert c_code.contains('#define V_ALIGNOF(x) _Alignof(x)'), c_code
	assert c_code.contains('#define V_ALIGNOF(x) alignof(x)'), c_code
	assert c_code.contains('#define V_ALIGNOF(x) __alignof(x)'), c_code
	assert c_code.contains('#define V_ALIGNOF(x) __alignof__(x)'), c_code
	assert c_code.contains('__STDC_VERSION__ >= 201112L'), c_code
	assert c_code.contains('#define inline'), c_code
	assert c_code.contains('#define V_WEAK __attribute__((weak))'), c_code
	assert c_code.contains('#define V_NOINLINE __attribute__((noinline))'), c_code
	assert c_code.contains('#define V_WEAK') && c_code.contains('#define V_NOINLINE'), c_code
}

fn test_preamble_thread_local_macro_preserves_compiler_fallbacks() {
	mut g := FlatGen.new()
	g.a = &flat.FlatAst{}
	g.target = pref.host_target()
	g.preamble()
	c_code := g.sb.str()
	assert c_code.contains('#define V_THREAD_LOCAL thread_local'), c_code
	assert c_code.contains('#define V_THREAD_LOCAL __declspec(thread)'), c_code
	assert c_code.contains('#define V_THREAD_LOCAL _Thread_local'), c_code
	assert c_code.contains('#define V_THREAD_LOCAL __thread'), c_code
	assert c_code.contains('!defined(__TINYC__)'), c_code
}

fn test_alignment_macro_preserves_gnu_preferred_alignment() {
	mut g := FlatGen.new()
	g.a = &flat.FlatAst{}
	g.target = pref.host_target()
	g.preamble()
	block := g.sb.str().all_after('#if !defined(V_ALIGNOF)').all_before('#if !defined(V_WEAK)')
	assert block.index('#define V_ALIGNOF(x) __alignof__(x)')? < block.index('#define V_ALIGNOF(x) _Alignof(x)')?
	assert block.contains('#if defined(__GNUC__) || defined(__clang__)'), block
}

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
	root := os.join_path(os.vtmp_dir(), 'v_postinclude_prototype_${os.getpid()}')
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
	root := os.join_path(os.vtmp_dir(), 'v_unscanned_header_${os.getpid()}')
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
	root := os.join_path(os.vtmp_dir(), 'v_cflag_header_include_${os.getpid()}')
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
	root := os.join_path(os.vtmp_dir(), 'v_preinclude_macro_state_${os.getpid()}')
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

fn test_headerless_preamble_owns_the_libc_sigaction_layout() {
	// V's own C.sigaction fields once gave headerless builds a 32-byte struct, which
	// the real sigaction() wrote with the libc layout instead.
	for system_libc in [false, true] {
		g := posix_declaration_filter_gen('macos', system_libc)
		assert g.skip_builtin_struct('C.sigaction'), 'system_libc=${system_libc}'
	}
	mut g := FlatGen.new()
	g.headerless_sigaction_struct()
	c_code := g.sb.str()
	handler := 'union { void* sa_handler; void* sa_sigaction; };'
	assert c_code.contains('#if defined(__APPLE__) || defined(__OpenBSD__)\nstruct sigaction { ${handler} u32 sa_mask; int sa_flags; };'), c_code
	assert c_code.contains('#elif defined(__FreeBSD__) || defined(__DragonFly__)\nstruct sigaction { ${handler} int sa_flags; u32 sa_mask[4]; };'), c_code
	assert c_code.contains('#else\nstruct sigaction { ${handler} unsigned long sa_mask[128 / sizeof(unsigned long)]; int sa_flags; void (*sa_restorer)(void); };'), c_code
	g = FlatGen.new()
	g.headerless_libc_preamble()
	assert g.sb.str().count('struct sigaction { ') == 7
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
	dir := os.join_path(os.vtmp_dir(), 'v_c_struct_source_owner_${os.getpid()}')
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
	root := os.join_path(os.vtmp_dir(), 'v_mach_task_api_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	program := '@[typedef]\nstruct C.task_t {}\nstruct C.task_basic_info { resident_size u64 }\nfn C.mach_task_self() C.task_t\nfn C.task_info(C.task_t, i32, &int, &u32) i32\nfn main() {\n mut info := C.task_basic_info{}\n mut count := u32(C.MACH_TASK_BASIC_INFO_COUNT)\n status := C.task_info(C.mach_task_self(), C.TASK_BASIC_INFO, unsafe { &int(&info) }, &count)\n assert status == C.KERN_SUCCESS\n assert info.resident_size > 0\n println("\${sizeof(C.task_basic_info)}:\${__offsetof(C.task_basic_info, resident_size)}:\${u32(C.MACH_TASK_BASIC_INFO_COUNT)}:\${i32(C.TASK_BASIC_INFO)}")\n}\n'
	mut sources := []string{}
	for explicit_header in [false, true] {
		prefix := if explicit_header { '#include <mach/mach.h>\n' } else { '' }
		source := os.join_path(root, 'main_${explicit_header}.c.v')
		os.write_file(source, prefix + program)!
		sources << source
	}
	mut runs := []thread os.Result{}
	for source in sources {
		runs << spawn run_source_directive_probe(['-cc', cc, '-cstrict', '-gc', 'none', '-nocache',
			'-no-retry-compilation', 'run', source])
	}
	mut layouts := []string{}
	for ran in runs.wait() {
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
	os.write_file(source, 'fn main() { println(1) }\n')!
	// Pin a supported Linux bare runtime. Writing `.c` output only generates C;
	// no Linux toolchain is needed, even when the host is Windows or macOS.
	for freestanding in [false, true] {
		variants := [false, true]
		mut builds := []thread os.Result{}
		for target_headers in variants {
			output := os.join_path(dir, 'main_${freestanding}_${target_headers}.c')
			mut args := ['-no-retry-compilation', '-gc', 'none', '-nocache', '-os', 'linux', '-arch',
				'amd64']
			if freestanding {
				args << '-freestanding'
			}
			if target_headers {
				args << '-target-libc-headers'
			}
			args << ['-o', output, source]
			builds << spawn run_source_directive_probe(args)
		}
		for i, result in builds.wait() {
			target_headers := variants[i]
			output := os.join_path(dir, 'main_${freestanding}_${target_headers}.c')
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
	root := os.join_path(os.vtmp_dir(), 'v_inactive_include_ownership_${os.getpid()}')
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
