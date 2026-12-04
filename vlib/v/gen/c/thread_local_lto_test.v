module c

import v.pref

// OpenBSD's compilers emulate TLS: a cached module object refers to a thread-local of
// the program as `__emutls_v.<name>`, and `-flto` internalized the definition, so
// every `-prod` program that linked cached objects failed with an undefined symbol.
fn test_openbsd_thread_locals_stay_external_under_lto() {
	for os_name, keep in {
		'openbsd': true
		'linux':   false
		'macos':   false
	} {
		mut g := FlatGen.new()
		g.target = pref.target_from(os_name, 'amd64') or { panic(err) }
		g.emit_thread_local_decl_after_tinyc('PanicState g_panic_state = {0};')
		code := g.sb.str()
		assert code.contains('__attribute__((used)) _Thread_local PanicState g_panic_state') == keep, '${os_name}: ${code}'
		assert code.contains('__declspec(thread) PanicState g_panic_state'), code
	}
}
