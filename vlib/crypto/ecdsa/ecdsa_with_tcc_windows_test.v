import os

// A program that uses the bundled mbedTLS must link with the bundled TCC,
// without falling back to another C compiler. V defines `UNICODE` for every C
// unit of a Windows program built with the default collector, and a Win32
// name that is a macro over an `A` and a `W` entry point then names the `W`
// one, which TCC's import definitions may not list
// (https://github.com/vlang/v/issues/33015: the entropy provider's
// `CryptAcquireContext`). Where gcc is installed the fallback succeeds and
// only its warning shows, so the warning is what this test refuses. The
// program generates a key, so the entropy provider is also run. The build
// names its collector and takes no flags from the environment: `-gc none`
// defines no `UNICODE`, and would pass here whatever the sources call.
fn test_a_program_using_the_bundled_mbedtls_links_with_the_bundled_tcc_without_a_fallback() {
	vexe := @VEXE
	tcc := os.join_path(os.dir(vexe), 'thirdparty', 'tcc', 'tcc.exe')
	if !os.exists(tcc) {
		eprintln('skipping: no bundled tcc at ${tcc}')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'ecdsa_with_tcc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'import crypto.ecdsa\n\nfn main() {\n\tpub_key, _ := ecdsa.generate_key() or { panic(err) }\n\tprintln(pub_key.str().len > 0)\n}\n')!
	exe := os.join_path(dir, 'main.exe')
	os.unsetenv('VFLAGS')
	build := os.exec([vexe, '-cc', 'tcc', '-gc', 'boehm', '-o', exe, source])
	assert !build.output.contains('falling back'), build.output
	assert !build.output.contains('could not be used'), build.output
	assert !build.output.contains('unresolved reference'), build.output
	assert build.exit_code == 0, build.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'true'
}
