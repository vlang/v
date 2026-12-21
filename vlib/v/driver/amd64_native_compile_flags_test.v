module driver

// The amd64 native C support discovery compiles one C file. An assembly input
// left in the flags becomes a second input and gcc rejects the -o with -c
// combination, so assembly files must be filtered like the other inputs.
fn test_amd64_native_compile_flags_drops_assembly_inputs() {
	flags := ['-w', '-fwrapv', '-I/usr/include', '-D_GNU_SOURCE', '/v/thirdparty/stdatomic/nix/atomic.S',
		'/v/thirdparty/foo/bar.s', '-pthread', '-O2']
	assert amd64_native_compile_flags(flags) == ['-w', '-fwrapv', '-I/usr/include', '-D_GNU_SOURCE',
		'-pthread', '-O2']
}

fn test_amd64_native_compile_flags_keeps_pure_compiler_flags() {
	assert amd64_native_compile_flags(['-g', '-target', 'x86_64-linux-gnu']) == ['-g', '-target',
		'x86_64-linux-gnu']
}
