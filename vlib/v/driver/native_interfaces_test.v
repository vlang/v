module driver

import os
import v.flat
import v.gen.c as cgen
import v.pref

// native_interface_test_compiler returns the C compiler the manifest tests probe
// with. A Windows `clang` usually targets the MSVC ABI, which V cannot build
// Windows programs with, so a Windows build never probes with it; use the MinGW
// gcc there.
fn native_interface_test_compiler() !string {
	return os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' })
}

// native_interface_manifest_input returns the entry of the dependency manifest of
// `closure` that names `path`, or '' without one. A compiler lists a header the
// way its include spells it, which on Windows can separate the parts with `/`
// (MinGW gcc), so the entries are compared by real path.
fn native_interface_manifest_input(closure &V3NativeInputClosure, path string) string {
	real := os.real_path(path)
	for input in closure.inputs['__v3_c_flags__'] {
		if os.real_path(input) == real {
			return input
		}
	}
	return ''
}

// A build asks its C compiler for the version once, and once for the native interfaces: the
// preprocessor that validates them also lists what they include.
fn assert_native_interface_closure_starts_the_compiler_once(a &flat.FlatAst, prefs &pref.Preferences, compiler string, inputs &cgen.CacheNativeInputs, root string) ! {
	$if windows {
		return
	}
	calls := os.join_path(root, 'calls')
	wrapper := os.join_path(root, 'logged_cc')
	os.write_file(wrapper, '#!/bin/sh\necho "$*" >> "${calls}"\nexec "${compiler}" "$@"\n')!
	os.chmod(wrapper, 0o700)!
	mut stats := CObjectCacheStats{}
	identity := v3_c_compiler_identity(wrapper, mut stats)
	assert identity.starts_with(wrapper + '\t')
	assert v3_shared_c_compiler_identity_memo(wrapper, mut stats).starts_with(wrapper + '\t')
	expected := v3_native_interface_closure(a, prefs, [], compiler, inputs)
	closure := v3_native_interface_closure_cached(a, prefs, [], wrapper, inputs, '', mut stats)
	assert closure.unassignable == ''
	assert closure.inputs == expected.inputs
	path, version := c_object_compiler_identity(wrapper, mut stats)
	assert path == wrapper
	assert version.starts_with(stats.compiler_answers[wrapper].output)
	started := os.read_lines(calls)!
	assert started.len == 2, started.str()
	assert started[0] == '--version'
	assert started[1].contains(' -E '), started[1]
	// The answers belong to one build: the next one asks again.
	mut next := CObjectCacheStats{}
	assert v3_c_compiler_identity(wrapper, mut next) == identity
	assert os.read_lines(calls)!.len == 3
}

fn test_native_interface_manifest_excludes_probe_by_real_path() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_interface_probe_path_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	probe := os.join_path(root, 'probe.c')
	header := os.join_path(root, 'probe.h')
	os.write_file(probe, '')!
	os.write_file(header, '')!
	alias := root + os.path_separator + '.' + os.path_separator + 'probe.c'
	spelling := $if windows { alias.replace('\\', '/') } $else { alias }
	header_alias := root + os.path_separator + '.' + os.path_separator + 'probe.h'
	assert spelling != probe
	assert os.real_path(spelling) == os.real_path(probe)
	assert v3_native_interface_manifest_files([spelling, header, probe, header_alias], probe) == [
		header,
		header_alias,
	]
}

// A compiler manifest can list a header under a spelling that is not its real
// path (a macOS SDK symlink, a MinGW `..` path): its digest is found under that
// spelling.
fn test_external_input_digests_are_keyed_by_manifest_spelling() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_interface_digest_path_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'probe.h')
	os.write_file(header, 'typedef int probe_value;\n')!
	alias := root + os.path_separator + '.' + os.path_separator + 'probe.h'
	spelling := $if windows { alias.replace('\\', '/') } $else { alias }
	assert os.real_path(spelling) != spelling
	closure := V3NativeInputClosure{
		inputs: {
			'__v3_c_flags__': [spelling]
		}
	}
	mut state := V3ModuleCacheState{}
	assert prepare_v3_cache_external_inputs(mut state, &cgen.CacheNativeInputs{}, &closure)
	assert v3_external_input_digests_complete(&state)
	assert state.external_input_digests[spelling] == v3_file_sha256_hex(header)?
}

fn test_native_interface_contract_requires_known_paths_and_complete_manifest() ! {
	compiler := native_interface_test_compiler() or { return }
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_interface_contract_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	headers := os.join_path(root, 'thirdparty', 'mbedtls', 'include', 'mbedtls')
	os.mkdir_all(headers)!
	header := os.real_path(os.join_path(headers, 'probe.h'))
	nested := os.real_path(os.join_path(headers, 'nested.h'))
	os.write_file(header, '#include "nested.h"\n')!
	os.write_file(nested, 'typedef int probe_value;\n')!
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'vlib', 'net', 'mbedtls', 'mbedtls.c.v'))
	a.add_val(.module_decl, 'mbedtls')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${header}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'mbedtls': [header]
		}
		native_paths:  {
			header: true
		}
	}
	prefs := pref.Preferences{ vroot: root, target: pref.host_target() }
	closure := v3_native_interface_closure(&a, &prefs, [], compiler, &inputs)
	assert closure.unassignable == ''
	assert native_interface_manifest_input(&closure, header) != ''
	assert native_interface_manifest_input(&closure, nested) != ''
	for input in closure.inputs['__v3_c_flags__'] {
		assert os.is_file(input), input
	}
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).inputs == closure.inputs
	assert_native_interface_closure_starts_the_compiler_once(&a, &prefs, compiler, &inputs, root)!
	configuration_names := ['MBEDTLS_CONFIG_FILE', 'MBEDTLS_USER_CONFIG_FILE',
		'MBEDTLS_PSA_CRYPTO_CONFIG', 'MBEDTLS_PSA_CRYPTO_CONFIG_FILE',
		'MBEDTLS_PSA_CRYPTO_USER_CONFIG_FILE']
	for name in configuration_names {
		assert v3_native_interface_closure(&a, &prefs, ['-D${name}="custom.h"'], compiler, &inputs).unassignable != '', name
		for directive in ['define', 'undef'] {
			mut configured := flat.FlatAst.new()
			configured.add_node(flat.Node{ kind: .directive, value: directive, typ: flat.source_type_id('${name} "custom.h"') })
			assert v3_native_interface_closure(&configured, &prefs, [], compiler, &inputs).unassignable != '', '${directive} ${name}'
		}
		assert_native_interface_environment_override(name, &a, &prefs, compiler, &inputs)
	}
	for override in ['-Wp,-include,custom.h', '@custom.rsp'] {
		assert v3_native_interface_closure(&a, &prefs, [override], compiler, &inputs).unassignable != ''
	}
	mut first := V3ModuleCacheState{}
	assert prepare_v3_cache_external_inputs(mut first, &inputs, &closure)
	assert v3_external_input_digests_complete(&first)
	os.write_file(nested, 'typedef int other_value;\n')!
	changed := v3_native_interface_closure(&a, &prefs, [], compiler, &inputs)
	mut second := V3ModuleCacheState{}
	assert prepare_v3_cache_external_inputs(mut second, &inputs, &changed)
	assert v3_external_input_digests_complete(&second)
	first_nested := native_interface_manifest_input(&closure, nested)
	second_nested := native_interface_manifest_input(&changed, nested)
	assert first.external_input_digests[first_nested] != second.external_input_digests[second_nested]
	assert v3_native_interface_closure(&a, &prefs, [], 'tcc', &inputs).unassignable != ''
	for macro_name in ['__DATE__', '__TIME__', '__TIMESTAMP__'] {
		os.write_file(nested, 'static const char *probe_build = ${macro_name};\n')!
		assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable != '', macro_name
		os.write_file(nested, '#define PROBE_DELAYED ${macro_name}\n')!
		assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable != '', 'delayed ${macro_name}'
		// Forced headers precede the probe's poison pragma. A guard keeps the
		// later ordinary include from independently diagnosing the macro.
		os.write_file(nested, '#ifndef PROBE_FORCED_HEADER\n#define PROBE_FORCED_HEADER\nstatic const char *probe_build = ${macro_name};\n#endif\n')!
		for flags in [['-include', nested], ['-w', '-include', nested],
			['-Xclang', '-w', '-include', nested], ['-Xclang=-w', '-include', nested],
			['-Xclang', '-Wno-date-time', '-include', nested], ['--no-warnings', '-include', nested],
			['-Xclang', '--no-warnings', '-include', nested]] {
			assert v3_native_interface_closure(&a, &prefs, flags, compiler, &inputs).unassignable != '', '${macro_name}: ${flags}'
		}
	}
	os.write_file(nested, 'typedef int other_value;\n')!
	assert v3_native_interface_closure(&a, &prefs, ['-w', '-include', nested], compiler, &inputs).unassignable == ''
	os.rm(nested)!
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable != ''
	assert !v3_web_native_interface(os.join_path(root, 'thirdparty', 'zstd', 'zstd.c'), root)
	assert !v3_web_native_interface(os.join_path(root, 'thirdparty', 'mbedtls', 'include_other', 'x.h'), root)
	assert !v3_web_native_interface(os.join_path(root, 'thirdparty', 'mbedtls', 'include', 'x.c'), root)
	assert v3_web_native_interface(os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v',
		'cmdexec', 'cmdexec_poll.h')), @VEXEROOT)
	assert !v3_web_native_interface(os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h'),
		@VEXEROOT)
	forced := cgen.CacheNativeInputs{
		module_inputs: inputs.module_inputs
		macro_paths:   {
			header: true
		}
	}
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &forced).unassignable != ''
}

// This audited Windows header is declaration-only, so Clang/GCC can check
// its exact dependency closure with their compiler-produced -M manifest.
// A modified header and TinyCC must still fail closed; no test is skipped.
fn test_windows_core_header_manifest_is_audited_and_invalidateable() ! {
	compiler := native_interface_test_compiler() or { return }
	root := os.join_path(os.real_path(os.vtmp_dir()), 'core_windows_interface_${os.getpid()}')
	header := os.join_path(root, 'vlib', 'builtin', 'core_windows.h')
	os.mkdir_all(os.dir(header))!
	defer { os.rmdir_all(root) or {} }
	original := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'core_windows.h')
	os.cp(original, header)!
	canonical := os.real_path(header)
	assert v3_windows_native_interface(canonical, root)
	assert !v3_windows_native_interface(os.join_path(root, 'elsewhere', 'core_windows.h'),
		root)
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'vlib', 'builtin', 'main.c.v'))
	a.add_val(.module_decl, 'builtin')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${canonical}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'builtin': [canonical]
		}
		native_paths:  {
			canonical: true
		}
	}
	prefs := pref.Preferences{ vroot: root, target: pref.host_target() }
	closure := v3_native_interface_closure(&a, &prefs, [], compiler, &inputs)
	assert closure.unassignable == '', closure.unassignable
	assert native_interface_manifest_input(&closure, canonical) != ''
	for input in closure.inputs['__v3_c_flags__'] {
		assert os.is_file(input), input
	}
	assert v3_native_interface_closure(&a, &prefs, [], 'tcc', &inputs).unassignable != ''
	os.write_file(header, '#define UNREVIEWED_NATIVE_STORAGE 1\n')!
	assert !v3_windows_native_interface(canonical, root)
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable != ''
	os.cp(original, header)!
	assert v3_windows_native_interface(canonical, root)
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable == ''
}

fn test_windows_runtime_interface_digests_match_repository() {
	for relative, _ in windows_native_interface_digests {
		path := os.real_path(os.join_path(@VEXEROOT, relative))
		assert v3_windows_native_interface(path, @VEXEROOT), relative
	}
}

fn assert_native_interface_environment_override(name string, a &flat.FlatAst, prefs &pref.Preferences, compiler string, inputs &cgen.CacheNativeInputs) {
	original := os.getenv_opt(name)
	defer {
		if value := original { os.setenv(name, value, true) } else { os.unsetenv(name) }
	}
	os.setenv(name, 'custom.h', true)
	assert v3_native_interface_closure(a, prefs, [], compiler, inputs).unassignable != '', name
}

fn test_native_interface_diagnostics_preserve_operands_when_removing_warning_suppression() {
	assert v3_native_interface_diagnostic_flags(['-w', '-include', '-w', '-I', '-w', '-D', '-w',
		'-Xclang', '-w', '-Xpreprocessor', '-w', '-Wno-date-time', '-Xclang=-w', '-Xclang',
		'-Wno-everything', '--no-warnings', '-Xclang', '--no-warnings', '-Xclang=--no-warnings']) == [
		'-include',
		'-w',
		'-I',
		'-w',
		'-D',
		'-w',
	]
}

fn test_tinycc_interface_contract_pin_rejects_bundle_edits() ! {
	assert v3_pinned_web_native_interfaces(@VEXEROOT)
	root := os.join_path(os.vtmp_dir(), 'pinned_interfaces_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	headers := os.join_path(root, 'thirdparty', 'mbedtls', 'include')
	os.mkdir_all(os.dir(headers))!
	os.cp_all(os.join_path(@VEXEROOT, 'thirdparty', 'mbedtls', 'include'), headers, false)!
	helper_dir := os.join_path(root, 'vlib', 'net', 'mbedtls')
	os.mkdir_all(helper_dir)!
	for name in ['mbedtls_helpers.h', 'mbedtls_threading.h'] {
		os.cp(os.join_path(@VEXEROOT, 'vlib', 'net', 'mbedtls', name), os.join_path(helper_dir, name))!
	}
	poll_header := os.join_path(root, 'vlib', 'os', 'fd_poll.h')
	os.mkdir_all(os.dir(poll_header))!
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'os', 'fd_poll.h'), poll_header)!
	cmdexec_header := os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h')
	os.mkdir_all(os.dir(cmdexec_header))!
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h'), cmdexec_header)!
	assert v3_pinned_web_native_interfaces(root)
	os.write_file(poll_header, 'modified')!
	assert !v3_pinned_web_native_interfaces(root)
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'os', 'fd_poll.h'), poll_header)!
	assert v3_pinned_web_native_interfaces(root)
	os.write_file(cmdexec_header, 'modified')!
	assert !v3_pinned_web_native_interfaces(root)
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h'), cmdexec_header)!
	assert v3_pinned_web_native_interfaces(root)
	added := os.join_path(headers, '.added.inc')
	os.write_file(added, '#define LATER __DATE__\n')!
	assert !v3_pinned_web_native_interfaces(root)
	os.rm(added)!
	assert v3_pinned_web_native_interfaces(root)
	os.write_file(os.join_path(helper_dir, 'mbedtls_helpers.h'), 'modified')!
	assert !v3_pinned_web_native_interfaces(root)
	os.rm(os.join_path(helper_dir, 'mbedtls_helpers.h'))!
	assert !v3_pinned_web_native_interfaces(root)
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'net', 'mbedtls', 'mbedtls_helpers.h'), os.join_path(helper_dir,
		'mbedtls_helpers.h'))!
	// The digests that a record in a cache directory keeps follow the edits too.
	cache_dir := os.join_path(root, 'digest_cache')
	mut digests := map[string]string{}
	assert v3_pinned_web_native_interfaces_digests_cached(root, mut digests, cache_dir)
	mut recorded := map[string]string{}
	assert v3_pinned_web_native_interfaces_digests_cached(root, mut recorded, cache_dir)
	assert recorded == digests
	header := os.join_path(headers, 'mbedtls', 'aes.h')
	original := os.read_file(header)!
	os.write_file(header, original + '\n#define LATER __DATE__\n')!
	assert !v3_pinned_web_native_interfaces_digests_cached(root, mut recorded, cache_dir)
	os.write_file(header, original)!
	assert v3_pinned_web_native_interfaces_digests_cached(root, mut recorded, cache_dir)
}

// A module cache manifest must reuse the compiler's native bundled TinyCC
// resource headers, including stddef.h reachable through sys/mman.h.
fn test_bundled_tinycc_native_manifest_uses_resource_headers() ! {
	$if windows {
		return
	}
	bundled := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(bundled) { return }
	assert v3_pinned_web_native_interfaces(@VEXEROOT)
	poll := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'os', 'fd_poll.h'))
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'os', 'fd.c.v'))
	a.add_val(.module_decl, 'os')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('<sys/mman.h>') })
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${poll}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'os': [poll]
		}
		native_paths:  {
			poll: true
		}
	}
	prefs := pref.Preferences{ vroot: @VEXEROOT, target: pref.host_target() }
	closure := v3_native_interface_closure(&a, &prefs, [], bundled, &inputs)
	assert closure.unassignable == '', closure.unassignable
	assert poll in closure.inputs['__v3_c_flags__']
	assert closure.inputs['__v3_c_flags__'].any(it.ends_with('/sys/mman.h'))
	$if macos {
		// macOS has no /usr/include: -M must use the same SDK as object builds.
		sdk := macos_sdk_root()
		if sdk != '' {
			sdk_mman := os.real_path(os.join_path(sdk, 'usr', 'include', 'sys', 'mman.h'))
			assert closure.inputs['__v3_c_flags__'].any(os.real_path(it) == sdk_mman), closure.inputs['__v3_c_flags__'].str()
		}
	}
}

fn test_compiler_native_interface_contract_covers_only_audited_headers() ! {
	assert v3_pinned_compiler_native_interfaces(@VEXEROOT)
	for relative, _ in v3_compiler_native_interfaces {
		assert v3_compiler_native_interface(os.real_path(os.join_path(@VEXEROOT, ...relative.split('/'))),
			@VEXEROOT), relative
	}
	assert !v3_compiler_native_interface(os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v', 'gen',
		'c', 'int128_helpers.h')), @VEXEROOT)
	root := os.join_path(os.real_path(os.vtmp_dir()), 'compiler_interfaces_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for relative, _ in v3_compiler_native_interfaces {
		target := os.join_path(root, ...relative.split('/'))
		os.mkdir_all(os.dir(target))!
		os.cp(os.join_path(@VEXEROOT, ...relative.split('/')), target)!
	}
	assert v3_pinned_compiler_native_interfaces(root)
	// A header from another tree is not part of the contract of this one.
	assert !v3_compiler_native_interface(os.real_path(os.join_path(root, 'vlib', 'v', 'pthread_helper.h')),
		@VEXEROOT)
	poll := os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h')
	os.write_file(poll, os.read_file(poll)! + '\n#define LATER __TIME__\n')!
	assert !v3_pinned_compiler_native_interfaces(root)
	os.rm(poll)!
	assert !v3_pinned_compiler_native_interfaces(root)
}

fn test_compiler_native_interfaces_keep_the_module_cache() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'compiler_interface_closure_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vlib', 'v', 'workers'))!
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'vlib', 'v', 'pthread_helper.h')
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'pthread_helper.h'), header)!
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'vlib', 'v', 'workers', 'thread_nix.c.v'))
	a.add_val(.module_decl, 'workers')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${header}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'workers': [os.real_path(header)]
		}
		native_paths:  {
			os.real_path(header): true
		}
	}
	prefs := pref.Preferences{ vroot: root, target: pref.host_target() }
	if compiler := native_interface_test_compiler() {
		closure := v3_native_interface_closure(&a, &prefs, [], compiler, &inputs)
		assert closure.unassignable == '', closure.unassignable
		assert native_interface_manifest_input(&closure, header) != ''
	}
	// TinyCC cannot diagnose date/time macros: an edited header keeps the fallback
	// before any native tool runs.
	os.write_file(header, os.read_file(header)! + '\n#define LATER __DATE__\n')!
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	assert v3_native_interface_closure(&a, &prefs, [], tcc, &inputs).unassignable != ''
}
