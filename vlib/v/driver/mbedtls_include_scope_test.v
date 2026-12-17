module driver

import os
import v.pref

fn test_mbedtls_vendored_include_path_matches_only_the_vendored_tree() {
	sep := os.path_separator
	vroot := ['C:', 'repo'].join(sep)
	vendored_include := os.join_path(vroot, 'thirdparty', 'mbedtls', 'include')
	assert mbedtls_vendored_include_path(vendored_include, vroot)
	assert mbedtls_vendored_include_path('C:/repo/thirdparty/mbedtls/library', 'C:/repo')
	assert mbedtls_vendored_include_path(os.join_path(vroot, 'thirdparty', 'mbedtls'),
		vroot)
	// Joined flag forms still match the vendored tree.
	assert mbedtls_vendored_include_path('-I' + vendored_include, vroot)
	assert mbedtls_vendored_include_path('-isystem' + vendored_include, vroot)
	// An app-owned tree with the same suffix is user code and must be kept.
	app_tree := os.join_path('project', 'thirdparty', 'mbedtls', 'include')
	assert !mbedtls_vendored_include_path(app_tree, vroot)
	assert !mbedtls_vendored_include_path('-I' + app_tree, vroot)
	assert !mbedtls_vendored_include_path(os.join_path('project', 'sysinclude', 'mbedtls'),
		vroot)
	assert !mbedtls_vendored_include_path('/usr/include', vroot)
	assert !mbedtls_vendored_include_path('', vroot)
	assert !mbedtls_vendored_include_path(vendored_include, '')
}

fn test_without_mbedtls_vendored_include_dirs_keeps_user_flags() {
	sep := os.path_separator
	vroot := ['C:', 'repo'].join(sep)
	vendored := os.join_path(vroot, 'thirdparty', 'mbedtls', 'include')
	vendored_lib := os.join_path(vroot, 'thirdparty', 'mbedtls', 'library')
	user_dir := os.join_path('project', 'sysinclude')
	app_tree := os.join_path('project', 'thirdparty', 'mbedtls', 'include')
	// net.mbedtls and crypto.ecdsa publish their dirs in joined form; only those
	// are dropped. The program's own `-I <dir>` is kept, even for the vendored
	// tree: that is how user C opts in to the vendored headers.
	flags := ['-I' + vendored, '-I', vendored, '-I', user_dir, '-I' + vendored_lib, '-D', 'X=1',
		'-I', app_tree, '-I' + app_tree, '-isystem' + app_tree, '-Xclang', '-I' + vendored,
		user_dir + '.c']
	filtered := without_mbedtls_vendored_include_dirs(flags, vroot)
	assert filtered == ['-I', vendored, '-I', user_dir, '-D', 'X=1', '-I', app_tree, '-I' + app_tree,
		'-isystem' + app_tree, '-Xclang', '-I' + vendored, user_dir + '.c'], filtered.str()
	assert without_mbedtls_vendored_include_dirs([]string{}, vroot) == []
}

// The vendored dirs must stay marked at their source: if a module spelled
// them as `-I <dir>`, they would be deduplicated with (and indistinguishable
// from) a program's explicit opt-in, and user C would see them again.
fn test_mbedtls_modules_publish_joined_vendored_include_dirs() {
	for file in ['vlib/net/mbedtls/mbedtls.c.v', 'vlib/crypto/ecdsa/ecdsa_notd_use_openssl.c.v'] {
		source := os.read_file(os.join_path(@VEXEROOT, file)) or { panic(err) }
		mut joined := 0
		for line in source.split_into_lines() {
			text := line.trim_space()
			if !text.starts_with('#flag') || !text.contains('thirdparty/mbedtls') {
				continue
			}
			assert !text.contains('-I @VEXEROOT/thirdparty/mbedtls'), '${file}: ${text}'
			if text.contains('-I@VEXEROOT/thirdparty/mbedtls/') {
				joined++
			}
		}
		assert joined == 5, file
	}
}

// A link plan written by the pre-#32422 policy (v5, bare C sources passed
// through under the full flags) must not be reused after the upgrade to
// user-plan objects (v9): the cached plan path changed and the old format
// no longer validates, so a warmed cache is recomputed instead of linking
// stale objects.
fn test_link_plan_rejects_pre_user_plan_format() {
	root := os.join_path(os.vtmp_dir(), 'v link plan upgrade ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	object := os.join_path(root, 'real.o')
	os.write_file(object, 'object')!
	stale := os.join_path(root, 'stale.manifest')
	os.write_file(stale, 'format=v3-c-link-plan-v5\nrequests=1\ndirect_objects=1\ndependency_files=0\nflag=${object}\nobject=${object}\ncomplete=1\n')!
	mut stats := CObjectCacheStats{}
	assert valid_c_link_plan(stale, mut stats) == none
}

// The native compilation policy (which search dirs user C sees) is part of
// the link plan identity: the same flags with and without the vendored
// Mbed TLS dirs must resolve to different plan files.
fn test_link_plan_path_covers_user_flag_plan() {
	target := pref.host_target()
	compiler := 'v_mbedtls_plan_probe_compiler'
	mut stats := CObjectCacheStats{
		compiler_versions: {
			compiler: 'fixture compiler identity'
		}
	}
	flags := ['-I' + os.join_path(@VEXEROOT, 'thirdparty', 'mbedtls', 'include'), 'user.c']
	full := CObjectFlagPlan{
		primary_compiler: compiler
		common_flags:     c_object_compile_support_flags(flags)
	}
	user := CObjectFlagPlan{
		primary_compiler: compiler
		common_flags:     without_mbedtls_vendored_include_dirs(c_object_compile_support_flags(flags),
			@VEXEROOT)
	}
	assert full.common_flags != user.common_flags
	first := c_link_plan_path(root_for_link_plan(), flags, &full, &full, '', '', false,
		'', [], target, compiler, false, mut stats)
	second := c_link_plan_path(root_for_link_plan(), flags, &full, &user, '', '', false,
		'', [], target, compiler, false, mut stats)
	assert first != second, '${first} vs ${second}'
}

fn root_for_link_plan() string {
	return os.join_path(os.vtmp_dir(), 'v3_thirdparty_objs')
}

// In-tree programs whose own C sources (`#flag @DIR/file.c`) include V's
// vendored Mbed TLS/PSA headers must opt in explicitly: the vendored dirs
// that net.mbedtls publishes no longer reach user C. native_tls.c.v (the
// vlibc native TLS probe) failed with `'mbedtls/version.h' file not found`
// before it added the opt-in.
fn test_in_tree_user_c_including_vendored_mbedtls_opts_in() {
	vroot := @VEXEROOT
	opt_in := '#flag -I @VEXEROOT/thirdparty/mbedtls/include'
	mut checked := 0
	for dir in ['vlib', 'examples', 'cmd'] {
		for vfile in os.walk_ext(os.join_path(vroot, dir), '.v') {
			if vfile.contains('${os.path_separator}thirdparty${os.path_separator}') {
				continue
			}
			content := os.read_file(vfile) or { continue }
			if !content.contains('#flag @DIR/') {
				continue
			}
			for line in content.split_into_lines() {
				trimmed := line.trim_space()
				if !trimmed.starts_with('#flag @DIR/') {
					continue
				}
				rel := trimmed.all_after('#flag @DIR/').trim_space()
				if !(rel.ends_with('.c') || rel.ends_with('.cpp') || rel.ends_with('.m')
					|| rel.ends_with('.mm')) {
					continue
				}
				csrc := os.read_file(os.join_path(os.dir(vfile), rel)) or { continue }
				if !csrc.contains('<mbedtls/') && !csrc.contains('<psa/')
					&& !csrc.contains('"mbedtls/') && !csrc.contains('"psa/') {
					continue
				}
				checked++
				assert content.contains(opt_in), '${vfile}: ${rel} includes vendored Mbed TLS headers without `${opt_in}`'
			}
		}
	}
	assert checked > 0
}
