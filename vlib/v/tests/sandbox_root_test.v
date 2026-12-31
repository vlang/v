import os
import v.cmdexec

const sandbox_flag = '-sandbox-root:'

fn sandbox_test_run(args []string) os.Result {
	mut cmd := ['-no-retry-compilation', '-no-memory-limit', '-check']
	cmd << args
	return cmdexec.run_in_merged_with_env(@VEXE, cmd, '', {
		'VCOLORS': 'never'
	})
}

fn sandbox_test_write(path string, content string) {
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, content) or { panic(err) }
}

fn sandbox_assert_error(res os.Result, expected string, case_name string) {
	assert res.exit_code != 0, '${case_name}: expected failure, got success: ${res.output}'
	assert res.output.contains('sandbox violation'), '${case_name}: missing sandbox error: ${res.output}'
	assert res.output.contains(expected), '${case_name}: expected `${expected}` in: ${res.output}'
}

// test_sandbox_root_confines_imports_and_loads verifies that -sandbox-root
// confines module resolution, compile-time file loads and quoted C includes,
// while leaving compilation unrestricted when the flag is absent.
fn test_sandbox_root_confines_imports_and_loads() {
	base := os.join_path(os.vtmp_dir(), 'v_sandbox_root_${os.getpid()}')
	os.rmdir_all(base) or {}
	os.mkdir_all(base) or { panic(err) }
	defer {
		os.rmdir_all(base) or {}
	}
	sandbox := os.join_path(base, 'sandbox')
	outside := os.join_path(base, 'outside')
	vlib := os.join_path(@VEXEROOT, 'vlib')
	allowed_mod := os.join_path(sandbox, 'allowed')
	allowed_data := os.join_path(sandbox, 'data', 'hello.txt')
	outside_mod := os.join_path(outside, 'secret')
	outside_data := os.join_path(outside, 'secret.txt')
	outside_header := os.join_path(outside, 'secret.h')
	sandbox_test_write(os.join_path(allowed_mod, 'helper.v'), 'module allowed\n\npub fn answer() int {\n\treturn 42\n}\n')
	sandbox_test_write(allowed_data, 'allowed payload')
	sandbox_test_write(os.join_path(outside_mod, 'mod.v'), 'module secret\n')
	sandbox_test_write(outside_data, 'secret payload')
	sandbox_test_write(outside_header, '#define V_SANDBOX_SECRET 1\n')
	main_ok := os.join_path(sandbox, 'main.v')
	sandbox_test_write(main_ok, "import allowed\n\nfn main() {\n\tasset := \$embed_file('data/hello.txt')\n\tprintln('\${allowed.answer()}:\${asset.len}')\n}\n")
	main_symlink_import := os.join_path(sandbox, 'symlink_import.v')
	sandbox_test_write(main_symlink_import, 'import secret\n\nfn main() {}\n')
	main_traversal := os.join_path(sandbox, 'traversal.v')
	sandbox_test_write(main_traversal, "fn main() {\n\tasset := \$embed_file('../outside/secret.txt')\n\tprintln(asset.len)\n}\n")
	main_symlink_file := os.join_path(sandbox, 'symlink_file.v')
	sandbox_test_write(main_symlink_file, "fn main() {\n\tasset := \$embed_file('link_secret.txt')\n\tprintln(asset.len)\n}\n")
	main_include := os.join_path(sandbox, 'quoted_include.c.v')
	sandbox_test_write(main_include, '#include "link_secret.h"\n\nfn main() {}\n')
	main_include_traversal := os.join_path(sandbox, 'quoted_include_traversal.c.v')
	sandbox_test_write(main_include_traversal, '#include "../outside/secret.h"\n\nfn main() {}\n')
	// An allowed import and an allowed embedded file succeed under the sandbox.
	allowed := sandbox_test_run([sandbox_flag + sandbox, sandbox_flag + vlib, main_ok])
	assert allowed.exit_code == 0, 'allowed sandbox build failed: ${allowed.output}'
	// Without -sandbox-root, the same traversal load works (opt-in behavior).
	control := sandbox_test_run([main_traversal])
	assert control.exit_code == 0, 'unsandboxed control build failed: ${control.output}'
	// Directory traversal in an embedded file is rejected with the offending path.
	traversal := sandbox_test_run([sandbox_flag + sandbox, sandbox_flag + vlib, main_traversal])
	sandbox_assert_error(traversal, outside_data, 'embedded file traversal')
	// Quoted C includes cannot traverse outside the configured roots.
	include_traversal := sandbox_test_run([sandbox_flag + sandbox, sandbox_flag + vlib,
		main_include_traversal])
	sandbox_assert_error(include_traversal, outside_header, 'quoted include traversal')
	// -path pointing outside the roots is rejected before module resolution.
	path_escape := sandbox_test_run([
		sandbox_flag + sandbox,
		sandbox_flag + vlib,
		'-path',
		os.join_path(sandbox, '..', 'outside'),
		main_symlink_import,
	])
	sandbox_assert_error(path_escape, 'module search path', '-path escape')
	// Multiple roots permit a directory that any single root would confine.
	multi_root := sandbox_test_run([
		sandbox_flag + sandbox,
		sandbox_flag + outside,
		sandbox_flag + vlib,
		'-path',
		outside,
		main_symlink_import,
	])
	assert multi_root.exit_code == 0, 'multi-root build failed: ${multi_root.output}'
	// Symlink escapes are checked through os.real_path. Windows may refuse
	// unprivileged symlink creation, so those cases run only when creation works.
	dir_link := os.join_path(sandbox, 'secret')
	file_link := os.join_path(sandbox, 'link_secret.txt')
	header_link := os.join_path(sandbox, 'link_secret.h')
	mut symlinks_ok := true
	os.symlink(outside, dir_link) or { symlinks_ok = false }
	os.symlink(outside_data, file_link) or { symlinks_ok = false }
	os.symlink(outside_header, header_link) or { symlinks_ok = false }
	if !symlinks_ok {
		eprintln('note: symlink escape cases skipped because symlink creation is not permitted here')
	}
	if symlinks_ok {
		link_import := sandbox_test_run([sandbox_flag + sandbox, sandbox_flag + vlib,
			main_symlink_import])
		sandbox_assert_error(link_import, 'import directory', 'symlink directory import')
		assert link_import.output.contains(outside), 'symlink directory import did not name resolved target: ${link_import.output}'
		assert link_import.output.contains(sandbox), 'symlink directory import did not name root: ${link_import.output}'
		link_embed := sandbox_test_run([sandbox_flag + sandbox, sandbox_flag + vlib, main_symlink_file])
		sandbox_assert_error(link_embed, outside_data, 'symlink embedded file')
		link_include := sandbox_test_run([sandbox_flag + sandbox, sandbox_flag + vlib, main_include])
		sandbox_assert_error(link_include, outside_header, 'symlink quoted include')
		unsandboxed_link := sandbox_test_run([main_symlink_import])
		assert unsandboxed_link.exit_code == 0, 'unsandboxed symlink import failed: ${unsandboxed_link.output}'
	}
}
