import os

fn build_vapi_tool(root string) string {
	mut tool := os.join_path(root, 'vapi_tool')
	$if windows {
		tool += '.exe'
	}
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vapi.v')])
	assert build.exit_code == 0, build.output
	return tool
}

// test_vapi_iface_field_vs_method_is_breaking covers the field/method
// identity regression: `name string` and `name() string` share the
// `interface_field` AST node but differ in `op`, and changing one into the
// other must be reported as breaking instead of snapshotting identically.
fn test_vapi_iface_field_vs_method_is_breaking() {
	root := os.join_path(os.vtmp_dir(), 'vapi_p2_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	tool := build_vapi_tool(root)

	iface_dir := os.join_path(root, 'box')
	os.mkdir_all(iface_dir)!
	os.write_file(os.join_path(iface_dir, 'box.v'), 'module box\n\npub interface Box {\n\tname string\n}\n')!
	snap := os.exec([tool, 'snapshot', iface_dir])
	assert snap.exit_code == 0, snap.output
	assert snap.output.contains('"name"'), snap.output
	assert snap.output.contains('"is_field"'), snap.output
	base := os.join_path(root, 'box_base.json')
	os.write_file(base, snap.output)!
	same := os.exec([tool, 'check', '--baseline', base, iface_dir])
	assert same.exit_code == 0, same.output
	os.write_file(os.join_path(iface_dir, 'box.v'), 'module box\n\npub interface Box {\n\tname() string\n}\n')!
	msnap := os.exec([tool, 'snapshot', iface_dir])
	assert msnap.exit_code == 0, msnap.output
	assert msnap.output != snap.output, msnap.output
	mcheck := os.exec([tool, 'check', '--baseline', base, iface_dir])
	assert mcheck.exit_code == 1, mcheck.output
	assert mcheck.output.contains('changed from field to method'), mcheck.output
}

// test_vapi_platform_files_are_target_filtered covers the platform identity
// regression: same-named public declarations in `*_linux.c.v` and
// `*_windows.c.v` must not merge into one entry, so removing the
// implementation for the current target is reported as breaking.
fn test_vapi_platform_files_are_target_filtered() {
	root := os.join_path(os.vtmp_dir(), 'vapi_p3_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	tool := build_vapi_tool(root)

	mut host_suffix := 'linux'
	$if windows {
		host_suffix = 'windows'
	}
	$if macos {
		host_suffix = 'macos'
	}
	plat_dir := os.join_path(root, 'plat')
	os.mkdir_all(plat_dir)!
	os.write_file(os.join_path(plat_dir, 'plat.v'), 'module plat\n\npub fn plat_common() int {\n\treturn 1\n}\n')!
	os.write_file(os.join_path(plat_dir, 'plat_linux.c.v'), "module plat\n\npub fn plat_name() string {\n\treturn 'linux'\n}\n")!
	os.write_file(os.join_path(plat_dir, 'plat_windows.c.v'), "module plat\n\npub fn plat_name() string {\n\treturn 'windows'\n}\n")!
	os.write_file(os.join_path(plat_dir, 'plat_macos.c.v'), "module plat\n\npub fn plat_name() string {\n\treturn 'macos'\n}\n")!
	snap := os.exec([tool, 'snapshot', plat_dir])
	assert snap.exit_code == 0, snap.output
	assert snap.output.contains('"plat_name"'), snap.output
	base := os.join_path(root, 'plat_base.json')
	os.write_file(base, snap.output)!
	os.rm(os.join_path(plat_dir, 'plat_${host_suffix}.c.v'))!
	check := os.exec([tool, 'check', '--baseline', base, plat_dir])
	assert check.exit_code == 1, check.output
	assert check.output.contains('removed function `plat_name`'), check.output
}

// test_vapi_non_exhaustive_addition_is_breaking covers the exhaustiveness
// regression: adding `@[non_exhaustive]` to a public enum or sum type breaks
// external exhaustive matches, so it must be reported just like removal.
fn test_vapi_non_exhaustive_addition_is_breaking() {
	root := os.join_path(os.vtmp_dir(), 'vapi_p4_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	tool := build_vapi_tool(root)

	enum_dir := os.join_path(root, 'hue')
	os.mkdir_all(enum_dir)!
	os.write_file(os.join_path(enum_dir, 'hue.v'), 'module hue\n\npub enum Hue {\n\tred\n\tgreen\n}\n\npub type Shape = int | string\n')!
	snap := os.exec([tool, 'snapshot', enum_dir])
	assert snap.exit_code == 0, snap.output
	base := os.join_path(root, 'hue_base.json')
	os.write_file(base, snap.output)!
	same := os.exec([tool, 'check', '--baseline', base, enum_dir])
	assert same.exit_code == 0, same.output
	os.write_file(os.join_path(enum_dir, 'hue.v'), 'module hue\n\n@[non_exhaustive]\npub enum Hue {\n\tred\n\tgreen\n}\n\n@[non_exhaustive]\npub type Shape = int | string\n')!
	added := os.exec([tool, 'check', '--baseline', base, enum_dir])
	assert added.exit_code == 1, added.output
	assert added.output.contains('enum `Hue` became non-exhaustive'), added.output
	assert added.output.contains('sum type `Shape` became non-exhaustive'), added.output
	// Removal stays breaking as well: an open type becoming closed breaks
	// external matches that relied on the `else` branch being optional.
	open_base := os.join_path(root, 'hue_open_base.json')
	open_snap := os.exec([tool, 'snapshot', enum_dir])
	assert open_snap.exit_code == 0, open_snap.output
	os.write_file(open_base, open_snap.output)!
	os.write_file(os.join_path(enum_dir, 'hue.v'), 'module hue\n\npub enum Hue {\n\tred\n\tgreen\n}\n\npub type Shape = int | string\n')!
	closed := os.exec([tool, 'check', '--baseline', open_base, enum_dir])
	assert closed.exit_code == 1, closed.output
	assert closed.output.contains('enum `Hue` became exhaustive'), closed.output
	assert closed.output.contains('sum type `Shape` became exhaustive'), closed.output
}

// test_vapi_module_isolation_and_iface_mutability covers two regressions:
// snapshots must not merge sibling submodules into the parent module, and
// interface method mutability must be recorded and diffed.
fn test_vapi_module_isolation_and_iface_mutability() {
	root := os.join_path(os.vtmp_dir(), 'vapi_p1_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	tool := build_vapi_tool(root)

	// A submodule `child` declares its own `hello`; the parent snapshot must
	// stay `collision` with a single `hello`, so removing the parent's `hello`
	// is reported as breaking instead of silently matching the child's.
	mod_dir := os.join_path(root, 'collision')
	os.mkdir_all(os.join_path(mod_dir, 'child'))!
	os.write_file(os.join_path(mod_dir, 'collision.v'), 'module collision\n\npub fn hello() int {\n\treturn 1\n}\n')!
	os.write_file(os.join_path(mod_dir, 'child', 'child.v'), 'module child\n\npub fn hello() int {\n\treturn 2\n}\n')!
	snap := os.exec([tool, 'snapshot', mod_dir])
	assert snap.exit_code == 0, snap.output
	assert snap.output.contains('"collision"'), snap.output
	assert snap.output.count('"hello"') == 1, snap.output
	base := os.join_path(root, 'base.json')
	os.write_file(base, snap.output)!
	os.write_file(os.join_path(mod_dir, 'collision.v'), 'module collision\n')!
	check := os.exec([tool, 'check', '--baseline', base, mod_dir])
	assert check.exit_code == 1, check.output
	assert check.output.contains('removed function `hello`'), check.output

	// Adding `mut:` to an interface method changes the snapshot and must be
	// reported as a breaking mutability change.
	iface_dir := os.join_path(root, 'iface')
	os.mkdir_all(iface_dir)!
	os.write_file(os.join_path(iface_dir, 'iface.v'), 'module iface\n\npub interface Speaker {\n\tspeak() string\n}\n')!
	isnap := os.exec([tool, 'snapshot', iface_dir])
	assert isnap.exit_code == 0, isnap.output
	assert isnap.output.contains('"speak"'), isnap.output
	ibase := os.join_path(root, 'iface_base.json')
	os.write_file(ibase, isnap.output)!
	same := os.exec([tool, 'check', '--baseline', ibase, iface_dir])
	assert same.exit_code == 0, same.output
	os.write_file(os.join_path(iface_dir, 'iface.v'), 'module iface\n\npub interface Speaker {\nmut:\n\tspeak() string\n}\n')!
	msnap := os.exec([tool, 'snapshot', iface_dir])
	assert msnap.exit_code == 0, msnap.output
	assert msnap.output != isnap.output, msnap.output
	mcheck := os.exec([tool, 'check', '--baseline', ibase, iface_dir])
	assert mcheck.exit_code == 1, mcheck.output
	assert mcheck.output.contains('mutability changed'), mcheck.output
}

// test_vapi_required_field_transitions_are_breaking covers both ways a public
// field can become required: an existing field gaining `@[required]`, and a new
// required field. Both break a client that constructs the struct, while the
// snapshot records the attribute either way.
fn test_vapi_required_field_transitions_are_breaking() {
	root := os.join_path(os.vtmp_dir(), 'vapi_p6_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	tool := build_vapi_tool(root)

	mod_dir := os.join_path(root, 'cfg')
	os.mkdir_all(mod_dir)!
	cfg_file := os.join_path(mod_dir, 'cfg.v')
	client := os.join_path(root, 'client.v')
	os.write_file(client, 'import cfg\n\nfn main() {\n\t_ = cfg.Config{}\n}\n')!

	os.write_file(cfg_file, 'module cfg\n\npub struct Config {\npub:\n\tname string\n}\n')!
	snap := os.exec([tool, 'snapshot', mod_dir])
	assert snap.exit_code == 0, snap.output
	base := os.join_path(root, 'base.json')
	os.write_file(base, snap.output)!
	before := os.exec([@VEXE, '-check', client])
	assert before.exit_code == 0, before.output

	mut required_snapshot := ''
	for attr in ['required', 'required()'] {
		// An existing field becomes required.
		os.write_file(cfg_file, 'module cfg\n\npub struct Config {\npub:\n\tname string @[${attr}]\n}\n')!
		gained := os.exec([tool, 'check', '--baseline', base, mod_dir])
		assert gained.exit_code == 1, gained.output
		assert gained.output.contains('field `name` became required'), gained.output
		after := os.exec([@VEXE, '-check', client])
		assert after.exit_code != 0, after.output

		// A new field is required from the start.
		os.write_file(cfg_file, 'module cfg\n\npub struct Config {\npub:\n\tname string\n\textra string @[${attr}]\n}\n')!
		added := os.exec([tool, 'check', '--baseline', base, mod_dir])
		assert added.exit_code == 1, added.output
		assert added.output.contains('required field `extra` added'), added.output
		added_client := os.exec([@VEXE, '-check', client])
		assert added_client.exit_code != 0, added_client.output
		snapshot := os.exec([tool, 'snapshot', mod_dir])
		assert snapshot.exit_code == 0, snapshot.output
		if attr == 'required' {
			required_snapshot = snapshot.output
		} else {
			assert snapshot.output == required_snapshot, snapshot.output
		}
	}
}
