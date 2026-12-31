import os

const tool_dir = os.join_path(os.vtmp_dir(), 'vapi_tool_${os.getpid()}')
const tool = os.join_path(tool_dir, 'vapi' + $if windows { '.exe' } $else { '' })

fn testsuite_begin() {
	os.mkdir_all(tool_dir)!
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vapi.v')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(tool_dir) or {}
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

	host_suffix := os.user_os()
	plat_dir := os.join_path(root, 'plat')
	os.mkdir_all(plat_dir)!
	os.write_file(os.join_path(plat_dir, 'plat.v'), 'module plat\n\npub fn plat_common() int {\n\treturn 1\n}\n')!
	other_suffix := if host_suffix == 'windows' { 'linux' } else { 'windows' }
	for suffix in [host_suffix, other_suffix] {
		os.write_file(os.join_path(plat_dir, 'plat_${suffix}.c.v'), "module plat\n\npub fn plat_name() string {\n\treturn '${suffix}'\n}\n")!
	}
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

// test_vapi_struct_and_fn_attr_changes covers breaking and non-breaking
// struct, function, and method attribute transitions.
fn test_vapi_struct_and_fn_attr_changes() {
	root := os.join_path(os.vtmp_dir(), 'vapi_attrs_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}

	mod_dir := os.join_path(root, 'attrs')
	os.mkdir_all(mod_dir)!
	src := os.join_path(mod_dir, 'attrs.v')
	base := os.join_path(root, 'base.json')

	// Baseline declarations with attributes that will be toggled.
	os.write_file(src, "module attrs

@[params]
pub struct Options {
pub:
	timeout int
}

pub struct Plain {
pub:
	x int
}

@[noinit]
pub struct Locked {
pub:
	x int
}

@[nocopy]
pub struct Pinned {
pub:
	x int
}

@[heap]
pub struct Box {
pub:
	x int
}

@[attribute]
pub struct Tag {
pub:
	x int
}

@[packed]
pub struct Packed {
pub:
	a u8
	b u32
}

@[aligned: 8]
pub struct Aligned {
pub:
	x int
}

pub fn run(o Options) int {
	return o.timeout
}

pub fn (p Plain) step() int {
	return p.x
}

@[unsafe]
pub fn raw() int {
	return 1
}

@[noreturn]
pub fn die() {
	panic('bye')
}

pub fn helper() int {
	return 2
}

@[callconv: 'stdcall']
pub fn cb() int {
	return 3
}

pub fn cc_default() int {
	return 4
}
")!
	snap := os.exec([tool, 'snapshot', mod_dir])
	assert snap.exit_code == 0, snap.output
	os.write_file(base, snap.output)!

	// Verify callers compile against the baseline.
	client := os.join_path(root, 'client.v')
	os.write_file(client, 'import attrs

fn diverge() int {
	attrs.die()
}

fn main() {
	_ = attrs.run()
	p := attrs.Plain{}
	q := p
	_ = q
	_ = diverge
}
')!
	before := os.exec([@VEXE, '-check', client])
	assert before.exit_code == 0, before.output

	// Non-breaking transitions: relaxing constraints, warnings, optimization
	// hints, and equivalent attribute spellings must not be flagged.
	os.write_file(src, "module attrs

@[params]
pub struct Options {
pub:
	timeout int
}

@[heap; minify; params]
pub struct Plain {
pub:
	x int
}

pub struct Locked {
pub:
	x int
}

pub struct Pinned {
pub:
	x int
}

@[heap]
pub struct Box {
pub:
	x int
}

@[attribute]
pub struct Tag {
pub:
	x int
}

@[_packed]
pub struct Packed {
pub:
	a u8
	b u32
}

@[aligned: 8]
pub struct Aligned {
pub:
	x int
}

@[deprecated: 'use run_v2'; deprecated_after: '2027-01-01'; inline; keep_args_alive; manualfree; must_use]
pub fn run(o Options) int {
	return o.timeout
}

@[noinline; live; console]
pub fn (p Plain) step() int {
	return p.x
}

pub fn raw() int {
	return 1
}

@[noreturn]
pub fn die() {
	panic('bye')
}

@[noreturn]
pub fn helper() int {
	panic('halt')
}

@[callconv: stdcall]
pub fn cb() int {
	return 3
}

@[callconv: 'cdecl']
pub fn cc_default() int {
	return 4
}
")!
	ok_check := os.exec([tool, 'check', '--baseline', base, mod_dir])
	assert ok_check.exit_code == 0, ok_check.output

	// Breaking transitions across structs, functions, and methods.
	os.write_file(src, "module attrs

pub struct Options {
pub:
	timeout int
}

@[attribute; nocopy; noinit; packed]
pub struct Plain {
pub:
	x int
}

@[noinit]
pub struct Locked {
pub:
	x int
}

@[nocopy]
pub struct Pinned {
pub:
	x int
}

pub struct Box {
pub:
	x int
}

pub struct Tag {
pub:
	x int
}

pub struct Packed {
pub:
	a u8
	b u32
}

@[aligned: 16]
pub struct Aligned {
pub:
	x int
}

@[unsafe]
pub fn run(o Options) int {
	return o.timeout
}

@[unsafe]
pub fn (p Plain) step() int {
	return p.x
}

@[unsafe]
pub fn raw() int {
	return 1
}

pub fn die() {
	panic('bye')
}

pub fn helper() int {
	return 2
}

@[callconv: 'fastcall']
pub fn cb() int {
	return 3
}

pub fn cc_default() int {
	return 4
}
")!
	bad_check := os.exec([tool, 'check', '--baseline', base, mod_dir])
	assert bad_check.exit_code == 1, bad_check.output
	expected := [
		'struct `Options` lost `params` attribute',
		'struct `Plain` became `noinit`',
		'struct `Plain` became `nocopy`',
		'struct `Plain` became `attribute` schema',
		'struct `Plain` became `packed`',
		'struct `Box` lost `heap` attribute',
		'struct `Tag` lost `attribute` schema',
		'struct `Packed` lost `packed` attribute',
		'struct `Aligned` alignment changed `8` -> `16`',
		'function `run` became unsafe',
		'function `Plain.step` became unsafe',
		'function `die` lost `noreturn` attribute',
		'function `cb` callconv changed `stdcall` -> `fastcall`',
	]
	for msg in expected {
		assert bad_check.output.contains(msg), 'missing `${msg}` in:\n${bad_check.output}'
	}

	// Confirm the compiler rejects callers broken by the core transitions.
	for snippet in [
		'import attrs\nfn main() {\n\t_ = attrs.run()\n}\n',
		'import attrs\nfn main() {\n\t_ = attrs.Plain{}\n}\n',
		'import attrs\nfn f() int {\n\tattrs.die()\n}\nfn main() {\n\t_ = f\n}\n',
	] {
		os.write_file(client, snippet)!
		after := os.exec([@VEXE, '-check', client])
		assert after.exit_code != 0, 'expected error for:\n${snippet}\ngot:\n${after.output}'
	}

	// Also cover aligned added/removed (including bare @[aligned]) and callconv added/removed.
	os.write_file(src, "module attrs

@[params]
pub struct Options {
pub:
	timeout int
}

@[aligned]
pub struct Plain {
pub:
	x int
}

@[noinit]
pub struct Locked {
pub:
	x int
}

@[nocopy]
pub struct Pinned {
pub:
	x int
}

@[heap]
pub struct Box {
pub:
	x int
}

@[attribute]
pub struct Tag {
pub:
	x int
}

@[packed]
pub struct Packed {
pub:
	a u8
	b u32
}

pub struct Aligned {
pub:
	x int
}

pub fn run(o Options) int {
	return o.timeout
}

pub fn (p Plain) step() int {
	return p.x
}

@[unsafe]
pub fn raw() int {
	return 1
}

@[noreturn]
pub fn die() {
	panic('bye')
}

pub fn helper() int {
	return 2
}

pub fn cb() int {
	return 3
}

@[callconv: 'stdcall']
pub fn cc_default() int {
	return 4
}
")!
	layout_check := os.exec([tool, 'check', '--baseline', base, mod_dir])
	assert layout_check.exit_code == 1, layout_check.output
	for msg in [
		'struct `Plain` alignment changed `none` -> `default`',
		'struct `Aligned` alignment changed `8` -> `none`',
		'function `cb` callconv changed `stdcall` -> `cdecl`',
		'function `cc_default` callconv changed `cdecl` -> `stdcall`',
	] {
		assert layout_check.output.contains(msg), 'missing `${msg}` in:\n${layout_check.output}'
	}

	// Cover @[attribute: '<target>'] schemas and @[_pack: N] transitions.
	schema_base := os.join_path(root, 'schema_base.json')
	os.write_file(src, "module attrs

pub struct PlainSchema {
pub:
	x int
}

@[attribute]
pub struct AnySchema {
pub:
	x int
}

@[attribute: 'fn']
pub struct FnSchema {
pub:
	x int
}

@[packed]
pub struct PackOne {
pub:
	a u8
	b u32
}

@[_pack: 1]
pub struct PackOneAlt {
pub:
	a u8
	b u32
}

@[_pack: 2]
pub struct PackTwo {
pub:
	a u8
	b u32
}

pub struct Unpacked {
pub:
	a u8
	b u32
}
")!
	ssnap := os.exec([tool, 'snapshot', mod_dir])
	assert ssnap.exit_code == 0, ssnap.output
	os.write_file(schema_base, ssnap.output)!

	// Non-breaking: @[attribute: 'fn'] -> @[attribute] and @[packed] <-> @[_pack: 1].
	os.write_file(src, 'module attrs

pub struct PlainSchema {
pub:
	x int
}

@[attribute]
pub struct AnySchema {
pub:
	x int
}

@[attribute]
pub struct FnSchema {
pub:
	x int
}

@[_pack: 1]
pub struct PackOne {
pub:
	a u8
	b u32
}

@[packed]
pub struct PackOneAlt {
pub:
	a u8
	b u32
}

@[_pack: 2]
pub struct PackTwo {
pub:
	a u8
	b u32
}

pub struct Unpacked {
pub:
	a u8
	b u32
}
')!
	schema_ok := os.exec([tool, 'check', '--baseline', schema_base, mod_dir])
	assert schema_ok.exit_code == 0, schema_ok.output

	// Breaking: target restriction/changes, schema add/remove with target, and _pack add/remove/change.
	os.write_file(src, "module attrs

@[attribute: 'fn']
pub struct PlainSchema {
pub:
	x int
}

@[attribute: 'fn']
pub struct AnySchema {
pub:
	x int
}

@[attribute: 'struct']
pub struct FnSchema {
pub:
	x int
}

@[_pack: 2]
pub struct PackOne {
pub:
	a u8
	b u32
}

@[_pack: 2]
pub struct PackOneAlt {
pub:
	a u8
	b u32
}

pub struct PackTwo {
pub:
	a u8
	b u32
}

@[_pack: 2]
pub struct Unpacked {
pub:
	a u8
	b u32
}
")!
	schema_bad := os.exec([tool, 'check', '--baseline', schema_base, mod_dir])
	assert schema_bad.exit_code == 1, schema_bad.output
	schema_expected := [
		'struct `PlainSchema` became `attribute` schema',
		'struct `AnySchema` attribute schema target changed `any` -> `fn`',
		'struct `FnSchema` attribute schema target changed `fn` -> `struct`',
		'struct `PackOne` pack changed `1` -> `2`',
		'struct `PackOneAlt` pack changed `1` -> `2`',
		'struct `PackTwo` pack changed `2` -> `none`',
		'struct `Unpacked` pack changed `none` -> `2`',
	]
	for msg in schema_expected {
		assert schema_bad.output.contains(msg), 'missing `${msg}` in:\n${schema_bad.output}'
	}
	assert schema_bad.output.contains('v api: ${schema_expected.len} breaking change(s)'), schema_bad.output

	// Removing @[attribute: 'fn'] must also report lost attribute schema.
	os.write_file(src, 'module attrs

pub struct PlainSchema {
pub:
	x int
}

@[attribute]
pub struct AnySchema {
pub:
	x int
}

pub struct FnSchema {
pub:
	x int
}

@[packed]
pub struct PackOne {
pub:
	a u8
	b u32
}

@[_pack: 1]
pub struct PackOneAlt {
pub:
	a u8
	b u32
}

@[_pack: 2]
pub struct PackTwo {
pub:
	a u8
	b u32
}

pub struct Unpacked {
pub:
	a u8
	b u32
}
')!
	schema_rm := os.exec([tool, 'check', '--baseline', schema_base, mod_dir])
	assert schema_rm.exit_code == 1, schema_rm.output
	assert schema_rm.output.contains('struct `FnSchema` lost `attribute` schema'), schema_rm.output
	assert schema_rm.output.contains('v api: 1 breaking change(s)'), schema_rm.output
}
