import os
import v.tempname

// A dotted import binds its last segment in the importing file, so `import
// x.bench` makes `bench` mean `x.bench` there. When the same file also reaches
// the real `bench` module under another name, a type annotation the checker
// recorded as `bench.Thing` used to be alias-expanded a second time on its way
// to C and landed on the same-named struct in `x.bench`.

fn alias_shadow_build_and_run(name string, files map[string]string, input string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'v3_alias_shadow_${name}_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	for path, content in files {
		full := os.join_path(root, path)
		os.mkdir_all(os.dir(full)) or { panic(err) }
		os.write_file(full, content) or { panic(err) }
	}
	path := os.join_path(root, input)
	exe := os.join_path(root, 'prog')
	compile := os.exec([@VEXE, '-nocache', path, '-b', 'c', '-o', exe])
	if compile.exit_code != 0 {
		return compile
	}
	return os.exec([exe])
}

fn test_a_shadowed_module_keeps_its_own_type() {
	res := alias_shadow_build_and_run('short', {
		'bench/bench.v':   'module bench\n\npub struct Thing {\npub mut:\n\tn int\n}\n\npub fn start() Thing {\n\treturn Thing{\n\t\tn: 1\n\t}\n}\n'
		'x/bench/bench.v': 'module bench\n\npub struct Thing {\npub mut:\n\tm int\n}\n'
		'main.v':          'module main\n\nimport x.bench\nimport bench as jj\n\nfn main() {\n\tb := jj.start()\n\tprintln(b.n)\n}\n'
	}, 'main.v')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '1', res.output
}

// A pointer annotation carries a wrapper, so the module check has to look at the
// bare leaf: `&bench.Thing` otherwise yields the alias `&bench` and a
// whole-wrapper lookup, neither of which is registered, and the pointer keeps
// being rebased onto the shadowing module.
fn test_a_shadowed_module_keeps_its_own_type_through_a_pointer() {
	res := alias_shadow_build_and_run('ptr', {
		'bench/bench.v':   'module bench\n\npub struct Thing {\npub mut:\n\tn int\n}\n\npub fn start() &Thing {\n\treturn &Thing{\n\t\tn: 5\n\t}\n}\n'
		'x/bench/bench.v': 'module bench\n\npub struct Thing {\npub mut:\n\tm int\n}\n'
		'main.v':          'module main\n\nimport x.bench\nimport bench as jj\n\nfn main() {\n\tb := jj.start()\n\tprintln(b.n)\n}\n'
	}, 'main.v')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '5', res.output
}

// The module that owns the canonical annotation need not be imported by the
// current file. A public signature can carry it across a transitive dependency.
fn test_a_transitive_shadowed_module_keeps_its_own_type() {
	res := alias_shadow_build_and_run('transitive', {
		'bench/bench.v':   'module bench\n\npub struct Thing {\npub mut:\n\tn int\n}\n'
		'bridge/bridge.v': 'module bridge\n\nimport bench\n\npub fn start() bench.Thing {\n\treturn bench.Thing{\n\t\tn: 17\n\t}\n}\n'
		'x/bench/bench.v': 'module bench\n\npub struct Thing {\npub mut:\n\tm int\n}\n'
		'main.v':          'module main\n\nimport bridge\nimport x.bench\n\nfn main() {\n\tb := bridge.start()\n\tprintln(b.n)\n\tprintln(bench.Thing{\n\t\tm: 3\n\t}.m)\n}\n'
	}, 'main.v')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split('\n').map(it.trim_space()) == ['17', '3'], res.output
}

fn test_a_shadowed_module_keeps_its_declared_alias() {
	res := alias_shadow_build_and_run('declared_alias', {
		'bench/bench.v':   'module bench\n\npub struct Thing {\npub mut:\n\tn int\n}\n\npub type Alias = Thing\n\npub fn start() Alias {\n\treturn Alias(Thing{\n\t\tn: 23\n\t})\n}\n'
		'x/bench/bench.v': 'module bench\n\npub struct Thing {\npub mut:\n\tm int\n}\n\npub type Alias = Thing\n'
		'main.v':          'module main\n\nimport x.bench\nimport bench as jj\n\nfn main() {\n\tb := jj.start()\n\tprintln(b.n)\n}\n'
	}, 'main.v')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '23', res.output
}

fn test_shadowed_imports() {
	res := alias_shadow_build_and_run('shadowed_imports', {
		'foo/bar/bar.v':   'module bar\n\npub struct Thing {\npub mut:\n\tn int\n}\n\npub fn start() Thing {\n\treturn Thing{\n\t\tn: 42\n\t}\n}\n'
		'x/foo/foo.v':     'module foo\n\npub fn ping() int {\n\treturn 0\n}\n'
		'x/foo/bar/bar.v': 'module bar\n\npub struct Thing {\npub mut:\n\tm int\n}\n'
		'foo/foo.v':       'module foo\n\npub struct Box[T] {\npub mut:\n\tvalue T\n}\n\npub fn start() Box[int] {\n\treturn Box[int]{\n\t\tvalue: 31\n\t}\n}\n'
		'foo/casts.v':     'module foo\n\npub type Value = int\n'
		'x/foo/casts.v':   'module foo\n\npub type Value = u8\n'
		'x/foo/generic.v': 'module foo\n\npub struct Box[T] {\npub mut:\n\tother T\n}\n'
		// The canonical name can live in a nested module, so the check has to compare
		// whole module paths: with `import x.foo` the first segment alone (`foo`) never
		// matches the real module `foo.bar`, and `foo.bar.Thing` would be rebased onto
		// `x.foo` and resolve to `x.foo.bar.Thing`.
		'nested.v':        'module main\n\nimport x.foo\nimport x.foo.bar\nimport foo.bar as jj\n\nfn check_nested() {\n\tb := jj.start()\n\tprintln(b.n)\n\tc := bar.Thing{\n\t\tm: 7\n\t}\n\tprintln(c.m)\n\tprintln(foo.ping())\n}\n'
		// A cast's checker sidecar records the canonical target even though its
		// `node.value` still has the import spelling used in source.
		'source_cast.v':   'module main\n\nimport x.foo\nimport foo as jj\n\nfn check_source_cast() {\n\t_ = jj.Value(1)\n\tmut value := foo.Value(200)\n\tvalue += foo.Value(100)\n\tprintln(value)\n}\n'
		// Generic checker annotations retain the canonical module on their base and
		// arguments. Re-entering the source parser for `foo.Box[int]` would otherwise
		// bind `foo` to the colliding `x.foo` import.
		'generic.v':       'module main\n\nimport x.foo\nimport foo as jj\n\nfn check_generic() {\n\tb := jj.start()\n\tprintln(b.value)\n}\n'
		'main.v':          'module main\n\nfn main() {\n\tcheck_nested()\n\tcheck_source_cast()\n\tcheck_generic()\n}\n'
	}, '.')
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split('\n').map(it.trim_space()) == ['42', '7', '0', '44', '31'], res.output
}

fn module_fn_collision_write_project(root string) string {
	os.mkdir_all(os.join_path(root, 'collisionmod')) or { panic(err) }
	os.mkdir_all(os.join_path(root, 'localmod')) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'module_fn_collision' }\n") or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'collisionmod/collisionmod.v'), 'module collisionmod

struct Node[T] {
	value T
}

pub struct Holder[T] {
	node &Node[T]
}

fn new_map_data[T](value T) &Node[T] {
	return &Node[T]{
		value: value
	}
}

pub fn make[T](value T) Holder[T] {
	return Holder[T]{
		node: new_map_data(value)
	}
}

pub fn value[T](holder Holder[T]) T {
	return holder.node.value
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'localmod/localmod.v'), 'module localmod

fn helper() int {
	return 41
}

pub fn use_helper() int {
	return helper() + 1
}

pub fn run(command string, args []string) string {
	return command + args.join("")
}

struct Item {
	value string
}

fn load_item() !Item {
	return Item{
		value: "module"
	}
}

pub fn read_item() !string {
	item := load_item()!
	return item.value
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

import collisionmod
import encoding.base64
import localmod

struct Runner {}

struct Item {
	value string
}

struct Author {
	first  string
	middle string
	last   string
}

fn load_item() !Item {
	return Item{
		value: 'main'
	}
}

fn encoded_authors(authors []Author) []string {
	mut values := []string{}
	for author in authors {
		values << [author.first, author.middle, author.last].map(base64.encode(it.bytes())).join(',')
	}
	return values
}

fn load_pair(fail bool) !(string, bool) {
	if fail {
		return error('no pair')
	}
	return 'pair', true
}

fn (mut r Runner) run() {
	_ = r
}

fn main() {
	holder := collisionmod.make(7)
	assert collisionmod.value(holder) == 7
	assert localmod.use_helper() == 42
	command := 'module-'
	args := ['call']
	assert localmod.run(command, args) == 'module-call'
	assert (localmod.read_item() or { panic(err) }) == 'module'
	assert (load_item() or { panic(err) }) == Item{
		value: 'main'
	}
	assert encoded_authors([Author{
		first: 'Ada'
		last: 'Lovelace'
	}]) == ['QWRh,,TG92ZWxhY2U=']
	value, _ := load_pair(false) or {
		eprintln(err.msg())
		exit(1)
	}
	assert value == 'pair'
	mut values := map[string]int{}
	values['answer'] = 42
	assert values['answer'] == 42
	println('ok')
}
") or {
		panic(err)
	}
	return os.join_path(root, 'main.v')
}

fn test_imported_module_fn_short_name_does_not_pollute_builtin_return_type() {
	root := os.join_path(os.vtmp_dir(), 'v3_module_fn_collision_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	main_path := module_fn_collision_write_project(root)
	out := os.join_path(root, 'v3_module_fn_collision_out')
	compile := os.exec([@VEXE, '-nocache', main_path, '-b', 'c', '-o', '${out}'])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output

	run := os.exec([out])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'

	generated := os.read_file(out + '.c') or { panic(err) }
	signature := 'VMapData* new_map_data(i64 key_bytes, i64 value_bytes, '
	storage := '.key_values = (DenseArray){' +
		'.key_bytes = key_bytes, .value_bytes = value_bytes'
	assert generated.contains(signature), generated
	assert generated.contains(storage), generated
	assert generated.contains('collisionmod__new_map_data_T_v_int'), generated
	assert generated.contains('localmod__helper()'), generated
	assert generated.contains('localmod__run(command, args)'), generated
	assert generated.contains('__v_result_localmod__Item localmod__load_item(void);'), generated
	assert !generated.contains('localmod__run(&command, args)'), generated
	assert !generated.contains('collisionmod__Node_int* new_map_data('), generated
	assert !generated.contains('Array_fixed_collisionmod__Node_int* new_map_data('), generated
}

// A module that is neither in vlib nor in a module directory nor beside the importing
// file can still be a project checked out next to the one being built. The legacy
// builder finds it by walking up from the importing file; V3 stopped at the project
// root, so two sibling checkouts could not build against each other and every import
// of the neighbour failed with `cannot import module "..." (not found)`.

// Lay out two projects side by side, each with its own manifest, the way a checkout
// of a library next to the program that uses it looks on disk.
fn sibling_module_write_projects(root string, dependency_name string, importer_source string) string {
	dependency_dir := os.join_path(root, dependency_name)
	os.mkdir_all(dependency_dir) or { panic(err) }
	os.write_file(os.join_path(dependency_dir, 'v.mod'), "Module {\n\tname: '${dependency_name}'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(dependency_dir, 'lib.v'), 'module ${dependency_name}

pub fn greeting() string {
	return "from ${dependency_name}"
}
') or { panic(err) }

	importer_dir := os.join_path(root, 'app')
	os.mkdir_all(importer_dir) or { panic(err) }
	os.write_file(os.join_path(importer_dir, 'v.mod'), "Module {\n\tname: 'app'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(importer_dir, 'main.v'), importer_source) or { panic(err) }
	return importer_dir
}

fn test_a_module_checked_out_beside_the_project_is_found() {
	root := os.join_path(os.vtmp_dir(), 'v3_sibling_module_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	importer_dir := sibling_module_write_projects(root, 'neighbourlib', 'module main

import neighbourlib

fn main() {
	println(neighbourlib.greeting())
}
')
	// A module directory that carries the name but holds no sources -- an install that
	// was removed, or a symlink whose target is gone -- is what the project really has
	// to get past: it is searched before any neighbour, and finding nothing usable
	// there is not the end of the search.
	empty_modules := os.join_path(root, 'emptymodules')
	os.mkdir_all(os.join_path(empty_modules, 'neighbourlib')) or { panic(err) }
	exe := os.join_path(root, 'app_prog')
	compile := os.exec([@VEXE, '-nocache', '-path', '${empty_modules}' + '|@vlib|@vmodules',
		importer_dir, '-b', 'c', '-o', exe])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'from neighbourlib', res.output
}

// The walk goes all the way up, not one level: a file deep inside the project still
// reaches a module sitting beside the project root.
fn test_the_walk_reaches_past_more_than_one_level() {
	root := os.join_path(os.vtmp_dir(), 'v3_sibling_module_deep_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	sibling_module_write_projects(root, 'neighbourlib', 'module main

fn main() {
}
')
	// Move the program into a subdirectory of its own project, several levels down.
	deep_dir := os.join_path(root, 'app', 'cmd', 'tool')
	os.mkdir_all(deep_dir) or { panic(err) }
	os.rm(os.join_path(root, 'app', 'main.v')) or {}
	os.write_file(os.join_path(deep_dir, 'main.v'), 'module main

import neighbourlib

fn main() {
	println(neighbourlib.greeting())
}
') or { panic(err) }
	exe := os.join_path(root, 'deep_prog')
	compile := os.exec([@VEXE, '-nocache', deep_dir, '-b', 'c', '-o', exe])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'from neighbourlib', res.output
}

// An import written `foo.bar` is the directory `foo/bar`, and the manifest naming the
// project sits above it in `foo`. Asking only the leaf directory for a manifest finds
// none, which would make a submodule of a neighbour look like a stranger.
fn test_a_dotted_submodule_of_a_neighbour_is_found() {
	root := os.join_path(os.vtmp_dir(), 'v3_sibling_module_dotted_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	dependency_dir := os.join_path(root, 'neighbourlib')
	submodule_dir := os.join_path(dependency_dir, 'inner')
	os.mkdir_all(submodule_dir) or { panic(err) }
	os.write_file(os.join_path(dependency_dir, 'v.mod'), "Module {\n\tname: 'neighbourlib'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(submodule_dir, 'inner.v'), 'module inner

pub fn deeper() string {
	return "from the submodule"
}
') or { panic(err) }

	importer_dir := os.join_path(root, 'app')
	os.mkdir_all(importer_dir) or { panic(err) }
	os.write_file(os.join_path(importer_dir, 'v.mod'), "Module {\n\tname: 'app'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(importer_dir, 'main.v'), 'module main

import neighbourlib.inner

fn main() {
	println(inner.deeper())
}
') or { panic(err) }

	empty_modules := os.join_path(root, 'emptymodules')
	os.mkdir_all(empty_modules) or { panic(err) }
	exe := os.join_path(root, 'dotted_prog')
	compile := os.exec([@VEXE, '-nocache', '-path', '${empty_modules}' + '|@vlib|@vmodules',
		importer_dir, '-b', 'c', '-o', exe])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'from the submodule', res.output
}

// A project's own dependency wins over a neighbour of the project that happens to
// carry the same name. The walk reaches the project root, where the project's own
// copy sits, before it reaches what is beside the project, so a source file buried
// in the project still gets the project's own copy.
fn test_the_projects_own_modules_beat_a_neighbour_of_the_same_name() {
	root := os.join_path(os.vtmp_dir(), 'v3_sibling_module_own_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}

	// A neighbour of the project, carrying the name.
	neighbour_dir := os.join_path(root, 'shared')
	os.mkdir_all(neighbour_dir) or { panic(err) }
	os.write_file(os.join_path(neighbour_dir, 'v.mod'), "Module {\n\tname: 'shared'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(neighbour_dir, 'lib.v'), 'module shared

pub fn who() string {
	return "the neighbour"
}
') or { panic(err) }

	// The project, with its own copy in its lookup root, and its source a level down.
	app_dir := os.join_path(root, 'app')
	own_dir := os.join_path(app_dir, 'shared')
	src_dir := os.join_path(app_dir, 'src')
	os.mkdir_all(own_dir) or { panic(err) }
	os.mkdir_all(src_dir) or { panic(err) }
	os.write_file(os.join_path(app_dir, 'v.mod'), "Module {\n\tname: 'app'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(own_dir, 'lib.v'), 'module shared

pub fn who() string {
	return "the project own copy"
}
') or { panic(err) }
	os.write_file(os.join_path(src_dir, 'main.v'), 'module main

import shared

fn main() {
	println(shared.who())
}
') or { panic(err) }

	empty_modules := os.join_path(root, 'emptymodules')
	os.mkdir_all(empty_modules) or { panic(err) }
	exe := os.join_path(root, 'own_prog')
	compile := os.exec([@VEXE, '-nocache', '-path', '${empty_modules}' + '|@vlib|@vmodules', src_dir,
		'-b', 'c', '-o', exe])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == 'the project own copy', res.output
}

// A `modules` directory is a lookup root for nobody, its own files included. What
// it holds is `modules.<name>`, so a file in one looks past it for a bare name --
// out to the project and its neighbours, as any other file would. The old layout
// does not survive between the very modules that have to move out of it.
fn test_a_modules_directory_is_not_a_lookup_root_for_the_files_in_it() {
	root := os.join_path(os.vtmp_dir(), 'v3_modules_not_a_root_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	project_dir := os.join_path(root, 'app')
	foo_dir := os.join_path(project_dir, 'modules', 'foo')
	nested_bar_dir := os.join_path(project_dir, 'modules', 'bar')
	neighbour_bar_dir := os.join_path(root, 'bar')
	os.mkdir_all(foo_dir) or { panic(err) }
	os.mkdir_all(nested_bar_dir) or { panic(err) }
	os.mkdir_all(neighbour_bar_dir) or { panic(err) }
	os.write_file(os.join_path(project_dir, 'v.mod'), "Module {\n\tname: 'app'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	// Two modules a file in `modules/foo` could mean by `bar`: its neighbour in
	// that directory, and the project checked out beside the one being built.
	os.write_file(os.join_path(nested_bar_dir, 'bar.v'), 'module bar

pub fn value() string {
	return "from the modules directory"
}
') or { panic(err) }
	os.write_file(os.join_path(neighbour_bar_dir, 'v.mod'), "Module {\n\tname: 'bar'\n\tversion: '0.0.1'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(neighbour_bar_dir, 'bar.v'), 'module bar

pub fn value() string {
	return "from the neighbour project"
}
') or { panic(err) }
	os.write_file(os.join_path(project_dir, 'main.v'), 'module main

import modules.foo

fn main() {
	println(foo.value())
}
') or { panic(err) }

	empty_modules := os.join_path(root, 'emptymodules')
	os.mkdir_all(empty_modules) or { panic(err) }
	exe := os.join_path(root, 'modules_root_prog')

	// A bare `bar` climbs out of `modules/` without stopping in it, and reaches the
	// neighbour -- the directory next to `foo` is not what the name means.
	os.write_file(os.join_path(foo_dir, 'foo.v'), 'module foo

import bar

pub fn value() string {
	return bar.value()
}
') or { panic(err) }
	bare := os.exec([@VEXE, '-nocache', '-path', '${empty_modules}' + '|@vlib|@vmodules', project_dir,
		'-b', 'c', '-o', exe])
	assert bare.exit_code == 0, bare.output
	bare_run := os.exec([exe])
	assert bare_run.exit_code == 0, bare_run.output
	assert bare_run.output.trim_space() == 'from the neighbour project', bare_run.output

	// The neighbour in `modules/` is reached by the name the layout gives it.
	os.write_file(os.join_path(foo_dir, 'foo.v'), 'module foo

import modules.bar

pub fn value() string {
	return bar.value()
}
') or { panic(err) }
	dotted := os.exec([@VEXE, '-nocache', '-path', '${empty_modules}' + '|@vlib|@vmodules',
		project_dir, '-b', 'c', '-o', exe])
	assert dotted.exit_code == 0, dotted.output
	dotted_run := os.exec([exe])
	assert dotted_run.exit_code == 0, dotted_run.output
	assert dotted_run.output.trim_space() == 'from the modules directory', dotted_run.output
}
