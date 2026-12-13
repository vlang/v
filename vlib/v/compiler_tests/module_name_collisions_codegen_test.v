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
