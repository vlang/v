import os

// A module whose v.mod declares `value_semantics: true` keeps V's value semantics under
// `-ownership`, like the standard library: its bodies are not checked for moves. The program
// that imports it, including a project that declares the field in its own v.mod, keeps its
// move checks.

const library_code = "module shapes

pub struct Node {
pub:
	name     string
	children []Node
}

pub struct Config {
pub:
	items []string
}

fn validate(config Config) ! {
	if config.items.len > 100 {
		return error('too many items')
	}
}

// count reuses a by-value parameter after passing it on.
pub fn count(config Config) !int {
	validate(config)!
	return config.items.len
}

// adopt pushes the same children into several nodes.
pub fn adopt(nodes []Node, children []Node) []Node {
	mut out := []Node{cap: nodes.len}
	for node in nodes {
		out << Node{
			...node
			children: children
		}
	}
	return out
}
"

const program_code = "import shapes

fn main() {
	config := shapes.Config{
		items: ['a', 'b']
	}
	// Passing an owned value to a library function by value moves it, as with vlib.
	items := config.items.len
	println(shapes.count(config)!)
	nodes := shapes.adopt([shapes.Node{ name: 'x' }, shapes.Node{ name: 'y' }], [
		shapes.Node{ name: 'leaf' },
	])
	println('\${nodes.len} \${nodes[1].children[0].name} \${items}')
}
"

struct ValueSemanticsFixture {
	root    string
	modules string
	program string
}

fn value_semantics_fixture(name string, library_manifest string, program string, program_manifest string) !ValueSemanticsFixture {
	root := os.join_path(os.vtmp_dir(), 'ownership_value_semantics_module_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	library := os.join_path(root, 'modules', 'shapes')
	app := os.join_path(root, 'app')
	os.mkdir_all(library)!
	os.mkdir_all(app)!
	os.write_file(os.join_path(library, 'v.mod'), library_manifest)!
	os.write_file(os.join_path(library, 'shapes.v'), library_code)!
	os.write_file(os.join_path(app, 'v.mod'), program_manifest)!
	os.write_file(os.join_path(app, 'main.v'), program)!
	return ValueSemanticsFixture{
		root:    root
		modules: os.join_path(root, 'modules')
		program: os.join_path(app, 'main.v')
	}
}

fn (fixture ValueSemanticsFixture) run() os.Result {
	return os.exec([@VEXE, '-nocache', '-ownership', '-path', '${fixture.modules}|@vlib', 'run',
		fixture.program])
}

fn (fixture ValueSemanticsFixture) cleanup() {
	os.rmdir_all(fixture.root) or {}
}

fn test_value_semantics_module_is_not_checked_for_moves() {
	fixture := value_semantics_fixture('marked', "Module { name: 'shapes' value_semantics: true }",
		program_code, "Module { name: 'app' }")!
	defer {
		fixture.cleanup()
	}
	out := fixture.run()
	assert out.exit_code == 0, out.output
	assert out.output.contains('2\n2 leaf 2'), out.output
}

fn test_unmarked_module_keeps_move_checks() {
	fixture := value_semantics_fixture('unmarked', "Module { name: 'shapes' }", program_code,
		"Module { name: 'app' }")!
	defer {
		fixture.cleanup()
	}
	out := fixture.run()
	assert out.exit_code != 0, out.output
	assert out.output.contains('shapes.v'), out.output
	assert out.output.contains('use of moved value: `config`'), out.output
}

fn test_program_importing_value_semantics_module_keeps_move_checks() {
	program := "import shapes

fn consume(config shapes.Config) int {
	return config.items.len
}

fn main() {
	config := shapes.Config{
		items: ['a']
	}
	println(consume(config))
	println(shapes.count(config)!)
}
"
	fixture := value_semantics_fixture('program', "Module { name: 'shapes' value_semantics: true }",
		program, "Module { name: 'app' }")!
	defer {
		fixture.cleanup()
	}
	out := fixture.run()
	assert out.exit_code != 0, out.output
	assert out.output.contains('main.v'), out.output
	assert out.output.contains('use of moved value: `config`'), out.output
}

fn test_project_cannot_exempt_its_own_files() {
	program := "struct Config {
	items []string
}

fn consume(config Config) int {
	return config.items.len
}

fn main() {
	config := Config{
		items: ['a']
	}
	println(consume(config))
	println(config.items.len)
}
"
	fixture := value_semantics_fixture('project', "Module { name: 'shapes' }", program,
		"Module { name: 'app' value_semantics: true }")!
	defer {
		fixture.cleanup()
	}
	out := fixture.run()
	assert out.exit_code != 0, out.output
	assert out.output.contains('use of moved value: `config`'), out.output
}
