import arrays
import os

// Each fixture already passes the unit runner's -gc none.
const interface_sum_escape_default_vflags = os.getenv('VFLAGS').trim_space() in ['', '-gc none']
const interface_sum_escape_compiler = find_interface_sum_escape_compiler()

fn find_interface_sum_escape_compiler() string {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	source := os.join_path(os.dir(@FILE), '../v.v')
	if interface_sum_escape_default_vflags && os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(source) {
		return os.real_path(shared)
	}
	return @VEXE
}

const payload_modes = [['-no-parallel'], []string{}]
const interface_sum_args = [interface_sum_escape_compiler, '-nocache', '-ownership', '-d', 'ownership',
	'-gc', 'none', '-cc', 'clang']

const interface_sum_safe_root = os.join_path(os.vtmp_dir(), 'ownership_interface_sum_safe_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(interface_sum_safe_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(interface_sum_safe_root) or {}
}

fn run_payload_modes(root string, source string, args []string, run_args ...string) []os.Result {
	mut jobs := []thread os.Result{cap: payload_modes.len}
	for mode in payload_modes {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		output := os.join_path(root, name + $if windows { '.exe' } $else { '' })
		// The two payload cases share a build per mode but run in separate processes.
		command := if run_args.len > 0 && os.is_file(output) {
			[output, ...run_args]
		} else {
			[...args, ...mode, '-o', output, 'run', source, ...run_args]
		}
		jobs << spawn os.exec(command)
	}
	return jobs.wait()
}

struct InterfaceSumEscapeCase {
	typ        string
	expression string
	binding    string
}

const interface_sum_escape_declarations = '
struct Builder { mut: value int }
fn (mut builder Builder) set(value int) &Builder { builder.value = value; return builder }
struct Holder { target &Builder }
fn (holder Holder) read() int { return holder.target.value }
struct Twin { target &Builder }
struct Other { number int }
struct ValueTarget { target int }
interface Target { target &Builder }
interface InheritedTarget { Target }
interface Opaque { read() int }
interface Sized { size() int }
struct StringBox { text string }
fn (box StringBox) size() int { return box.text.len }
struct NumberBox { number int }
fn (box NumberBox) size() int { return box.number }
struct Link { nested Opaque }
fn (link Link) read() int { return link.nested.read() }
type AliasedTarget = Target
type Shared = Holder | Twin
type Unique = Holder | Other
type Mixed = Holder | ValueTarget
type Nested = Unique | int
fn wrap_target(mut builder Builder) Target { return Holder{target: builder.set(42)} }
fn wrap_inherited(mut builder Builder) InheritedTarget { return Holder{target: builder.set(42)} }
fn wrap_opaque(mut builder Builder) Opaque { return Holder{target: builder.set(42)} }
fn wrap_shared(mut builder Builder) Shared { return Holder{target: builder.set(42)} }
fn wrap_unique(mut builder Builder) Unique { return Holder{target: builder.set(42)} }
fn wrap_mixed(mut builder Builder) Mixed { return Holder{target: builder.set(42)} }
fn wrap_nested(mut builder Builder) Nested { return Holder{target: builder.set(42)} }
fn forward_target(mut builder Builder) Target { return wrap_target(mut builder) }
fn forward_unique(mut builder Builder) Unique { return wrap_unique(mut builder) }
fn identity_target(value Target) Target { return value }
fn identity_opaque(value Opaque) Opaque { return value }
fn identity_unique(value Unique) Unique { return value }
fn boxed(text string) Sized { return StringBox{text: text} }
fn boxed_number(number int) Sized { return NumberBox{number: number} }
fn recursive_wrap(mut builder Builder, depth int) Opaque {
	if depth == 0 { return Holder{target: builder.set(42)} }
	return Link{nested: recursive_wrap(mut builder, depth - 1)}
}
'

fn test_ownership_interface_and_sum_payloads_cannot_return_local_references() {
	root := os.join_path(os.vtmp_dir(), 'ownership_interface_sum_escape_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := [
		InterfaceSumEscapeCase{'Target', 'wrap_target(mut local)', ''},
		InterfaceSumEscapeCase{'InheritedTarget', 'wrap_inherited(mut local)', ''},
		InterfaceSumEscapeCase{'Opaque', 'wrap_opaque(mut local)', ''},
		InterfaceSumEscapeCase{'AliasedTarget', 'wrap_target(mut local)', ''},
		InterfaceSumEscapeCase{'?Target', 'wrap_target(mut local)', ''},
		InterfaceSumEscapeCase{'!Unique', 'wrap_unique(mut local)', ''},
		InterfaceSumEscapeCase{'Shared', 'wrap_shared(mut local)', ''},
		InterfaceSumEscapeCase{'Unique', 'wrap_unique(mut local)', ''},
		InterfaceSumEscapeCase{'Mixed', 'wrap_mixed(mut local)', ''},
		InterfaceSumEscapeCase{'Nested', 'wrap_nested(mut local)', ''},
		InterfaceSumEscapeCase{'Target', 'forward_target(mut local)', ''},
		InterfaceSumEscapeCase{'Unique', 'forward_unique(mut local)', ''},
		InterfaceSumEscapeCase{'Target', 'identity_target(held)', 'held := wrap_target(mut local)'},
		InterfaceSumEscapeCase{'Opaque', 'identity_opaque(held)', 'held := wrap_opaque(mut local)'},
		InterfaceSumEscapeCase{'Unique', 'identity_unique(held)', 'held := wrap_unique(mut local)'},
		InterfaceSumEscapeCase{'Opaque', 'recursive_wrap(mut local, 2)', ''},
		InterfaceSumEscapeCase{'Holder', 'wrap_unique(mut local) as Holder', ''},
		InterfaceSumEscapeCase{'Holder', 'wrap_opaque(mut local) as Holder', ''},
	]
	// Custom flags can limit the diagnostics emitted by a single compilation.
	batch_size := if interface_sum_escape_default_vflags { cases.len } else { 1 }
	for i, batch in arrays.chunk(cases, batch_size) {
		check_interface_sum_escape_batch(os.join_path(root, 'batch_${i}'), batch)!
	}
}

fn check_interface_sum_escape_batch(root string, cases []InterfaceSumEscapeCase) ! {
	os.mkdir(root)!
	os.write_file(os.join_path(root, 'main.v'), interface_sum_escape_declarations + '\nfn main() {}\n')!
	for i, case in cases {
		source := os.join_path(root, 'escape_case_${i}.v')
		os.write_file(source, 'module main

fn escaped_${i}() ${case.typ} {
	mut local := Builder{}
	${case.binding}
	return ${case.expression}
}
')!
	}
	mut jobs := []thread os.Result{cap: payload_modes.len}
	for mode in payload_modes {
		jobs << spawn os.exec([...interface_sum_args, ...mode, '-check', root])
	}
	for index, out in jobs.wait() {
		mode := payload_modes[index]
		// Each file must report its own rejection in the shared compilation.
		assert out.exit_code != 0, '${mode}: ${out.output}'
		diagnostics := out.output.split_into_lines().filter(it.contains('cannot return a reference to local storage `local`'))
		for i, case in cases {
			filename := 'escape_case_${i}.v'
			assert diagnostics.any(it.contains('${filename}:') || it.contains('${filename}"')), '${mode}: ${case.typ}: ${case.expression}: ${out.output}'
		}
	}
}

const interface_sum_safe_program = interface_sum_escape_declarations + '
fn caller_target(mut builder Builder) Target { return forward_target(mut builder) }
fn caller_opaque(mut builder Builder) Opaque { return wrap_opaque(mut builder) }
fn caller_shared(mut builder Builder) Shared { return wrap_shared(mut builder) }
fn caller_unique(mut builder Builder) Unique { return forward_unique(mut builder) }
fn caller_mixed(mut builder Builder) Mixed { return wrap_mixed(mut builder) }
fn heap_target() Target { mut heap := &Builder{}; return wrap_target(mut heap) }
fn heap_inherited() InheritedTarget { mut heap := &Builder{}; return wrap_inherited(mut heap) }
fn heap_opaque() Opaque { mut heap := &Builder{}; held := wrap_opaque(mut heap); return identity_opaque(held) }
fn heap_unique() Unique { mut heap := &Builder{}; held := wrap_unique(mut heap); return identity_unique(held) }
fn heap_nested() Nested { mut heap := &Builder{}; return wrap_nested(mut heap) }
fn heap_option() ?Target { mut heap := &Builder{}; return wrap_target(mut heap) }
fn heap_result() !Unique { mut heap := &Builder{}; return wrap_unique(mut heap) }
fn value_unique() Unique { return Other{number: 51} }
fn value_mixed() Mixed { return ValueTarget{target: 52} }
fn caller_recursive(mut builder Builder) Opaque { return recursive_wrap(mut builder, 2) }
fn heap_recursive() Opaque { mut heap := &Builder{}; return recursive_wrap(mut heap, 2) }
fn local_owned_box() Sized { local := "safe".to_owned(); return boxed(local) }
fn local_number_box() Sized { local := 53; return boxed_number(local) }
fn check_storage() {
	mut builder := Builder{}
	assert voidptr(caller_target(mut builder).target) == voidptr(&builder)
	assert caller_opaque(mut builder).read() == 42
	shared := caller_shared(mut builder)
	if shared is Holder { assert voidptr(shared.target) == voidptr(&builder) } else { panic("wrong shared variant") }
	unique := caller_unique(mut builder)
	if unique is Holder { assert voidptr(unique.target) == voidptr(&builder) } else { panic("wrong unique variant") }
	mixed := caller_mixed(mut builder)
	if mixed is Holder { assert voidptr(mixed.target) == voidptr(&builder) } else { panic("wrong mixed variant") }
	assert heap_target().target.value == 42
	assert heap_inherited().target.value == 42
	assert heap_opaque().read() == 42
	assert (heap_opaque() as Holder).target.value == 42
	assert (heap_unique() as Holder).target.value == 42
	assert caller_recursive(mut builder).read() == 42
	assert heap_recursive().read() == 42
	assert local_owned_box().size() == 4
	assert local_number_box().size() == 53
	heap := heap_unique()
	if heap is Holder { assert heap.target.value == 42 } else { panic("wrong heap variant") }
	nested := heap_nested()
	if nested is Holder { assert nested.target.value == 42 } else { panic("wrong nested variant") }
	assert (heap_option() or { panic("none") }).target.value == 42
	result := heap_result() or { panic(err) }
	if result is Holder { assert result.target.value == 42 } else { panic("wrong result variant") }
	value := value_unique()
	if value is Other { assert value.number == 51 } else { panic("wrong value variant") }
	number := value_mixed()
	if number is ValueTarget { assert number.target == 52 } else { panic("wrong number variant") }
}

struct Cell { value int }
type CellPtr = &Cell
type Choice = CellPtr | int
fn make_choice() Choice {
	cell := Cell{value: 42}
	return Choice(CellPtr(&cell))
}
fn check_pointer_alias() {
	choice := make_choice()
	assert (choice as CellPtr).value == 42
}

fn main() {
	match arguments()[1] {
		"storage" { check_storage() }
		"pointer_alias" { check_pointer_alias() }
		else { panic("unknown payload case") }
	}
}
'

fn check_interface_sum_payload(name string) ! {
	source := os.join_path(interface_sum_safe_root, 'main.v')
	if !os.is_file(source) {
		os.write_file(source, interface_sum_safe_program)!
	}
	for i, out in run_payload_modes(interface_sum_safe_root, source, interface_sum_args, name) {
		mode := payload_modes[i]
		assert out.exit_code == 0, '${name} ${mode}: ${out.output}'
	}
}

fn test_ownership_interface_and_sum_payloads_keep_caller_heap_and_value_storage() {
	check_interface_sum_payload('storage')!
}

fn test_ownership_sum_promotes_a_local_behind_a_pointer_alias_variant() {
	check_interface_sum_payload('pointer_alias')!
}

fn test_ownership_markers_and_signed_integer_parsing() {
	root := os.join_path(os.vtmp_dir(), 'ownership_markers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import strconv

fn main() {
	negative := "-12345".to_owned()
	negative_address := unsafe { uint(negative.str) }
	assert negative.int() == -12345
	assert negative.int() == -12345
	assert strconv.parse_int(negative, 10, 64)! == -12345
	assert negative == "-12345"
	assert unsafe { uint(negative.str) == negative_address }
	positive := "+23456".to_owned()
	positive_address := unsafe { uint(positive.str) }
	assert positive.int() == 23456
	assert strconv.parse_int(positive, 10, 64)! == 23456
	assert positive == "+23456"
	assert unsafe { uint(positive.str) == positive_address }
	unsigned := "34567".to_owned()
	assert unsigned.int() == 34567
	assert strconv.parse_int(unsigned, 10, 64)! == 34567
	assert unsigned == "34567"
	zero := "-0".to_owned()
	assert zero.int() == 0
	assert zero == "-0"
	minimum := "-9223372036854775808".to_owned()
	assert strconv.parse_int(minimum, 10, 64)! == min_i64
	assert minimum == "-9223372036854775808"
	invalid := "-12x".to_owned()
	if _ := strconv.common_parse_int(invalid, 10, 64, true, false) {
		assert false
	}
	assert invalid == "-12x"
	assert invalid.int() == -12
	overflow := "-9223372036854775809".to_owned()
	if _ := strconv.common_parse_int(overflow, 10, 64, true, true) {
		assert false
	}
	assert overflow == "-9223372036854775809"
	println("ok")
	check_ownership_markers()
}
')!
	os.write_file(os.join_path(root, 'markers.v'), 'struct Resource implements Owned {
	value int
}

struct Number implements Copy {
	value int
}

struct Tracked implements Drop {
	count &int
}

fn (mut value Tracked) drop() {
	unsafe { *value.count += 1 }
}

fn create_tracked(count &int) {
	value := Tracked{count: count}
	assert *value.count == 0
}

fn check_ownership_markers() {
	resource := Resource{value: 3}
	assert resource.value == 3
	number := Number{value: 7}
	number_copy := number
	assert number.value == number_copy.value
	mut count := 0
	create_tracked(&count)
	assert count == 1
	println("ownership markers")
}
')!

	args := [@VEXE, '-no-memory-limit', '-nocache', '-ownership', '-d', 'ownership', '-cc', 'clang']
	for result in run_payload_modes(root, root, args) {
		assert result.exit_code == 0, result.output
		assert result.output.split_into_lines() == ['ok', 'ownership markers'], result.output
	}
}

fn test_ownership_marker_names_do_not_hide_declared_noninterfaces() {
	root := os.join_path(os.vtmp_dir(), 'ownership_marker_shadow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	markers := ['Owned', 'Copy', 'Drop']
	// Custom flags can limit the diagnostics emitted by a single check.
	batch_size := if os.getenv('VFLAGS').trim_space() in ['', '-gc none'] { markers.len } else { 1 }
	for batch in arrays.chunk(markers, batch_size) {
		declarations := batch.map('struct ${it} {}\nstruct ${it}Resource implements ${it} {}')
		uses := batch.map('\t_ = ${it}Resource{}')
		os.write_file(source, '${declarations.join('\n\n')}\n\nfn main() {\n${uses.join('\n')}\n}\n')!
		result := os.exec([@VEXE, '-nocache', '-ownership', '-d', 'ownership', '-check', source])
		assert result.exit_code != 0, result.output
		for marker in batch {
			assert result.output.contains('`${marker}` is not an interface type'), result.output
		}
	}
}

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

// Standard library bodies keep V's value semantics under `-ownership`: an owned value that
// a program passes to them, or one that they create themselves, is not checked as a move
// inside the library. The program's own code keeps its move checks.

fn ownership_value_semantics_source(name string, code string) !string {
	root := os.join_path(os.vtmp_dir(), 'ownership_vlib_value_semantics_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	source := os.join_path(root, 'main.v')
	os.write_file(source, code)!
	return source
}

fn ownership_value_semantics_cleanup(source string) {
	os.rmdir_all(os.dir(source)) or {}
}

fn ownership_value_semantics_v(mode string, args []string) os.Result {
	mut cmd := [@VEXE, '-nocache', '-ownership']
	if mode != '' {
		cmd << mode
	}
	cmd << args
	return os.exec(cmd)
}

const value_semantics_modes = ['-no-parallel', '']

// Return generated C in value_semantics_modes order, reusing the default build for execution.
fn ownership_value_semantics_run_with_c(source string) !([]string, os.Result) {
	root := os.dir(source)
	name := os.file_name(root)
	binary := os.join_path(root, name)
	tmp := os.vtmp_dir()
	existing := os.ls(tmp)!.filter(it.starts_with('${name}.') && it.ends_with('.tmp.c'))
	serial_c := os.join_path(root, 'main-no-parallel.c')
	serial := spawn ownership_value_semantics_v('-no-parallel', ['-gc', 'none', '-o', serial_c,
		source])
	out := ownership_value_semantics_v('', ['-gc', 'none', '-cc', 'clang', '-keepc', '-o', binary,
		'run', source])
	serial_result := serial.wait()
	retained := os.ls(tmp)!.filter(it.starts_with('${name}.') && it.ends_with('.tmp.c')
		&& it !in existing)
	defer {
		for file in retained {
			os.rm(os.join_path(tmp, file)) or {}
		}
	}
	assert out.exit_code == 0, out.output
	assert retained.len == 1, 'expected one retained C file for ${binary}, got ${retained}'
	assert serial_result.exit_code == 0, '-no-parallel: ${serial_result.output}'
	return [os.read_file(serial_c)!, os.read_file(os.join_path(tmp, retained[0]))!], out
}

// ownership_value_semantics_c_fn returns the definition of the C function `name`.
fn ownership_value_semantics_c_fn(c string, name string) string {
	mut lines := []string{}
	for line in c.split_into_lines() {
		if lines.len == 0 {
			if !line.starts_with('\t') && line.contains(' ${name}(') && line.ends_with(') {') {
				lines << line
			}
			continue
		}
		lines << line
		if line == '}' {
			break
		}
	}
	assert lines.len > 0, 'missing C function `${name}`'
	return lines.join('\n')
}

fn test_owned_arguments_are_not_moved_inside_stdlib_bodies() {
	code := 'import os
import net.http
import time

fn main() {
	path := "/tmp/example/file.txt".to_owned()
	assert os.base(path.clone()) == "file.txt"
	assert os.dir(path.clone()) == "/tmp/example"
	assert os.file_name(path) == "file.txt"
	mut header := http.new_header()
	key := "X-Request-Id".to_owned()
	header.add_custom(key, "abc".to_owned())!
	assert header.custom_values("X-Request-Id") == ["abc"]
	request := http.parse_request_head_str("GET /path?q=1 HTTP/1.1\\r\\nHost: example.com\\r\\n\\r\\n".to_owned())!
	assert request.url == "/path?q=1"
	assert request.header.get(.host) or { "" } == "example.com"
	stamp := time.parse("2020-01-02 03:04:05".to_owned())!
	assert stamp.format() == "2020-01-02 03:04"
	println("ok")
}
'
	source := ownership_value_semantics_source('stdlib', code)!
	defer { ownership_value_semantics_cleanup(source) }
	with_veb := ownership_value_semantics_source('stdlib_veb', 'import veb\n' +
		code.replace_once('\nfn main() {\n', '\nfn main() {\n\tcheck_veb()\n') + '
struct App {}

struct Context {
	veb.Context
}

fn (mut app App) index(mut ctx Context) veb.Result {
	return ctx.text("ok")
}

fn check_veb() {
	mut app := &App{}
	veb.run[App, Context](mut app, 8080)
}
')!
	defer { ownership_value_semantics_cleanup(with_veb) }
	mut checks := []thread os.Result{cap: value_semantics_modes.len}
	for mode in value_semantics_modes {
		check_source := if mode == '' { with_veb } else { source }
		checks << spawn ownership_value_semantics_v(mode, ['-check', check_source])
	}
	for i, check in checks.wait() {
		mode := value_semantics_modes[i]
		assert check.exit_code == 0, '${mode}: ${check.output}'
		assert !check.output.contains('error:'), '${mode}: ${check.output}'
	}
	mut jobs := []thread os.Result{cap: value_semantics_modes.len}
	for mode in value_semantics_modes {
		output := os.join_path(os.dir(source), 'program${mode}')
		jobs << spawn ownership_value_semantics_v(mode, ['-cc', 'clang', '-o', output, 'run', source])
	}
	for i, out in jobs.wait() {
		mode := value_semantics_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${mode}: ${out.output}'
	}
}

fn test_stdlib_bodies_do_not_destroy_values_they_replace_or_remove() {
	source := ownership_value_semantics_source('lowering', 'import net.http
import net.urllib

fn main() {
	mut header := http.new_header()
	header.add_custom("X-Over", "one".to_owned())!
	header.add_custom("X-Keep", "two".to_owned())!
	header.delete_custom("X-Over")
	assert header.get_custom("X-Keep") or { "" } == "two"
	response := http.parse_response("HTTP/1.1 200 OK\\r\\nContent-Type: text/plain\\r\\nX-Folded: a\\r\\n b\\r\\nX-Last: c\\r\\n\\r\\nbody".to_owned())!
	assert response.header.get(.content_type) or { "" } == "text/plain"
	assert response.header.get_custom("X-Folded") or { "" } == "a b"
	assert response.body == "body"
	mut values := urllib.parse_query("a=1&b=2&a=3".to_owned())!
	values.del("a")
	assert values.get("b") or { "" } == "2"
	request := http.parse_request_head_str("GET /path HTTP/1.1\\r\\nHost: example.com\\r\\n\\r\\n".to_owned())!
	assert request.url == "/path"
	println("ok")
}
')!
	defer { ownership_value_semantics_cleanup(source) }
	generated, out := ownership_value_semantics_run_with_c(source)!
	for i, mode in value_semantics_modes {
		c := generated[i]
		// `h.data[i] = h.data[i + 1]` replaces an entry whose strings the next slot still shares.
		delete_at := ownership_value_semantics_c_fn(c, 'http__Header__delete_at')
		assert !delete_at.contains('__drop_assign'), '${mode}: ${delete_at}'
		assert !delete_at.contains('string__free('), '${mode}: ${delete_at}'
		// `last_key, last_value = parse_header(line)!` follows `h.add_custom(last_key, last_value)!`.
		parse_headers := ownership_value_semantics_c_fn(c, 'http__parse_headers').replace_each([
			'\t',
			'',
			'\n',
			'',
			' ',
			'',
		])
		assert !parse_headers.contains('string__free(&(last_key))'), '${mode}: ${parse_headers}'
		assert !parse_headers.contains('string__free(&(last_value))'), '${mode}: ${parse_headers}'
		// `v.data.delete(idx)`
		values_del := ownership_value_semantics_c_fn(c, 'urllib__Values__del')
		assert !values_del.contains('string__free('), '${mode}: ${values_del}'
		// `request_cookies[cookie.name] = cookie.value`
		request_head := ownership_value_semantics_c_fn(c, 'http__parse_request_head_str')
		assert !request_head.contains('map_old_value'), '${mode}: ${request_head}'
	}
	assert out.output.trim_space() == 'ok', out.output
}

fn test_stdlib_bodies_copy_values_for_owning_builtin_parameters() {
	// `fail` moves an owned message into `error`, so the parameter of `error` takes ownership.
	// The literal message that `strconv` passes to `error` is then copied for it.
	source := ownership_value_semantics_source('copies', 'import strconv

fn fail(message string) ! {
	return error(message)
}

fn main() {
	fail("custom failure".to_owned()) or { println(err.msg()) }
	strconv.atoi("") or { println(err.msg()) }
}
')!
	defer { ownership_value_semantics_cleanup(source) }
	generated, out := ownership_value_semantics_run_with_c(source)!
	for i, mode in value_semantics_modes {
		c := generated[i]
		atoi_check := ownership_value_semantics_c_fn(c, 'strconv__atoi_common_check')
		assert atoi_check.contains('string__clone('), '${mode}: ${atoi_check}'
	}
	assert out.output.split_into_lines() == ['custom failure', 'strconv.atoi: parsing "": empty string'], out.output
}

fn test_program_code_keeps_move_checks() {
	source := ownership_value_semantics_source('moves', 'import os

struct Named {
	name string
}

fn consume(value string) int {
	return value.len
}

fn show(named Named) int {
	return named.name.len
}

fn main() {
	value := "owned".to_owned()
	println(consume(value))
	println(value)
	path := "/tmp/example".to_owned()
	println(os.base(path))
	println(path)
	named := Named{name: "x"}
	println(show(named))
	println(show(named))
}
')!
	defer { ownership_value_semantics_cleanup(source) }
	mut jobs := []thread os.Result{cap: value_semantics_modes.len}
	for mode in value_semantics_modes {
		jobs << spawn ownership_value_semantics_v(mode, ['-check', source])
	}
	for i, out in jobs.wait() {
		mode := value_semantics_modes[i]
		assert out.exit_code != 0, '${mode}: ${out.output}'
		assert out.output.contains('main.v:18:10: error: use of moved value: `value`'), '${mode}: ${out.output}'
		assert out.output.contains('main.v:21:10: error: use of moved value: `path`'), '${mode}: ${out.output}'
		assert out.output.contains('main.v:24:15: error: use of moved value: `named`'), '${mode}: ${out.output}'
		assert out.output.count('error:') == 3, '${mode}: ${out.output}'
	}
}
