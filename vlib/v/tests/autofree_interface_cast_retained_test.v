import os

// An error, a channel or an array keeps a string that a call or a send gives it, while the local
// that has the string still frees it, so it gets a copy. After `x := storage as T`, `x` is such
// a local, also when the string was a literal.
const autofree_interface_cast_retained_source = "import os

interface Node {
	pos() int
}

struct Name {
	text string
}

struct Ident {
	name  string
	inner Name
	parts []string
	alias ?string
}

fn (i &Ident) pos() int {
	return i.name.len
}

struct Keeper {
mut:
	err IError = error('none')
}

fn return_error(node Node) !int {
	ident := node as Ident
	return error(ident.name)
}

fn return_code(node Node) !int {
	ident := node as Ident
	return error_with_code(ident.name, 3)
}

fn return_nested(node Node) !int {
	ident := node as Ident
	return error(ident.inner.text)
}

fn return_element(node Node) !int {
	ident := node as Ident
	return error(ident.parts[0])
}

fn return_interpolation(node Node) !int {
	ident := node as Ident
	return error('\${ident.name}')
}

fn return_element_or_default(node Node) !int {
	ident := node as Ident
	return error(ident.parts[0] or { 'empty' })
}

fn return_branch(node Node) !int {
	ident := node as Ident
	return error(if ident.name.len > 0 { ident.name } else { 'empty' })
}

fn return_error_local(node Node) !int {
	ident := node as Ident
	err := error(ident.name)
	return err
}

fn return_string_local(node Node) !int {
	ident := node as Ident
	name := ident.name
	return error(name)
}

fn return_error_of_string_local(node Node) !int {
	ident := node as Ident
	name := ident.name
	err := error(name)
	return err
}

fn return_in_or(node Node) !int {
	ident := node as Ident
	number := missing() or { return error(ident.name) }
	return number
}

fn return_stored(node Node) !int {
	ident := node as Ident
	mut keeper := Keeper{}
	keeper.err = error(ident.name)
	return keeper.err
}

fn fail(message string) !int {
	return error(message)
}

fn return_from_helper(node Node) !int {
	ident := node as Ident
	return fail(ident.name)
}

fn return_nested_from_helper(node Node) !int {
	ident := node as Ident
	return fail(ident.inner.text)
}

fn return_option_from_helper(node Node) !int {
	ident := node as Ident
	return fail(ident.alias or { 'empty' })
}

fn fail_generic[T](value T) !int {
	return error(value.name)
}

fn return_from_generic(node Node) !int {
	plain := node as Plain
	return fail_generic(plain)
}

// This type has its own `clone()`, which also copies string literals.
struct Label {
	text string
}

fn (l &Label) pos() int {
	return l.text.len
}

fn (l &Label) clone() Label {
	return Label{l.text.clone()}
}

fn return_custom_clone(node Node) !int {
	ident := node as Ident
	labels := [Node(Label{ident.name.clone()})]
	label := labels[0] as Label
	return fail(label.text)
}

struct CustomError {
	Error
	message string
}

fn (e CustomError) msg() string {
	return e.message
}

struct Plain {
	name  string
	inner Name
}

fn (p &Plain) pos() int {
	return p.name.len
}

fn return_custom_error(node Node) !int {
	plain := node as Plain
	return CustomError{
		message: plain.name
	}
}

fn insert_plain(mut list []Plain, node Node) {
	plain := node as Plain
	list.insert(0, plain)
}

fn check_plain_literal() {
	node := Node(Plain{'literal', Name{'inner'}})
	for f in [return_custom_error, return_from_generic] {
		f(node) or {
			reuse(7)
			assert err.msg() == 'literal'
			continue
		}
		assert false
	}
	mut list := []Plain{}
	insert_plain(mut list, node)
	reuse(7)
	assert list[0].name == 'literal'
	assert list[0].inner.text == 'inner'
	assert (node as Plain).name == 'literal'
}

struct Tree {
	name string
	kids []Tree
}

fn (t &Tree) pos() int {
	return t.kids.len
}

// The copy of a nested value of a recursive type shares its literals too.
fn return_nested_tree(node Node) !int {
	tree := node as Tree
	return fail_generic(tree.kids[0].kids[0])
}

fn check_tree() {
	node := Node(Tree{'root', [Tree{'kid', [Tree{'literal', []}]}]})
	return_nested_tree(node) or {
		reuse(7)
		assert err.msg() == 'literal'
	}
	assert (node as Tree).kids[0].kids[0].name == 'literal'
}

type Value = Name | int

// A cast of a sum type variable copies a literal too, which can be a view of a buffer.
fn check_literal_view(n int) {
	buffer := 'v'.repeat(n).bytes()
	value := Value(Name{unsafe { (&u8(buffer.data)).vstring_literal_with_len(n) }})
	name := value as Name
	unsafe { buffer.free() }
	reuse(n)
	assert name.text == 'v'.repeat(n)
}

// The copy shares only literals, so it keeps its strings when the source is replaced.
fn check_replaced_source(n int) {
	mut nodes := [Node(new_ident(n))]
	ident := nodes[0] as Ident
	nodes[0] = Node(new_ident(1))
	reuse(n)
	assert ident.name == 'n'.repeat(n)
	assert ident.inner.text == ident.name
	assert ident.parts == [ident.name]
}

fn return_field_without_cast(node Node) !int {
	ident := new_ident(node.pos())
	return error(ident.name)
}

fn missing() ?int {
	return none
}

fn send(ch chan string, node Node) {
	ident := node as Ident
	ch <- ident.name
	ch <- ident.inner.text
	ch <- ident.parts[0]
	ch <- '\${ident.name}'
	ch.try_push(ident.name)
}

fn send_without_cast(ch chan string, n int) {
	ident := new_ident(n)
	ch <- ident.name
	ch <- ident.inner.text
	ch <- ident.parts[0]
	ch <- '\${ident.name}'
	ch.try_push(ident.name)
}

fn insert(mut names []string, node Node) {
	ident := node as Ident
	names.insert(0, ident.name)
	names.prepend(ident.name)
}

fn new_ident(n int) Ident {
	name := 'n'.repeat(n)
	return Ident{name.clone(), Name{name.clone()}, [name.clone()], name.clone()}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n), 'x'.repeat(n), 'y'.repeat(n)]
	assert other.len == 5
}

fn check(node Node, expected string) {
	n := expected.len
	for f in [return_error, return_code, return_nested, return_element, return_interpolation,
		return_branch, return_error_local, return_string_local, return_error_of_string_local,
		return_in_or, return_stored, return_element_or_default, return_from_helper,
		return_nested_from_helper, return_option_from_helper,
		return_custom_clone] {
		f(node) or {
			reuse(n)
			assert err.msg() == expected
			continue
		}
		assert false
	}
	ch := chan string{cap: 5}
	send(ch, node)
	reuse(n)
	for _ in 0 .. 5 {
		text := <-ch
		assert text == expected
	}
	mut names := ['last']
	insert(mut names, node)
	reuse(n)
	assert names == [expected, expected, 'last']
	assert (node as Ident).name == expected
}

fn main() {
	n := os.args.len + 4
	expected := 'n'.repeat(n)
	for _ in 0 .. 3 {
		check_plain_literal()
		check_tree()
		check_literal_view(n)
		check_replaced_source(n)
		check(Node(Ident{'literal', Name{'literal'}, ['literal'], 'literal'}), 'literal')
		check(Node(new_ident(n)), expected)
		return_field_without_cast(Node(new_ident(n))) or {
			reuse(n)
			assert err.msg() == expected
		}
		ch := chan string{cap: 5}
		send_without_cast(ch, n)
		reuse(n)
		for _ in 0 .. 5 {
			text := <-ch
			assert text == expected
		}
	}
	println('ok')
}
"

// V can't copy a value with interfaces, so after such a cast the storage keeps the value and the
// local only reads it.
const autofree_interface_cast_view_source = "import os

interface Shape {
	area() int
}

struct Square {
	side int
	name string
}

fn (s &Square) area() int {
	return s.side * s.side + s.name.len
}

struct Group {
mut:
	name   string
	shapes []Shape
}

fn (g &Group) area() int {
	mut sum := g.name.len
	for shape in g.shapes {
		sum += shape.area()
	}
	return sum
}

struct File {
	fd int
}

fn (f &File) area() int {
	return f.fd
}

fn (mut f File) free() {
	println('closed')
}

struct Holder {
	shape  Shape
	shapes []Shape
}

interface Any {}

fn capture(values ...Any) []Any {
	return values
}

fn new_group(n int) Group {
	return Group{
		name:   'g'.repeat(n)
		shapes: [Shape(Square{2, 's'.repeat(n)}), Shape(Square{3, 't'.repeat(n)})]
	}
}

fn from_param(shape Shape) int {
	group := shape as Group
	return group.area()
}

fn from_field(holder &Holder) int {
	group := holder.shape as Group
	if group.name.len > 100 {
		return 0
	}
	same := holder.shape as Group
	square := group.shapes[0] as Square
	assert square.name.len == group.name.len
	return (group.area() + same.area()) / 2
}

fn from_loop(holder &Holder) int {
	mut sum := 0
	for shape in holder.shapes {
		group := shape as Group
		sum += group.area()
	}
	return sum
}

fn from_assign(holder &Holder) int {
	mut group := new_group(1)
	assert group.area() == 16
	group = holder.shapes[0] as Group
	return group.area()
}

fn from_file(shape Shape) int {
	file := shape as File
	return file.fd
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n), 'x'.repeat(n), 'y'.repeat(n)]
	assert other.len == 5
	assert new_group(n).area() == 13 + 3 * n
}

fn main() {
	n := os.args.len + 4
	area := 13 + 3 * n
	holder := Holder{
		shape:  Shape(new_group(n))
		shapes: [Shape(new_group(n)), Shape(new_group(n))]
	}
	file := Shape(File{3})
	for _ in 0 .. 3 {
		assert from_param(holder.shape) == area
		reuse(n)
		assert from_field(&holder) == area
		reuse(n)
		assert from_loop(&holder) == 2 * area
		reuse(n)
		assert from_assign(&holder) == area
		reuse(n)
		assert from_file(file) == 3
	}
	nested := [Any('brother')]
	got := capture(nested)
	inner := got[0] as []Any
	assert inner.len == 1
	assert inner[0] as string == 'brother'
	println('ok')
}
"

fn autofree_sanitizer_args(root string) []string {
	probe := os.join_path(root, 'probe.c')
	os.write_file(probe, 'int main(void) { return 0; }') or { panic(err) }
	for cc in ['clang', 'gcc'] {
		path := os.find_abs_path_of_executable(cc) or { continue }
		exe := os.join_path(root, 'probe_${cc}')
		if os.exec([path, '-fsanitize=address', '-o', exe, probe]).exit_code == 0
			&& os.exec([exe]).exit_code == 0 {
			return ['-cc', cc, '-cflags', '-fsanitize=address']
		}
	}
	return []
}

fn run_autofree(name string, code string) {
	root := os.join_path(os.vtmp_dir(), 'autofree_interface_cast_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, code) or { panic(err) }
	os.setenv('ASAN_OPTIONS', 'detect_leaks=0', true)
	mut runs := [[]string{}]
	sanitizer := autofree_sanitizer_args(root)
	if sanitizer.len > 0 {
		runs << sanitizer
	}
	for args in runs {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', ...args, 'run', source])
		assert out.exit_code == 0, '${args}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${args}: ${out.output}'
	}
}

fn test_autofree_interface_cast_retained() {
	run_autofree('retained', autofree_interface_cast_retained_source)
}

fn test_autofree_interface_cast_view() {
	run_autofree('view', autofree_interface_cast_view_source)
}

struct RecursiveSumsCast {
	param string // the type of the parameter that has the value
	cast  string
	arg   string
}

// recursive_sums_source declares sum types that contain each other, and casts one value of them.
fn recursive_sums_source(value RecursiveSumsCast, has_cast bool) string {
	mut code := 'interface Named { name() string }\n'
	for i in 0 .. 6 {
		code += 'type Sum${i} = Node${i}a | Node${i}b | Node${i}c | string\n'
		for j, variant in ['a', 'b', 'c'] {
			code += 'struct Node${i}${variant} { text string'
			for k in 0 .. 4 {
				code += ' list${k} []Sum${(i + j + k) % 6}'
			}
			code += ' }\n'
		}
	}
	cast := if has_cast { 'node := ${value.cast} return node.text' } else { "return ''" }
	return code + 'fn (n &Node0a) name() string { return n.text }
fn text(source ${value.param}) string { ${cast} }
fn main() {
	node := Node0a{ text: "a" list0: [Sum0("b")] }
	sum := Sum0(node)
	names := [Named(Node0a{ text: "a" })]
	println(sum.type_name().len + names.len + text(${value.arg}).len)
}
'
}

fn test_autofree_cast_of_recursive_sums_has_small_c_code() {
	root := os.join_path(os.vtmp_dir(), 'autofree_cast_recursive_sums_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	for value in [
		RecursiveSumsCast{'Sum0', 'source as Node0a', 'sum'},
		RecursiveSumsCast{'&Sum0', 'source as Node0a', '&sum'},
		RecursiveSumsCast{'&Named', 'source as Node0a', '&names[0]'},
		RecursiveSumsCast{'[]Named', 'source[0] as Node0a', 'names'},
	] {
		mut lines := []int{}
		for has_cast in [false, true] {
			os.write_file(source, recursive_sums_source(value, has_cast)) or { panic(err) }
			mut outputs := []string{}
			for jobs in ['1', '4'] {
				os.setenv('VJOBS', jobs, true)
				out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
					'-autofree', '-gc', 'none', '-o', c_file, source])
				assert out.exit_code == 0, '${value}: ${out.output}'
				outputs << os.read_file(c_file) or { panic(err) }
			}
			assert outputs[0] == outputs[1], '${value}: the C code depends on VJOBS'
			lines << outputs[0].count('\n')
		}
		// Each type needs one clone function. When every use wrote out the copy of each type
		// that it can reach, this was more than a million lines.
		assert lines[1] - lines[0] < 5000, '${value}: ${lines}'
	}
}
