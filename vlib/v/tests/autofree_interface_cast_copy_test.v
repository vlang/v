import os

// `x := storage as T` copies the value, because the variable, field or element that has the
// interface or the sum type keeps it.
const autofree_interface_cast_copy_source = "import os

interface Shape {
	name() string
}

struct Circle {
mut:
	text   string
	radius int
}

fn (c &Circle) name() string {
	return c.text
}

struct Column {
	name string
}

struct Check {
	text string
}

type Element = Check | Column

struct Table {
	elements []Element
}

struct Query {
	text string
}

type Statement = Query | Table

struct Holder {
mut:
	shape  Shape
	shapes []Shape
}

fn new_circle(n int) Circle {
	return Circle{'c'.repeat(n), 1}
}

fn parse(n int) !Statement {
	return Table{[Element(Column{'c'.repeat(n)})]}
}

fn first_column(n int) !Column {
	statement := parse(n)!
	return (statement as Table).elements[0] as Column
}

fn from_pointer(shape &Shape) int {
	mut circle := shape as Circle
	circle.radius++
	return circle.radius + circle.text.len
}

fn from_deref(shape &Shape) int {
	circle := (*shape) as Circle
	return circle.text.len
}

fn from_mut(mut shape Shape) int {
	circle := shape as Circle
	return circle.text.len
}

fn from_field(holder &Holder) int {
	circle := holder.shape as Circle
	return circle.text.len
}

fn from_element(holder &Holder) int {
	circle := holder.shapes[0] as Circle
	return circle.text.len
}

fn from_loop(holder &Holder) int {
	mut len := 0
	for shape in holder.shapes {
		circle := shape as Circle
		len += circle.text.len
	}
	return len
}

fn returned(shape &Shape) Circle {
	return shape as Circle
}

// This function frees nothing, so it does not need a copy.
@[manualfree]
fn alias(holder &Holder) int {
	circle := holder.shapes[0] as Circle
	return circle.text.len
}

@[manualfree]
fn alias_of_value(shape Shape) int {
	circle := shape as Circle
	return circle.text.len
}

fn use(mut holder Holder) int {
	mut len := from_pointer(&holder.shape)
	len += from_deref(&holder.shape) + from_mut(mut holder.shape)
	len += from_field(holder) + from_element(holder) + from_loop(holder)
	circle := returned(&holder.shapes[0])
	len += circle.text.len + returned(&holder.shape).name().len + alias(holder)
	len += alias_of_value(holder.shape)
	return len
}

fn check(n int) {
	mut holder := Holder{
		shape:  Shape(new_circle(n))
		shapes: [Shape(new_circle(n))]
	}
	for _ in 0 .. 3 {
		assert use(mut holder) == 10 * n + 2
		// This reuses storage that was freed by mistake.
		other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
		assert other.len == 3
		assert holder.shape.name() == 'c'.repeat(n)
		assert holder.shapes[0].name() == 'c'.repeat(n)
		column := first_column(n) or { panic(err) }
		again := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
		assert again.len == 3
		assert column.name == 'c'.repeat(n)
	}
}

fn run(n int) int {
	column := first_column(n) or { return 0 }
	mut holder := Holder{
		shape: Shape(new_circle(n))
	}
	return column.name.len + from_pointer(&holder.shape) + from_field(holder) +
		alias_of_value(holder.shape)
}

fn main() {
	n := os.args.len + 3
	run(n)
	eprintln('BEGIN')
	mut sum := 0
	for _ in 0 .. 3 {
		sum += run(n)
	}
	eprintln('END')
	assert sum == 3 * run(n)
	check(n)
	println('ok')
}
"

fn test_autofree_interface_cast_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interface_cast_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interface_cast_copy_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
