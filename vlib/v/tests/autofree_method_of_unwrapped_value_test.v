import os

// With -autofree, a method of a variant can return the new string of a method of a value that an `if`
// guard or an `or` block unwraps, or of an element. The caller must free it.
const autofree_method_of_unwrapped_value_source = "import os

struct Val {
	n int
}

fn (v Val) text() string {
	return 'v \${v.n}'
}

struct View {
	s string
}

// The result shares the string of the view.
fn (v View) text() string {
	return unsafe { v.s }
}

fn find(params map[string]Val, name string) ?Val {
	return params[name] or { return none }
}

struct Guard {
	x int
}

fn (e Guard) text(params map[string]Val) string {
	if value := params['a'] {
		return value.text()
	}
	return 'n'
}

struct Direct {
	x int
}

fn (e Direct) text(params map[string]Val) string {
	return (params['a'] or { Val{} }).text()
}

struct Local {
	x int
}

fn (e Local) text(params map[string]Val) string {
	value := params['a'] or { return 'none' }
	return value.text()
}

struct Plain {
	x int
}

fn (e Plain) text(params map[string]Val) string {
	value := params['a']
	return value.text()
}

struct Call {
	x int
}

fn (e Call) text(params map[string]Val) string {
	if value := find(params, 'a') {
		return value.text()
	}
	return 'n'
}

struct Element {
	x int
	list []Val
}

fn (e Element) text(params map[string]Val) string {
	value := e.list[0]
	return value.text()
}

struct View2 {
	x int
	views map[string]View
}

fn (e View2) text(params map[string]Val) string {
	if view := e.views['a'] {
		return view.text()
	}
	return 'n'
}

struct Mixed {
	x int
	views map[string]View
}

fn (e Mixed) text(params map[string]Val) string {
	if value := e.views['a'] {
		if value.s.len > 90 {
			return value.text()
		}
	}
	value := params['a'] or { Val{} }
	return value.text()
}

type Expr = Guard | Direct | Local | Plain | Call | Element | Mixed

fn (e Expr) text(params map[string]Val) string {
	return match e {
		Guard { e.text(params) }
		Direct { e.text(params) }
		Local { e.text(params) }
		Plain { e.text(params) }
		Call { e.text(params) }
		Element { e.text(params) }
		Mixed { e.text(params) }
	}
}

type Other = Plain | View2

fn (o Other) text(params map[string]Val) string {
	return match o {
		Plain { o.text(params) }
		View2 { o.text(params) }
	}
}

fn main() {
	view := View{'view '.repeat(os.args.len + 1)}
	params := {
		'a': Val{1234}
	}
	views := {
		'a': view
	}
	exprs := [Expr(Guard{}), Direct{}, Local{}, Plain{}, Call{}, Element{
		list: [Val{5678}]
	}, Mixed{
		views: views
	}]
	mut total := 0
	eprintln('BEGIN')
	for _ in 0 .. 3 {
		for e in exprs {
			t := '[\${e.text(params)}]'
			total += t.len
		}
	}
	eprintln('END')
	assert total == 168
	kept := Other(View2{
		views: views
	})
	for _ in 0 .. 3 {
		assert '[\${kept.text(params)}]' == '[view view ]'
	}
	more := ['x'.repeat(10), 'y'.repeat(10)]
	assert more.len == 2
	assert kept.text(params) == 'view view '
	assert view.s == 'view view '
	println('ok')
}
"

fn test_autofree_frees_the_string_of_a_method_of_an_unwrapped_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_method_of_unwrapped_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_method_of_unwrapped_value_source) or { panic(err) }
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
