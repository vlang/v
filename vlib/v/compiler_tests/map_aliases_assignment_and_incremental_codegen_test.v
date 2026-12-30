import os
import v.tempname

// The map header no longer carries a `len` field -- the count lives in
// `data->count` -- so C generation has to rewrite every `.len` on a map. It
// matched the bare map type only, and an *alias* of a map fell through to a
// plain field access, so the generated C did not compile:
// `error: no member named 'len' in 'struct map'`.

const map_alias_len_source = 'type Ints = []int
type Simple = map[string]int

fn take(m Simple) int {
	return m.len
}

fn direct_len() {
	a := Ints([1, 2, 3])
	println(a.len)
	mut m := Simple{}
	m["x"] = 1
	m["y"] = 2
	println(m.len)
	println(take(m))
	pm := &m
	println(pm.len)
	s := "abc"
	println(s.len)
}

type Handlers = map[string]fn (Handlers)

fn recursive_len() {
	handlers := Handlers{}
	println(handlers.len)
}
'

fn test_len_through_a_map_alias() {
	exe := collection_program()!
	res := os.exec([exe, 'direct'])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split('\n').map(it.trim_space()) == ['3', '2', '2', '2', '3'], res.output
}

// A map alias whose value type mentions the alias itself has to resolve through
// the same path without recursing forever.
fn test_len_through_a_recursive_map_alias() {
	exe := collection_program()!
	res := os.exec([exe, 'recursive'])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '0', res.output
}

fn test_map_clone_entry_exception_preserves_alias_diagnostics() {
	root := os.join_path(os.temp_dir(), 'v_map_clone_alias_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	header := 'struct Row {
mut:
	cells []int
}

fn borrowed(values map[string]Row) map[string]Row {
	return values
}
'
	values := {
		'nested':             '
fn main() {
	scope := {"old": Row{cells: [1]}}
	mut copy := scope.clone()
	copy["new"] = Row{cells: [2]}
	copy["old"].cells[0] = 9
}
'
		'rebound':            '
fn main() {
	scope := {"old": Row{cells: [1]}}
	mut copy := scope.clone()
	copy = borrowed(scope)
	copy["new"] = Row{cells: [2]}
}
'
		'loop_rebound':       '
fn main() {
	scope := {"old": Row{cells: [1]}}
	mut copy := scope.clone()
	for i in 0 .. 2 {
		copy["new"] = Row{cells: [2]}
		if i == 0 {
			copy = borrowed(scope)
		}
	}
}
'
		'mutable_escape':     '
fn replace_map(mut dst map[string]Row, src map[string]Row) {
	dst = borrowed(src)
}

fn main() {
	scope := {"old": Row{cells: [1]}}
	mut copy := scope.clone()
	replace_map(mut copy, scope)
	copy["new"] = Row{cells: [2]}
}
'
		'alias_delete':       '
type Rows = map[string]Row

fn borrowed_rows(source Rows) Rows {
	return source
}

fn (mut m Rows) delete(other Rows) {
	m = borrowed_rows(other)
}

fn main() {
	source := Rows({"old": Row{cells: [1]}})
	mut copy := source.clone()
	copy.delete(source)
	copy["new"] = Row{cells: [2]}
}
'
		'user_clone':         '
struct Holder {
	values map[string]Row
}

fn (holder Holder) clone() map[string]Row {
	return holder.values
}

fn main() {
	holder := Holder{values: {"old": Row{cells: [1]}}}
	mut copy := holder.clone()
	copy["new"] = Row{cells: [2]}
}
'
		'closure_rebind':     '
fn main() {
	scope := {"old": Row{cells: [1]}}
	mut copy := scope.clone()
	fill := fn [mut copy] () {
		copy["closure"] = Row{cells: [3]}
	}
	fill()
	copy = borrowed(scope)
	copy["new"] = Row{cells: [2]}
}
'
		'shadowed_recursion': '
fn reset(mut dst map[string]Row, src map[string]Row) {
	dst = borrowed(src)
}

fn recursive_name(mut dst map[string]Row, src map[string]Row) {
	recursive_name := reset
	recursive_name(mut dst, src)
}

fn main() {
	scope := {"old": Row{cells: [1]}}
	mut copy := scope.clone()
	recursive_name(mut copy, scope)
	copy["old"] = Row{cells: [42]}
}
'
	}
	fields := {
		'field_branch':             '
struct Ctx {
mut:
	values map[string]Row
}

fn update(ctx Ctx, fresh bool) {
	mut copy := ctx
	if fresh {
		copy.values = ctx.values.clone()
	}
	copy.values["new"] = Row{cells: [2]}
}

fn main() {
	update(Ctx{}, true)
}
'
		'field_loop':               '
struct Ctx {
mut:
	values map[string]Row
}

fn update(ctx Ctx) {
	mut copy := ctx
	copy.values = ctx.values.clone()
	for i in 0 .. 2 {
		copy.values["new"] = Row{cells: [2]}
		if i == 0 {
			copy = ctx
		}
	}
}

fn main() {
	update(Ctx{})
}
'
		'field_alias':              '
struct Ctx {
mut:
	values map[string]Row
}

fn update(ctx Ctx) {
	mut copy := ctx
	mut p := &copy
	copy.values = ctx.values.clone()
	p.values = borrowed(ctx.values)
	copy.values["new"] = Row{cells: [2]}
}

fn main() {
	update(Ctx{})
}
'
		'field_prior_alias_escape': '
struct Ctx {
mut:
	values map[string]Row
}

fn reset(mut dst Ctx, src Ctx) {
	dst = src
}

fn update(ctx Ctx) {
	mut copy := ctx
	mut alias := &copy
	copy.values = ctx.values.clone()
	reset(mut alias, ctx)
	copy.values["old"] = Row{cells: [42]}
}

fn main() {
	update(Ctx{values: {"old": Row{cells: [1]}}})
}
'
		'field_escape':             '
struct Ctx {
mut:
	values map[string]Row
}

fn reset(mut dst Ctx, src Ctx) {
	dst = src
}

fn update(ctx Ctx) {
	mut copy := ctx
	copy.values = ctx.values.clone()
	reset(mut copy, ctx)
	copy.values["new"] = Row{cells: [2]}
}

fn main() {
	update(Ctx{})
}
'
	}
	check_map_clone_alias_batch(os.join_path(root, 'values'), header, values, 'copy')
	check_map_clone_alias_batch(os.join_path(root, 'fields'), header, fields, 'copy.values')
}

fn check_map_clone_alias_batch(root string, header string, cases map[string]string, alias string) {
	mut imports := []string{cap: cases.len}
	mut calls := []string{cap: cases.len}
	for name, body in cases {
		dir := os.join_path(root, name)
		os.mkdir_all(dir) or { panic(err) }
		source := 'module ${name}\n\n' + header + body.replace_once('\nfn main()', '\npub fn exercise()')
		os.write_file(os.join_path(dir, '${name}.v'), source) or { panic(err) }
		imports << 'import ${name}'
		calls << '\t${name}.exercise()'
	}
	main := os.join_path(root, 'main.v')
	os.write_file(main, 'module main\n\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n') or {
		panic(err)
	}
	result := os.exec([@VEXE, '-nocache', '-b', 'c', '-o', os.join_path(root, 'program'), main])
	assert result.exit_code != 0, result.output
	mut errors := map[string][]string{}
	for line in result.output.split_into_lines() {
		location, message := line.split_once(': error: ') or { continue }
		file := os.file_name(location.all_before_last(':').all_before_last(':'))
		errors[file] << message
	}
	for name, _ in cases {
		target := if name == 'nested' { 'copy["old"].cells' } else { alias }
		expected := '`${target}` aliases mutable data from an immutable value'
		assert errors['${name}.v'].any(it.starts_with(expected)), '${name}: ${result.output}'
	}
}

// A builtin that builds a new collection is not a window onto the one it was called
// on. The alias analysis could not read those declarations -- they live in `builtin`
// -- and an unreadable body is otherwise assumed to pass every argument through, so
// an array built by `map` out of an immutable struct's field was reported as aliasing
// that field and writing to it was rejected.

fn fresh_builtin_fixture_dir() string {
	root := os.join_path(os.vtmp_dir(), 'v_fresh_builtin_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	return root
}

fn fresh_builtin_write_case(root string, name string, source string) {
	dir := os.join_path(root, name)
	os.mkdir(dir) or { panic(err) }
	os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n\n' + source) or { panic(err) }
}

fn fresh_builtin_compile(root string) os.Result {
	return os.exec([@VEXE, '-nocache', root, '-b', 'c', '-o', os.join_path(root, 'prog')])
}

struct FreshBuiltinCase {
	name     string
	source   string
	expected []string
}

struct FreshBuiltinRejection {
	name      string
	source    string
	statement string
}

const collection_copy_cases = [
	FreshBuiltinCase{'copied_widths', 'struct Table {
	widths []int
}

fn mapped(t Table) []int {
	return t.widths.map(it + 0)
}

fn filtered(t Table) []int {
	return t.widths.filter(it > 0)
}

fn cloned(t Table) []int {
	return t.widths.clone()
}

fn repeated(t Table) []int {
	return t.widths.repeat(1)
}

fn main() {
	t := Table{ widths: [1, 2, 3] }
	mut a := mapped(t)
	a[0] = 9
	mut b := filtered(t)
	b[0] = 9
	mut c := cloned(t)
	c[0] = 9
	mut d := repeated(t)
	d[0] = 9
	println(t.widths)
	println(a[0])
	println(b[0])
	println(c[0])
	println(d[0])
}
', ['[1, 2, 3]', '9', '9', '9', '9']},
	// The exemption still holds where the elements really do carry nothing shareable.
	// A string is copied whole and shares nothing that can be written through it.
	FreshBuiltinCase{'flat_elements', 'enum Colour {
	red
	green
}

struct Names {
	names   []string
	colours []Colour
}

fn picked(n Names) []string {
	return n.names.filter(it.len > 0)
}

fn shades(n Names) []Colour {
	return n.colours.clone()
}

fn main() {
	n := Names{ names: ["a", "b"], colours: [Colour.red] }
	mut p := picked(n)
	p[0] = "z"
	mut c := shades(n)
	c[0] = .green
	println(n.names)
	println(n.colours)
}
', ["['a', 'b']", '[red]']},
	// `map` does not copy the receiver's elements, it makes new ones out of a callback,
	// so what that callback makes is what decides. Counting the cells of every row hands
	// back numbers, which carry nothing, however much the rows themselves carry.
	FreshBuiltinCase{'mapped_counts', 'struct Row {
mut:
	cells []int
}

struct Table {
	rows []Row
}

fn counted(t Table) []int {
	return t.rows.map(it.cells.len)
}

fn main() {
	t := Table{ rows: [Row{ cells: [1, 2, 3] }] }
	mut counts := counted(t)
	counts[0] = 9
	println(t.rows[0].cells)
	println(counts)
}
', ['[1, 2, 3]', '[9]']},
	// `keys` hands back one side of a map, so only that side is in what comes out: the
	// arrays on the other side never appear in it.
	FreshBuiltinCase{'map_keys', 'struct Holder {
	m map[string][]int
}

fn names(h Holder) []string {
	return h.m.keys()
}

fn main() {
	mut mm := map[string][]int{}
	mm["a"] = [1, 2, 3]
	h := Holder{ m: mm }
	mut k := names(h)
	k[0] = "z"
	println(h.m.keys())
	println(k)
}
', ["['a']", "['z']"]},
	// A callback can be written as an `it` expression, as a lambda, or as a function
	// value, and what `map` makes is the callback's result in every one of them. Resolving
	// the argument itself answers `fn (int) int` for the latter two, which carries no
	// useful answer about the elements, so the callback has to be read for its result.
	FreshBuiltinCase{'callback_forms', 'struct Table {
	widths []int
}

fn doubled(n int) int {
	return n * 2
}

fn via_it(t Table) []int {
	return t.widths.map(it + 1)
}

fn via_lambda(t Table) []int {
	return t.widths.map(fn (n int) int {
		return n
	})
}

fn via_fn_value(t Table) []int {
	return t.widths.map(doubled)
}

fn main() {
	t := Table{ widths: [1, 2, 3] }
	mut a := via_it(t)
	a[0] = 9
	mut b := via_lambda(t)
	b[0] = 9
	mut c := via_fn_value(t)
	c[0] = 9
	println(t.widths)
	println(a[0])
	println(b[0])
	println(c[0])
}
', ['[1, 2, 3]', '9', '9', '9']},
]

const collection_root = os.join_path(os.vtmp_dir(), 'v_collection_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(collection_root) or {}
}

// Build on first use so any test can run alone. Keep the length checks in main
// and the copy cases in their own modules, where their type names can overlap.
fn collection_program() !string {
	root := collection_root
	exe := os.join_path(root, 'prog' + $if windows { '.exe' } $else { '' })
	if os.is_file(exe) {
		return exe
	}
	os.mkdir_all(root)!
	mut imports := []string{cap: collection_copy_cases.len}
	mut calls := []string{cap: collection_copy_cases.len}
	for case in collection_copy_cases {
		fresh_builtin_write_case(root, case.name, case.source.replace_once('\nfn main()',
			'\npub fn exercise()'))
		imports << 'import ${case.name}'
		calls << "\t\t'${case.name}' { ${case.name}.exercise() }"
	}
	os.write_file(os.join_path(root, 'main.v'), "module main

${imports.join('\n')}

${map_alias_len_source}
fn main() {
	match arguments()[1] {
		'direct' { direct_len() }
		'recursive' { recursive_len() }
${calls.join('\n')}
		else { panic('unknown fixture') }
	}
}
")!
	compile := fresh_builtin_compile(root)
	assert compile.exit_code == 0, compile.output
	return exe
}

fn test_collection_copies() {
	exe := collection_program()!
	for case in collection_copy_cases {
		run := os.exec([exe, case.name])
		assert run.exit_code == 0, '${case.name}: ${run.output}'
		lines := run.output.trim_space().split('\n').map(it.trim_space())
		assert lines == case.expected, '${case.name}: ${run.output}'
	}
}

fn test_collection_aliases() {
	cases := [
		// The real thing is still caught: a function that hands back the field itself gives
		// out a window onto it, and writing through that writes into the immutable value.
		FreshBuiltinRejection{'returned_field', 'struct Table {
	widths []int
}

fn borrowed(t Table) []int {
	if t.widths.len > 0 {
		return t.widths
	}
	return []int{}
}

fn main() {
	t := Table{ widths: [1, 2, 3] }
	mut a := borrowed(t)
	a[0] = 9
	println(t.widths)
}
', '\ta[0] = 9'},
		// The exemption is for the builtins themselves, not for the names they go by. A
		// method of one's own called `clone` is read like any other, so handing back the
		// receiver's own array through it is still a window onto an immutable value.
		FreshBuiltinRejection{'shadowed_clone', 'struct Table {
	widths []int
}

fn (t Table) clone() []int {
	return t.widths
}

fn (t Table) map_values() []int {
	return t.widths
}

fn borrowed(t Table) []int {
	return t.clone()
}

fn main() {
	t := Table{ widths: [1, 2, 3] }
	mut a := borrowed(t)
	a[0] = 9
	println(t.widths)
}
', '\ta[0] = 9'},
		// `reverse` is not one of them. The builtin hands the receiver straight back when
		// there are fewer than two elements to turn around, so what it returns can be a
		// window onto an immutable value and has to stay in the analysis.
		FreshBuiltinRejection{'short_reverse', 'struct Table {
	widths []int
}

fn reversed(t Table) []int {
	return t.widths.reverse()
}

fn main() {
	t := Table{ widths: [1] }
	mut a := reversed(t)
	a[0] = 9
	println(t.widths)
}
', '\ta[0] = 9'},
		// Building a new collection copies the elements across, and a copied element is only
		// a copy as deep as the element goes: a struct with an array field is copied with the
		// array's header, and the two then share the data behind it. So the new outer array
		// is fresh while what is reachable through its elements is not.
		FreshBuiltinRejection{'copied_nested_rows', 'struct Row {
mut:
	cells []int
}

struct Table {
	rows []Row
}

fn picked(t Table) []Row {
	return t.rows.filter(true)
}

fn main() {
	t := Table{ rows: [Row{ cells: [1, 2, 3] }] }
	mut rows := picked(t)
	rows[0].cells[0] = 9
	println(t.rows[0].cells)
}
', '\trows[0].cells[0] = 9'},
		// The same callback handing the element straight back does carry what the element
		// carries, and that is still a window onto the rows it was called on.
		FreshBuiltinRejection{'identity_map', 'struct Row {
mut:
	cells []int
}

struct Table {
	rows []Row
}

fn picked(t Table) []Row {
	return t.rows.map(it)
}

fn main() {
	t := Table{ rows: [Row{ cells: [1, 2, 3] }] }
	mut rows := picked(t)
	rows[0].cells[0] = 9
	println(t.rows[0].cells)
}
', '\trows[0].cells[0] = 9'},
	]
	root := fresh_builtin_fixture_dir()
	defer { os.rmdir_all(root) or {} }
	mut imports := []string{cap: cases.len}
	for case in cases {
		fresh_builtin_write_case(root, case.name, case.source)
		imports << 'import ${case.name} as _'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n${imports.join('\n')}\n\nfn main() {}\n') or {
		panic(err)
	}
	compile := fresh_builtin_compile(root)
	assert compile.exit_code != 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	errors := compile.output.split_into_lines().filter(it.contains(': error: '))
	for case in cases {
		source_index := case.source.split_into_lines().index(case.statement)
		assert source_index >= 0, case.statement
		// The module declaration adds two lines to the original fixture.
		location := '${case.name}.v:${source_index + 3}:'
		assert errors.any(it.contains(location)
			&& it.contains('aliases mutable data from an immutable value')), '${case.name}: ${compile.output}'
	}
}

fn test_heap_map_nested_struct_assignment_in_mut_receiver() {
	root := os.join_path(os.vtmp_dir(), 'heap_map_nested_assignment_${os.getpid()}')
	os.mkdir_all(root)!
	previous_cache := os.getenv_opt('V3CACHE')
	defer {
		if previous := previous_cache {
			os.setenv('V3CACHE', previous, true)
		} else {
			os.unsetenv('V3CACHE')
		}
		os.rmdir_all(root) or {}
	}
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	source := os.join_path(root, 'main.v')
	os.write_file(source, "struct Task {
	id string
}

@[heap]
struct Item {
mut:
	task Task
}

@[heap]
struct Box {
mut:
	items []Item
}

fn (mut m map[string]Box) keep_tasks(key string, old []Item) {
	for i, it in old {
		m[key].items[i].task = it.task
	}
}

fn main() {
	mut m := map[string]Box{}
	m['a'] = Box{
		items: [Item{}]
	}
	m.keep_tasks('a', [Item{
		task: Task{'t1'}
	}])
	println(m['a'].items[0].task.id)
}
")!
	output := os.join_path(root, 'app')
	uncached_output := os.join_path(root, 'app_uncached')
	uncached_job := spawn os.exec([@VEXE, '-o', uncached_output, '-nocache', source])
	normal := os.exec([@VEXE, '-o', output, source])
	uncached := uncached_job.wait()
	check_heap_map_assignment(normal, output)
	check_heap_map_assignment(uncached, uncached_output)
	serial := os.exec([@VEXE, '-o', output, '-no-parallel', source])
	check_heap_map_assignment(serial, output)
}

fn check_heap_map_assignment(result os.Result, output string) {
	assert result.exit_code == 0, result.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 't1', run.output
}

fn test_pointer_map_index_is_preserved_in_multi_return_lvalue() {
	root := os.join_path(os.vtmp_dir(), 'v_pointer_map_lvalue_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v_pointer_map_lvalue.v')
	bin := os.join_path(root, 'v_pointer_map_lvalue_program')

	os.write_file(src, "fn pair() ([]int, int) {
	return [7], 9
}

struct Inner {
mut:
	values []int
}

struct Item {
	Inner
}

struct NestedItem {
mut:
	inner Inner
}

struct MapState {
mut:
	values map[string]int
}

struct MapOwner {
mut:
	state MapState
}

fn (mut owner MapOwner) current_state() &MapState {
	return &owner.state
}

struct Link {
	value int
}

struct Holder {
	link &Link
}

fn (link &Link) read() int {
	return link.value
}

fn (holder &Holder) read_link() int {
	return holder.link.read()
}

fn update(m_ref &map[string][]int, ch chan []int) int {
	mut x := 0
	unsafe {
		m_ref['key'], x = pair()
		select {
			m_ref['key'] = <-ch {}
		}
		m_ref['key'] << 11
	}
	return x
}

fn main() {
	mut values := {
		'key': [1]
	}
	ch := chan []int{cap: 1}
	ch <- [13]
	x := update(&values, ch)
	mut items := map[string]Item{}
	items['key'].values << 17
	assert items['key'].values == [17]
	mut nested := map[string]NestedItem{}
	nested['key'].inner.values << 23
	assert nested['key'].inner.values == [23]
	mut owner := MapOwner{}
	for i in 0 .. 100 {
		owner.current_state().values[i.str()] = i
	}
	assert owner.state.values.len == 100
	assert owner.state.values['99'] == 99
	link := &Link{
		value: 7
	}
	holder := Holder{
		link: link
	}
	assert holder.read_link() == 7
	println('\${values['key'][0] + values['key'][1]}:\${x}')
}
") or {
		panic(err)
	}
	compile := os.exec([@VEXE, '-nocache', '-no-parallel', '-keepc', '-b', 'c', src, '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '24:9', run.output

	generated := os.read_file(bin + '.c') or { panic(err) }
	compact := generated.replace('\t', '').replace(' ', '').replace('\n', '')
	assert compact.contains('map__get_or_set(m_ref,'), generated
	assert compact.contains('.Inner.values'), generated
	assert compact.contains('map__get_or_set(&nested,'), generated
	assert !compact.contains('(m_ref)[_s'), generated
}

const fallback_reason = 'external C inputs cannot be assigned to cache units'
const marker_reason = 'native C inputs that an earlier build with these arguments found after parsing'

fn build_native_input_fixture(name string, source string, expected string, flags []string) (string, string) {
	root := os.join_path(os.vtmp_dir(), 'native_input_marker_${name}_${os.getpid()}')
	scratch := os.join_path(root, 'vtmp')
	os.mkdir_all(scratch) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	main := os.join_path(root, 'main.v')
	output := os.join_path(root, 'program')
	os.write_file(main, source) or { panic(err) }
	args := ['env', 'VTMP=${scratch}', 'V3CACHE=${os.join_path(root, 'cache')}',
		'VMODULES=${os.join_path(root, 'modules')}', 'VFLAGS=', 'VOSARGS=',
		'V3_DISABLE_UNCHANGED_BUILD_CACHE=1', 'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE=1',
		'V3_CACHE_TRACE=1', @VEXE, '-cc', 'tcc', ...flags, '-o', output, main]
	mut traces := []string{cap: 2}
	for _ in 0 .. 2 {
		build := os.exec(args)
		assert build.exit_code == 0, build.output
		run := os.exec([output])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == expected, run.output
		traces << build.output
	}
	return traces[0], traces[1]
}

fn test_a_shipped_native_input_restarts_only_the_first_build() {
	$if macos || linux {
		// This header is shipped with V and has no module-cache ownership contract.
		first, second := build_native_input_fixture('fallback', '#include "@VEXEROOT/vlib/v/compiler_tests/testdata/vexeroot_insert.h"
fn C.v_vexeroot_insert_value() int
fn main() { println(C.v_vexeroot_insert_value()) }
', '37', [])
		assert first.contains(fallback_reason), first
		assert first.contains('vexeroot_insert.h'), first
		assert !first.contains(marker_reason), first
		assert second.contains(marker_reason), second
		assert !second.contains(fallback_reason), second
	}
}

fn test_cmdexec_native_interface_reuses_the_module_cache() {
	$if macos || linux {
		first, second := build_native_input_fixture('cmdexec', "import v.cmdexec
fn main() { println(cmdexec.run('true', []string{}).exit_code) }
", '0', ['-show-timings'])
		for trace in [first, second] {
			assert !trace.contains(fallback_reason), trace
			assert !trace.contains(marker_reason), trace
		}
		assert second.split_into_lines().any(it.trim_space().starts_with('.vh files: ')
			&& it.contains('/cmdexec_')), second
	}
}

fn test_incremental_cache_synthesizes_recursive_struct_equality() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'incremental_recursive_struct_equality_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	source := 'module main
struct Node {
 name string
 children []Node
}
fn equal(left Node, right Node) bool {
 _ = left
 _ = right
 return false
}
fn main() {
 left := Node{name: "root", children: [Node{name: ["le", "af"].join("")}]}
 right := Node{name: "root", children: [Node{name: ["l", "eaf"].join("")}]}
 println(equal(left, right))
}
'
	os.write_file(path, source)!
	cache := os.join_path(root, 'cache')
	for phase in ['cold', 'warm'] {
		output := os.join_path(root, phase)
		// Explicit -b c disables module caching; the implicit C backend with an
		// explicit C compiler exercises the incremental cache instead.
		build := os.exec(['env', '-u', 'VEXE', '-u', 'VFLAGS', 'V3CACHE=${cache}', @VEXE, '-cc',
			'clang', '-show-timings', '-o', output, path])
		assert build.exit_code == 0, '${phase}: ${build.output}'
		run := os.exec([output])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'false', run.output
	}
	os.write_file(path, source.replace(' _ = left\n _ = right\n return false',
		' return left == right'))!
	for phase in ['incremental', 'warm_equality'] {
		output := os.join_path(root, phase)
		build := os.exec(['env', '-u', 'VEXE', '-u', 'VFLAGS', 'V3CACHE=${cache}', @VEXE, '-cc',
			'clang', '-show-timings', '-o', output, path])
		assert build.exit_code == 0, '${phase}: ${build.output}'
		if phase == 'incremental' {
			assert build.output.contains('transform (incremental)'), build.output
			assert build.output.contains('cgen (incremental)'), build.output
		}
		run := os.exec([output])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'true', run.output
	}
}
