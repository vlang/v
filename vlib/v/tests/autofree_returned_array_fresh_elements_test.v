import os

// A function that builds a local array with `<<` and returns it returns an owned
// array when the array owns every appended element alone. Then its callers free the
// array and its elements, whatever order the functions are checked in.
const autofree_new_elements_source = "struct Col {
	name     string
	not_null bool
}

struct Tbl {
	cols []Col
}

struct Cond {
	text string
}

// The callers come before the functions they call, so the checker sees each call
// before the body of the called function.
fn use_interp() int {
	a := interp(3)
	return a.len
}

fn use_update(t Tbl) int {
	a := update(t)
	return a.len
}

fn use_guarded() int {
	a := guarded(3)
	return a.len
}

fn use_strs(t Tbl) int {
	a := strs(t.cols)
	return a.len
}

fn interp(n int) []string {
	mut result := []string{cap: n}
	for i in 0 .. n {
		result << 'n\${i}'
	}
	return result
}

fn flag(i int) bool {
	return i % 2 == 0
}

fn update(t Tbl) []Col {
	mut out := []Col{}
	for i in 0 .. t.cols.len {
		out << Col{
			...t.cols[i]
			not_null: flag(i)
		}
	}
	return out
}

fn cond(i int) ?Cond {
	if i < 0 {
		return none
	}
	return Cond{'c\${i}'}
}

fn guarded(n int) []Cond {
	mut out := []Cond{}
	for i in 0 .. n {
		if c := cond(i) {
			out << c
		}
	}
	return out
}

fn strs(cols []Col) []string {
	mut out := []string{}
	for col in cols {
		out << col.name.str()
	}
	return out
}

fn main() {
	t := Tbl{[Col{'a'.repeat(2), false}, Col{'b'.repeat(2), false}]}
	mut n := 0
	eprintln('BEGIN interp')
	n += use_interp()
	eprintln('END interp')
	eprintln('BEGIN update')
	n += use_update(t)
	eprintln('END update')
	eprintln('BEGIN guarded')
	n += use_guarded()
	eprintln('END guarded')
	eprintln('BEGIN strs')
	n += use_strs(t)
	eprintln('END strs')
	assert n == 10
	assert t.cols[1].name == 'bb'
}
"

// Fields and array elements of named values, which an append clones or moves out of
// a local, struct updates of loop values, guard bindings and `or` blocks that leave.
const autofree_copied_elements_source = "struct Factor {
	text string
}

struct Term {
	factor Factor
	next   ?&Term
}

struct KeyCond {
	column string
	value  string
	factor int
}

struct Column {
	name Name
}

struct Name {
	entity string
}

struct Table {
	columns []Column
	names   map[string]string
}

// The callers come before the functions they call.
fn run_key_conds(n int) int {
	a := key_conds(n)
	return a.len
}

fn run_terms(t Term) int {
	a := terms(t)
	return a.len
}

fn run_conds_of(n int) int {
	a := conds_of(n)
	return a.len
}

fn run_guards(n int) int {
	a := guards(n)
	return a.len
}

fn run_column_names(t Table) int {
	a := t.column_names()
	return a.len
}

fn run_twice(t Table) int {
	a := twice(t)
	return a.len
}

// A field of a local copy, which moves to the next term.
fn terms(t Term) []Factor {
	mut out := []Factor{}
	mut term := t
	for {
		out << term.factor
		next := term.next or { break }
		term = *next
	}
	return out
}

fn key_cond(i int) ?KeyCond {
	if i < 0 {
		return none
	}
	return KeyCond{
		column: 'c\${i}'
		value:  'v'.repeat(i + 1)
	}
}

fn key_conds(n int) []KeyCond {
	mut out := []KeyCond{}
	for i in 0 .. n {
		out << key_cond(i) or { continue }
	}
	return out
}

// A struct update of a loop value over a local array.
fn conds_of(n int) []KeyCond {
	found := key_conds(n)
	mut out := []KeyCond{}
	for i, c in found {
		out << KeyCond{
			...c
			factor: i
		}
	}
	return out
}

// Guard bindings, in an `if` and an `else if`.
fn guards(n int) []KeyCond {
	mut out := []KeyCond{}
	for i in 0 .. n {
		if c := key_cond(i - 1) {
			out << c
		} else if c := key_cond(i) {
			out << c
		}
	}
	return out
}

// A string field of an element of a field of the receiver.
fn (t Table) column_names() []string {
	mut out := []string{}
	for i in 0 .. t.columns.len {
		out << t.columns[i].name.entity
	}
	return out
}

// The same field twice.
fn twice(t Table) []string {
	mut out := []string{}
	out << t.columns[0].name.entity
	out << t.columns[0].name.entity
	return out
}

fn main() {
	t := Table{
		columns: [Column{Name{'x'.repeat(2)}}, Column{Name{'y'.repeat(2)}}]
		names:   {
			'a': 'p'.repeat(2)
			'b': 'q'.repeat(2)
		}
	}
	last := &Term{Factor{'f'.repeat(2)}, none}
	first := Term{Factor{'g'.repeat(2)}, last}
	mut n := 0
	eprintln('BEGIN terms')
	n += run_terms(first)
	eprintln('END terms')
	eprintln('BEGIN key_conds')
	n += run_key_conds(3)
	eprintln('END key_conds')
	eprintln('BEGIN conds_of')
	n += run_conds_of(3)
	eprintln('END conds_of')
	eprintln('BEGIN guards')
	n += run_guards(3)
	eprintln('END guards')
	eprintln('BEGIN column_names')
	n += run_column_names(t)
	eprintln('END column_names')
	eprintln('BEGIN twice')
	n += run_twice(t)
	eprintln('END twice')
	assert n == 3 + 2 + 3 + 3 + 2 + 2
	assert t.columns[0].name.entity == 'xx'
	assert t.names['b'] == 'qq'
	assert first.factor.text == 'gg'
	assert last.factor.text == 'ff'
	println('ok')
}
"

// Shared elements: each named value must be dropped once, and a value appended from a
// borrowed element must be a copy of it.
const autofree_shared_elements_source = "@[has_globals]
module main

__global named_frees int

struct Named {
	name string
}

fn (n &Named) free() {
	unsafe {
		named_frees++
		eprintln('drop \${voidptr(n.name.str)}')
		n.name.free()
	}
}

// -autofree only copies a value with a custom free() out of borrowed storage (the
// element that `first` returns) through its own clone().
fn (n &Named) clone() Named {
	return Named{n.name.clone()}
}

struct Box {
	items []Named
}

fn run_guard_borrowed(b &Box) int {
	e := guard_borrowed(b)
	return e.len
}

fn run_assoc_local() int {
	e := assoc_local(2)
	return e.len
}

fn run_param_call(v Named) int {
	e := param_call(v)
	return e.len
}

fn first(b &Box) ?Named {
	if b.items.len == 0 {
		return none
	}
	return b.items[0]
}

// The guard binds an element of the box, which the box still owns.
fn guard_borrowed(b &Box) []Named {
	mut out := []Named{}
	if v := first(b) {
		out << v
	}
	return out
}

// The base of the update is a local, not a field or an element.
fn assoc_local(n int) []Named {
	base := Named{'q'.repeat(n)}
	mut out := []Named{}
	out << Named{
		...base
	}
	return out
}

fn same(v Named) Named {
	return v
}

// `same` returns its argument.
fn param_call(v Named) []Named {
	mut out := []Named{}
	out << same(v)
	return out
}

fn main() {
	b := Box{[Named{'a'.repeat(2)}]}
	v := Named{'p'.repeat(2)}
	eprintln('box \${voidptr(b.items[0].name.str)}')
	eprintln('local \${voidptr(v.name.str)}')
	mut n := 0
	n += run_guard_borrowed(&b)
	n += run_assoc_local()
	n += run_param_call(v)
	assert n == 3
	assert b.items[0].name == 'aa'
	assert v.name == 'pp'
	println('ok frees=\${named_frees}')
}
"

// Early returns of an empty array, `reverse_in_place`, a `match` and guards in an
// `else if`, with elements that hold a type with its own free() and clone().
const autofree_early_return_elements_source = "struct Value {
mut:
	text string
}

@[unsafe]
fn (mut v Value) free() {
	unsafe { v.text.free() }
}

fn (v Value) clone() Value {
	return Value{v.text.clone()}
}

struct Test {
	name  string
	value ?Value
}

struct Term {
	factor Test
	term   ?&Term
}

struct Cond {
	expr ?string
	term Term
}

struct KeyCond {
	column string
	value  Value
}

struct Pred {
	left  string
	right string
}

type Pr = Pred | int

fn run_and(c Cond) int {
	factors := and_factors(c)
	return factors.len
}

fn run_keys(p Pr) int {
	conditions := key_conditions(p, false)
	return conditions.len
}

fn and_factors(condition Cond) []Test {
	if _ := condition.expr {
		return []
	}
	mut factors := []Test{}
	mut term := condition.term
	for {
		factors << term.factor
		next := term.term or { break }
		term = *next
	}
	factors.reverse_in_place()
	return factors
}

fn key_condition(a string, b string) ?KeyCond {
	if a.len == 0 {
		return none
	}
	return KeyCond{a.clone(), Value{b.clone()}}
}

fn key_conditions(p Pr, inverse bool) []KeyCond {
	if inverse {
		return []
	}
	predicate := match p {
		Pred { p }
		else { return [] }
	}
	mut conditions := []KeyCond{}
	if condition := key_condition(predicate.left, predicate.right) {
		conditions << condition
	} else if condition := key_condition(predicate.right, predicate.left) {
		conditions << condition
	}
	if condition := key_condition(predicate.right, predicate.left) {
		conditions << condition
	}
	return conditions
}

fn main() {
	last := &Term{Test{'a'.repeat(2), Value{'v'.repeat(2)}}, none}
	c := Cond{none, Term{Test{'b'.repeat(2), Value{'w'.repeat(2)}}, last}}
	p := Pr(Pred{'l'.repeat(2), 'r'.repeat(2)})
	mut n := 0
	eprintln('BEGIN and')
	n += run_and(c)
	eprintln('END and')
	eprintln('BEGIN keys')
	n += run_keys(p)
	eprintln('END keys')
	assert n == 4
	assert c.term.factor.name == 'bb'
	assert last.factor.name == 'aa'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn run_traced(name string, src string, flags []string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none']
		args << flags
		args << ['run', source]
		out := os.exec(args)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn assert_regions_free_all(output string, names []string) {
	for name in names {
		r := region(output, name)
		allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
			|| it.starts_with('malloc_noscan')).len
		assert allocs > 0, output
		assert r.count('free ptr:') == allocs, '${name}: ${output}'
	}
}

fn test_autofree_frees_returned_array_of_new_elements() {
	for output in run_traced('autofree_new_elements', autofree_new_elements_source, [
		'-d',
		'trace_free',
		'-d',
		'trace_malloc',
	]) {
		assert_regions_free_all(output, ['interp', 'update', 'guarded', 'strs'])
	}
}

fn test_autofree_frees_returned_array_of_copied_elements() {
	for output in run_traced('autofree_copied_elements', autofree_copied_elements_source, [
		'-d',
		'trace_free',
		'-d',
		'trace_malloc',
	]) {
		assert_regions_free_all(output, ['key_conds', 'terms', 'conds_of', 'guards', 'column_names',
			'twice'])
	}
}

fn test_autofree_frees_returned_array_with_early_returns() {
	for output in run_traced('autofree_early_return_elements', autofree_early_return_elements_source,
		['-d', 'trace_free', '-d', 'trace_malloc']) {
		assert_regions_free_all(output, ['and', 'keys'])
	}
}

fn test_autofree_drops_shared_elements_once() {
	for output in run_traced('autofree_shared_elements', autofree_shared_elements_source, []string{}) {
		lines := output.split_into_lines()
		assert lines.any(it.starts_with('ok ')), output
		box := lines.filter(it.starts_with('box ')).map(it.all_after('box '))
		local := lines.filter(it.starts_with('local ')).map(it.all_after('local '))
		drops := lines.filter(it.starts_with('drop ')).map(it.all_after('drop '))
		assert box.len == 1 && local.len == 1, output
		assert drops.filter(it == box[0]).len <= 1, output
		assert drops.filter(it == local[0]).len <= 1, output
		for i, d in drops {
			assert d !in drops[i + 1..], output
		}
	}
}
