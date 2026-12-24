import os

// With -autofree, a function can pass on a copy that another function made
// (`return t.find(n)`), return the key of a map loop, or store a copy in a new struct
// (`return Wrap{col: t.columns[0]}`). A field read from such a result frees the result.
const autofree_returned_copy_projection_source = "module main

struct Col {
	name string
	tags []string
}

struct Tab {
	columns []Col
}

fn (t Tab) find(n string) ?Col {
	for col in t.columns {
		if col.name == n {
			return col
		}
	}
	return none
}

fn (t Tab) find2(n string) ?Col {
	return t.find(n)
}

fn (t Tab) find3(n string) !Col {
	return t.find2(n) or { return error('no column') }
}

fn map_key(m map[string]int) ?string {
	for k, _ in m {
		return k
	}
	return none
}

fn map_key_of(m map[string]int, value int) ?string {
	for k, v in m {
		if v == value {
			return k
		}
	}
	return none
}

struct Extra {
	v int
}

// A copy of this struct shares `ex` with its source.
struct ColX {
	cs string
	ex ?&Extra
}

struct TabX {
	columns []ColX
}

struct WrapX {
	col ColX
	n   int
}

fn wrapx_index(t TabX) WrapX {
	return WrapX{
		col: t.columns[0]
		n:   1
	}
}

fn wrapx_loop(t TabX) WrapX {
	for c in t.columns {
		return WrapX{
			col: c
			n:   1
		}
	}
	return WrapX{}
}

fn chained(t Tab) int {
	return (t.find2('a') or { return 0 }).tags.len + (t.find3('a') or { return 0 }).tags.len
}

fn main() {
	t := Tab{[Col{'a'.repeat(1), ['x'.repeat(2)]}]}
	mut n := 0
	eprintln('BEGIN chained')
	for _ in 0 .. 3 {
		n += chained(t)
	}
	eprintln('END chained')
	m := {
		'k'.repeat(4): 1
		'l'.repeat(5): 2
	}
	eprintln('BEGIN key')
	for _ in 0 .. 3 {
		n += (map_key(m) or { return }).len
		n += (map_key_of(m, 2) or { return }).len
	}
	eprintln('END key')
	x := TabX{[ColX{'c'.repeat(3), &Extra{7}}]}
	eprintln('BEGIN index')
	for _ in 0 .. 3 {
		n += wrapx_index(x).col.cs.len
	}
	eprintln('END index')
	eprintln('BEGIN loop')
	for _ in 0 .. 3 {
		n += wrapx_loop(x).col.cs.len
	}
	eprintln('END loop')
	assert t.columns[0].name == 'a' && t.columns[0].tags == ['xx']
	assert m['kkkk'] == 1 && m['lllll'] == 2
	assert x.columns[0].cs == 'ccc'
	ex := x.columns[0].ex or { panic('no extra') }
	assert ex.v == 7
	println('ok \${n}')
}
"

// These results or their sources must stay: a reference in the copy points into storage
// that a handwritten clone() made, or a custom free() releases what it refers to.
const autofree_returned_copy_kept_source = "module main

struct Extra {
	v int
}

struct ColX {
	cs string
	ex ?&Extra
}

// The columns of a clone refer to the `extras` of that clone.
struct TabX {
mut:
	columns []ColX
	extras  []Extra
}

fn (t &TabX) clone() TabX {
	mut copied := TabX{
		extras: [Extra{t.extras[0].v}]
	}
	copied.columns = [ColX{t.columns[0].cs.clone(), unsafe { &copied.extras[0] }}]
	return copied
}

struct WrapX {
	col ColX
	n   int
}

fn wrapx_index(w WrapTab) WrapX {
	return WrapX{
		col: w.tab.columns[0]
		n:   1
	}
}

struct Tables {
	items []TabX
}

struct WrapTab {
	tab TabX
}

fn (t Tables) wrap(i int) WrapTab {
	return WrapTab{
		tab: t.items[i]
	}
}

struct Res {
	s string
}

struct Owner {
	name string
	res  &Res
}

fn (o &Owner) free() {
	unsafe {
		o.name.free()
		o.res.s.free()
		free(o.res)
	}
}

struct Owners {
	items []Owner
}

fn (o Owners) at(i int) !Owner {
	if i < o.items.len {
		return o.items[i]
	}
	return error('no owner')
}

fn (o Owners) at2(i int) !Owner {
	return o.at(i)
}

fn references(x TabX) int {
	mut n := 0
	for _ in 0 .. 3 {
		// The copied column still refers to the extras of the temporary clone.
		kept := wrapx_index(WrapTab{ tab: x.clone() })
		// This reuses the memory of the clone if it was freed.
		filler := [Extra{99}]
		ex := kept.col.ex or { return -1 }
		n += ex.v + filler.len
	}
	return n
}

fn nested_clone(t Tables) int {
	mut n := 0
	for _ in 0 .. 3 {
		columns := t.wrap(0).tab.columns
		filler := [Extra{99}]
		ex := columns[0].ex or { return -1 }
		n += ex.v + filler.len
	}
	return n
}

fn owners(o Owners) int {
	mut n := 0
	for _ in 0 .. 3 {
		n += (o.at2(0) or { return -1 }).name.len
	}
	return n
}

fn main() {
	x := TabX{[ColX{'c'.repeat(3), &Extra{7}}], [Extra{7}]}
	t := Tables{[x.clone()]}
	o := Owners{[Owner{'own'.repeat(1), &Res{'r'.repeat(3)}}]}
	eprintln('BEGIN references')
	a := references(x)
	eprintln('END references')
	eprintln('BEGIN nested')
	b := nested_clone(t)
	eprintln('END nested')
	eprintln('BEGIN owners')
	c := owners(o)
	eprintln('END owners')
	assert a == 24
	assert b == 24
	assert c == 9
	assert o.items[0].name == 'own' && o.items[0].res.s == 'rrr'
	println('ok')
}
"

// A call that only lends its result to `+` must still run before the right operand, for a
// struct with a `&T` field and for a plain one.
const autofree_projection_order_source = "module main

struct Extra {
	v int
}

struct Col {
	name string
	tags []string
	ex   ?&Extra
}

struct Plain {
	name string
	tags []string
}

struct Tab {
	columns []Col
	plains  []Plain
}

struct Wrap {
	col Col
	n   int
}

struct WrapPlain {
	col Plain
	n   int
}

struct Holder {
mut:
	n      int
	cols   []Col
	plains []Plain
}

fn (mut h Holder) count(t Tab) Wrap {
	h.n++
	return Wrap{
		col: t.columns[0]
	}
}

fn (mut h Holder) count_plain(t Tab) WrapPlain {
	h.n++
	return WrapPlain{
		col: t.plains[0]
	}
}

fn (mut h Holder) keep(t Tab) Wrap {
	h.cols << t.columns[0]
	return Wrap{
		col: t.columns[0]
	}
}

fn (mut h Holder) keep_plain(t Tab) WrapPlain {
	h.plains << t.plains[0]
	return WrapPlain{
		col: t.plains[0]
	}
}

fn (mut h Holder) next() int {
	h.n++
	return h.n
}

fn count_ref(mut h Holder, t Tab) string {
	return h.count(t).col.name + '\${h.n}'
}

fn count_plain(mut h Holder, t Tab) string {
	return h.count_plain(t).col.name + '\${h.n}'
}

fn keep_ref(mut h Holder, t Tab) string {
	return h.keep(t).col.name + h.cols[h.cols.len - 1].name
}

fn keep_plain(mut h Holder, t Tab) string {
	return h.keep_plain(t).col.name + h.plains[h.plains.len - 1].name
}

fn nested(mut h Holder, t Tab) string {
	return '\${h.n}' + h.count(t).col.name + '\${h.n}' + h.count_plain(t).col.name + '\${h.n}'
}

fn both(mut h Holder, t Tab) string {
	return h.count(t).col.tags[h.n - 1] + h.count_plain(t).col.tags[h.n - 1]
}

fn numbers(mut h Holder, t Tab) int {
	return h.count(t).col.name.len * 100 + h.next()
}

fn arrays(mut h Holder, t Tab) bool {
	return h.keep(t).col.tags == h.cols[h.cols.len - 1].tags
}

fn main() {
	t := Tab{
		columns: [Col{'a'.repeat(3), ['x'.repeat(2), 'y'.repeat(2), 'z'.repeat(2)], &Extra{7}}]
		plains:  [Plain{'p'.repeat(3), ['q'.repeat(2), 'r'.repeat(2), 's'.repeat(2)]}]
	}
	mut out := []string{}
	mut h := Holder{}
	for _ in 0 .. 3 {
		out << count_ref(mut h, t)
	}
	h.n = 0
	for _ in 0 .. 3 {
		out << count_plain(mut h, t)
	}
	for _ in 0 .. 2 {
		out << keep_ref(mut h, t)
		out << keep_plain(mut h, t)
	}
	h.n = 0
	out << nested(mut h, t)
	h.n = 0
	out << both(mut h, t)
	h.n = 0
	out << numbers(mut h, t).str()
	h.cols.clear()
	out << arrays(mut h, t).str()
	println(out.join(' '))
	assert t.columns[0].name == 'aaa' && t.plains[0].name == 'ppp'
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn allocations(output string) int {
	return output.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
}

fn run_with_traces(name string, code string, jobs string) string {
	root := os.join_path(os.vtmp_dir(), 'autofree_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, code) or { panic(err) }
	os.setenv('VJOBS', jobs, true)
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
		source])
	assert out.exit_code == 0, '${jobs}: ${out.output}'
	return out.output
}

fn test_autofree_returned_copy_projection() {
	for jobs in ['1', '4'] {
		output := run_with_traces('returned_copy_projection', autofree_returned_copy_projection_source,
			jobs)
		assert output.contains('ok 51'), output
		for name in ['chained', 'key', 'index', 'loop'] {
			r := region(output, name)
			allocs := allocations(r)
			assert allocs > 0, output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${output}'
		}
	}
}

fn test_autofree_returned_copy_projection_keeps_shared_storage() {
	for jobs in ['1', '4'] {
		output := run_with_traces('returned_copy_kept', autofree_returned_copy_kept_source, jobs)
		assert output.contains('ok'), output
		for name in ['references', 'nested', 'owners'] {
			// The loops only read their arguments, so they cannot free more than they allocate.
			r := region(output, name)
			assert r.count('free ptr:') <= allocations(r), '${jobs} ${name}: ${output}'
		}
	}
}

fn test_autofree_projection_keeps_operand_order() {
	for jobs in ['1', '4'] {
		output := run_with_traces('projection_order', autofree_projection_order_source, jobs)
		expected := 'aaa1 aaa2 aaa3 ppp1 ppp2 ppp3 aaaaaa pppppp aaaaaa pppppp 0aaa1ppp2 xxrr 302 true'
		assert output.split_into_lines().any(it.trim_space() == expected), '${jobs}: ${output}'
	}
}
