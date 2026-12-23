import arrays.parallel
import os

// -autofree frees the buffers that a local array outgrows only when nothing else
// can refer to them: the array is never copied, sliced, borrowed or captured.
const grow_fixture = "interface Named {
	label() string
}

struct Item {
	name string
	vals []int
}

// Tag owns no heap memory, so boxing a copy of it into an interface cannot
// double free anything; only the array analysis is under test here.
struct Tag {
	id int
}

fn (t Tag) label() string {
	return 'tag!'
}

struct Keeper {
mut:
	item &Item = unsafe { nil }
	num  &int  = unsafe { nil }
}

// These take the element by reference (implicitly, for `&T`) and keep it.
fn keep(mut k Keeper, it &Item) int {
	k.item = it
	return it.name.len
}

fn keep_int(mut k Keeper, p &int) int {
	k.num = p
	return *p
}

fn (mut k Keeper) keep_method(it &Item) int {
	k.item = it
	return it.name.len
}

fn keep_named(mut out []Named, n Named) int {
	out << n
	return n.label().len
}

fn by_value(it Item) int {
	return it.name.len
}

fn by_value_int(x int) int {
	return x
}

fn mk(n int) string {
	return 'v'.repeat(n)
}

fn ints(n int) []int {
	mut a := []int{}
	for i in 0 .. n {
		a << i
		if a.len > 3 {
			a[0] += a[i]
		}
	}
	return a
}

fn strs(n int) int {
	mut out := []string{}
	for i in 0 .. n {
		out << mk(i % 5 + 1)
		println(out[i])
	}
	mut total := 0
	for s in out {
		total += s.len
	}
	return total
}

fn items(n int) []Item {
	mut res := []Item{cap: 1}
	for i in 0 .. n {
		res << Item{
			name: mk(i % 3 + 1)
			vals: [i]
		}
	}
	return res
}

fn copied(n int) int {
	mut a := []int{}
	a << 9
	b := a
	for i in 0 .. n {
		a << i
	}
	return b[0] + a.len
}

fn sliced(n int) int {
	mut a := []int{}
	a << 1
	a << 2
	s := unsafe { a[0..2] }
	for i in 0 .. n {
		a << i
	}
	return s[0] + s[1] + a.len
}

fn element_kept(n int) int {
	mut a := []Item{}
	a << Item{
		name: mk(3)
	}
	first := a[0]
	for i in 0 .. n {
		a << Item{
			name: mk(i % 3 + 1)
		}
	}
	return first.name.len + a.len
}

fn self_push(n int) int {
	mut a := []Item{}
	a << Item{
		name: mk(2)
	}
	for _ in 0 .. n {
		a << a[0]
	}
	return a.len
}

fn grown_in_loop(n int) int {
	mut a := []int{}
	a << 1
	for v in a {
		if a.len < n {
			a << v
		}
	}
	return a.len
}

fn captured(n int) int {
	mut a := []int{}
	a << 1
	f := fn [a] () int {
		return a[0]
	}
	for i in 0 .. n {
		a << i
	}
	return f() + a.len
}

fn ref_arg(mut k Keeper, n int) int {
	mut a := []Item{}
	a << Item{
		name: mk(2)
	}
	x := keep(mut k, a[0])
	for i in 0 .. n {
		a << Item{
			name: mk(i % 3 + 1)
		}
	}
	return x + k.item.name.len + a.len
}

fn ref_int_arg(mut k Keeper, n int) int {
	mut a := []int{}
	a << 5
	x := keep_int(mut k, a[0])
	for i in 0 .. n {
		a << i
	}
	return x + *k.num + a.len
}

fn ref_method_arg(mut k Keeper, n int) int {
	mut a := []Item{}
	a << Item{
		name: mk(3)
	}
	x := k.keep_method(a[0])
	for i in 0 .. n {
		a << Item{
			name: mk(i % 3 + 1)
		}
	}
	return x + k.item.name.len + a.len
}

fn interface_arg(mut out []Named, n int) int {
	mut a := []Tag{}
	a << Tag{
		id: 4
	}
	x := keep_named(mut out, a[0])
	for i in 0 .. n {
		a << Tag{
			id: i
		}
	}
	return x + out[0].label().len + a.len
}

fn value_args(n int) int {
	mut a := []Item{}
	mut b := []int{}
	a << Item{
		name: mk(5)
	}
	b << 5
	x := by_value(a[0]) + by_value_int(b[0])
	for i in 0 .. n {
		a << Item{
			name: mk(i % 3 + 1)
		}
		b << i
	}
	return x + a.len + b.len
}

// Arrays declared in nested blocks are analysed within their own block.
fn nested_loop(n int) int {
	mut total := 0
	for r in 0 .. 3 {
		mut row := []int{}
		for i in 0 .. n + r {
			row << i
		}
		total += row.len + row[n - 1]
	}
	return total
}

fn nested_return(n int) []string {
	if n > 0 {
		mut out := []string{}
		for i in 0 .. n {
			out << mk(i % 3 + 1)
		}
		return out
	}
	return []string{}
}

fn nested_kept(n int) int {
	mut rows := [][]int{}
	for r in 0 .. 3 {
		mut row := []int{}
		row << r
		rows << row
		for i in 0 .. n {
			row << i
		}
	}
	return rows[0][0] + rows[1][0] + rows[2][0] + rows.len
}

fn main() {
	mut r := ints(100)
	kept := r
	r << 1
	println(kept.len + r.len)
	println(strs(40))
	println(items(50)[49].name)
	println(copied(100))
	println(sliced(100))
	println(element_kept(100))
	println(self_push(100))
	println(grown_in_loop(100))
	println(captured(100))
	mut k := Keeper{}
	println(ref_arg(mut k, 100))
	println(ref_int_arg(mut k, 100))
	println(ref_method_arg(mut k, 100))
	mut named := []Named{}
	println(interface_arg(mut named, 100))
	println(value_args(100))
	println(nested_loop(100))
	println(nested_return(100).len)
	println(nested_kept(100))
}
"

fn c_fn_body(c string, name string) string {
	for line_start in [' main__${name}(', '*main__${name}('] {
		mut from := 0
		for {
			idx := c.index_after(line_start, from) or { break }
			line_end := c.index_after('\n', idx) or { break }
			if c[idx..line_end].trim_space().ends_with('{') {
				body_end := c.index_after('\n}\n', line_end) or { break }
				return c[line_end..body_end]
			}
			from = line_end
		}
	}
	assert false, 'no C definition of main.${name}'
	return ''
}

fn test_autofree_frees_outgrown_buffers_of_unshared_local_arrays() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_grow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, grow_fixture)!
	c_file := os.join_path(root, 'main.c')
	output := os.join_path(root, 'app')
	results := parallel.amap([c_file, output], fn [source] (target string) os.Result {
		return os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-o', target, source])
	}, workers: 2)
	gen, build := results[0], results[1]
	assert gen.exit_code == 0, gen.output
	c := os.read_file(c_file)!
	for name, array_name in {
		'ints':          'a'
		'strs':          'out'
		'items':         'res'
		'value_args':    'b'
		'nested_loop':   'row'
		'nested_return': 'out'
	} {
		body := c_fn_body(c, name)
		assert body.contains('array__own_grown_buffers(&${array_name})'), '${name}:\n${body}'
		if name in ['ints', 'items', 'nested_return'] {
			// Returned arrays go back to sharing semantics before being returned.
			assert body.contains('array__share_grown_buffers(&'), '${name}:\n${body}'
		}
	}
	for name in ['copied', 'sliced', 'element_kept', 'self_push', 'grown_in_loop', 'captured',
		'ref_arg', 'ref_int_arg', 'ref_method_arg', 'interface_arg', 'nested_kept'] {
		body := c_fn_body(c, name)
		assert !body.contains('own_grown_buffers'), '${name}:\n${body}'
	}
	assert build.exit_code == 0, build.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	lines := run.output.trim_space().split_into_lines()
	assert lines.len == 57, run.output
	assert lines[0] == '201'
	assert lines[41] == '120'
	assert lines[42..] == ['vv', '110', '105', '104', '101', '100', '102', '105', '111', '107',
		'109', '212', '600', '100', '6'], run.output
}
