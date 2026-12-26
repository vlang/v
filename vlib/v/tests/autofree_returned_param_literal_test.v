import os

// With -autofree, the caller owns an array that a function returns when each return gives a new
// array, such as a literal with a copy of a parameter or a local array. It does not own the result
// when one of the returns gives a global.
const autofree_returned_param_literal_source = "import os

__global shared_items []Item
__global shared_name string

const kind = 'kind'

struct Item {
	node []u8
	name string
	id   int
}

fn wrap(item Item, one bool) []Item {
	if one {
		return [item]
	}
	return [Item{
		node: item.node.clone()
	}]
}

fn (item Item) parts(n int) []Item {
	if n == 0 {
		return [item]
	}
	mut parts := []Item{cap: n}
	for i in 0 .. n {
		parts << item.part(i)
	}
	return parts
}

fn (item Item) part(i int) Item {
	return Item{
		node: item.node[i..].clone()
		name: item.name.repeat(i + 1)
	}
}

// The local belongs to the block of the return.
fn found(names []string, n int) []Item {
	if names.len > 0 {
		all := names.map(it).join(', ')
		return [Item{
			name: all
		}, Item{
			name: kind
			node: []u8{len: n}
		}]
	}
	return [Item{
		name: kind
	}]
}

// The return of the callback is not a return of sorted, and id has nothing to free.
fn sorted(item Item, n int) []Item {
	mut out := []Item{}
	for i in 0 .. n {
		out << Item{
			node: item.node.clone()
			id:   n - i
		}
	}
	out.sort_with_compare(fn (a &Item, b &Item) int {
		return a.id - b.id
	})
	return out
}

fn blocks(item Item, names []string) int {
	a := found(names, 3)
	b := found([]string{}, 3)
	c := sorted(item, 3)
	assert a[0].name.len == names[0].len * 2 + 2 && a[1].name == kind && b[0].name == kind
	assert c[0].id == 1 && c[2].id == 3 && c[1].node == item.node
	return a.len + b.len + c.len
}

fn shared_or_new(item Item, n int) []Item {
	if n == 0 {
		return shared_items
	}
	return [item]
}

// V cannot copy a Key, so the two elements share the string and the caller must not free both.
struct Key {
	name string
}

fn (k &Key) free() {
	unsafe { k.name.free() }
}

fn keepers(n int, one bool) []Key {
	key := Key{'k'.repeat(n)}
	if one {
		return [key, key]
	}
	mut keys := []Key{}
	keys << key
	keys << key
	return keys
}

fn shared_names() []string {
	return [shared_name]
}

fn arrays(item Item) int {
	a := wrap(item, true)
	b := wrap(item, false)
	c := item.parts(0)
	d := item.parts(3)
	assert a[0].name == item.name && b[0].node == item.node
	assert c[0].node == item.node && d[1].name.len == item.name.len * 2
	return a.len + b.len + c.len + d.len
}

// A result that can be the global is never freed.
fn globals(item Item) int {
	mut total := 0
	names := shared_names()
	assert names[0] == shared_name
	for one in [true, false] {
		keys := keepers(9, one)
		assert keys[0].name == keys[1].name
	}
	for n in 0 .. 4 {
		a := shared_or_new(item, n)
		total += a.len
	}
	return total
}

fn main() {
	n := os.args.len + 20
	item := Item{[]u8{len: n, init: 7}, 'n'.repeat(n), 0}
	names := ['a'.repeat(n), 'b'.repeat(n)]
	mut total := 0
	eprintln('BEGIN arrays')
	for _ in 0 .. 3 {
		total += arrays(item)
	}
	eprintln('END arrays')
	eprintln('BEGIN blocks')
	for _ in 0 .. 3 {
		total += blocks(item, names)
	}
	eprintln('END blocks')
	shared_items = [item]
	shared_name = 'shared'.repeat(n)
	total += globals(item)
	assert shared_name == 'shared'.repeat(n)
	assert shared_items[0].name == item.name && shared_items[0].node == item.node
	assert total == 40 && names[1].len == n && item.node.len == n && item.name.len == n
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_param_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_param_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_param_literal_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-enable-globals', '-d', 'trace_free', '-d', 'trace_malloc', '-d',
			'trace_vcalloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['arrays', 'blocks'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
