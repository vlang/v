import os

// `return item` of a `&Item` as an `!Item` copies the struct, like `return *item`. The same
// goes for every other expression of type `&Item`, also inside a function literal.
const autofree_return_reference_as_value_source = "import os

struct Item {
	name string
	tags []string
}

struct Holder {
	one   &Item
	items []&Item
}

struct Owner {
	item Item
}

fn new_item(n int) &Item {
	return &Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

fn find(items map[string]&Item, key string) !Item {
	if item := items[key] {
		return item
	}
	return error('no item')
}

fn from_param(item &Item) !Item {
	return item
}

fn (item &Item) copy() !Item {
	return item
}

fn (h &Holder) field() !Item {
	return h.one
}

fn (h &Holder) element(i int) !Item {
	return h.items[i]
}

fn first(items []&Item) !Item {
	for item in items {
		return item
	}
	return error('no items')
}

fn pick(item &Item) &Item {
	return item
}

fn (h &Holder) pick() &Item {
	return h.one
}

fn (h &Holder) find_ref(ok bool) !&Item {
	if ok {
		return h.one
	}
	return error('no ref')
}

fn from_call(h &Holder) !Item {
	return pick(h.one)
}

fn (h &Holder) from_method() !Item {
	return h.pick()
}

fn or_error(items map[string]&Item, key string) !Item {
	return items[key] or { return error('no item') }
}

fn or_value(items map[string]&Item, key string, h &Holder) !Item {
	return items[key] or {
		other := h.pick()
		other
	}
}

fn or_nested(items map[string]&Item, h &Holder) !Item {
	return items['y'] or { h.items[9] or { h.one } }
}

fn or_fallback(h &Holder, ok bool) !Item {
	return h.find_ref(ok) or { h.items[0] }
}

fn propagated(h &Holder, ok bool) !Item {
	return h.find_ref(ok)!
}

fn from_cast(item &Item) !Item {
	return &Item(item)
}

fn from_call_cast(item &Item) !Item {
	return &Item(pick(item))
}

fn from_field_address(o &Owner) !Item {
	return &o.item
}

fn from_if(h &Holder, first bool) !Item {
	return if first { h.one } else { h.items[0] }
}

fn from_long_if(h &Holder, items map[string]&Item, kind int) !Item {
	return if kind == 0 {
		pick(h.one)
	} else if kind == 1 {
		items['x'] or { return error('no item') }
	} else if kind == 3 {
		return error('no kind')
	} else {
		item := h.items[0]
		reuse(item.name.len)
		item
	}
}

fn from_local_if(n int, first bool) !Item {
	a := Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
	b := Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
	return if first { &a } else { &b }
}

fn from_mixed_if(h &Holder, n int, kind int) !Item {
	a := Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
	return if kind == 0 {
		h.one
	} else if kind == 1 {
		if n > 1000 { h.one } else { &a }
	} else {
		reuse(n)
		&a
	}
}

fn from_if_guard(items map[string]&Item, key string, h &Holder) !Item {
	return if item := items[key] { item } else { h.one }
}

fn apply(f fn (item &Item) !Item, item &Item) !Item {
	return f(item)!
}

fn new_copier() fn (item &Item) !Item {
	return fn (item &Item) !Item {
		return pick(item)
	}
}

// Each function literal returns a reference in another form.
fn literals(h &Holder, items map[string]&Item) []fn (item &Item) !Item {
	return [
		fn (item &Item) !Item {
			return item
		},
		fn (item &Item) !Item {
			local := item
			return local
		},
		fn [h] (_ &Item) !Item {
			return h.one
		},
		fn [h] (_ &Item) !Item {
			return h.items[0]
		},
		fn (item &Item) !Item {
			return pick(item)
		},
		fn [h] (_ &Item) !Item {
			return h.pick()
		},
		fn [items] (_ &Item) !Item {
			return items['x'] or { return error('no item') }
		},
		fn [items] (item &Item) !Item {
			return items['y'] or { item }
		},
		fn [h] (_ &Item) !Item {
			return h.find_ref(true)!
		},
		fn (item &Item) !Item {
			return &Item(item)
		},
		fn [h] (item &Item) !Item {
			return if item.tags.len == 1 { item } else { h.one }
		},
		fn [h] (_ &Item) !Item {
			nested := fn [h] () !Item {
				return h.one
			}
			return nested()!
		},
		fn (item &Item) !Item {
			n := item.name.len
			a := Item{
				name: 'a'.repeat(n)
				tags: ['b'.repeat(n)]
			}
			b := Item{
				name: 'a'.repeat(n)
				tags: ['b'.repeat(n)]
			}
			return if n % 2 == 0 { &a } else { &b }
		},
		fn (item &Item) !Item {
			return *item
		},
	]
}

fn check_item(item Item, n int) {
	assert item.name == 'a'.repeat(n)
	assert item.tags == ['b'.repeat(n)]
}

fn check(n int) {
	items := {
		'x': new_item(n)
	}
	for _ in 0 .. 3 {
		item := find(items, 'x') or { panic(err) }
		reuse(n)
		check_item(item, n)
	}
	if _ := find(items, 'y') {
		assert false
	}
	h := Holder{
		one:   new_item(n)
		items: [new_item(n)]
	}
	for _ in 0 .. 3 {
		check_item(from_param(h.one) or { panic(err) }, n)
		check_item(h.one.copy() or { panic(err) }, n)
		a := h.field() or { panic(err) }
		b := h.element(0) or { panic(err) }
		c := first(h.items) or { panic(err) }
		reuse(n)
		check_item(a, n)
		check_item(b, n)
		check_item(c, n)
	}
	owner := Owner{
		item: Item{
			name: 'a'.repeat(n)
			tags: ['b'.repeat(n)]
		}
	}
	for i in 0 .. 4 {
		even := i % 2 == 0
		mut copies := [
			from_call(h) or { panic(err) },
			h.from_method() or { panic(err) },
			or_error(items, 'x') or { panic(err) },
			or_value(items, 'x', h) or { panic(err) },
			or_value(items, 'y', h) or { panic(err) },
			or_nested(items, h) or { panic(err) },
			or_fallback(h, even) or { panic(err) },
			propagated(h, true) or { panic(err) },
			from_cast(h.one) or { panic(err) },
			from_call_cast(h.one) or { panic(err) },
			from_field_address(&owner) or { panic(err) },
			from_if(h, even) or { panic(err) },
			from_local_if(n, even) or { panic(err) },
			from_if_guard(items, 'x', h) or { panic(err) },
			from_if_guard(items, 'y', h) or { panic(err) },
			apply(fn (item &Item) !Item {
				return item
			}, h.one) or { panic(err) },
			apply(|item| item, h.one) or { panic(err) },
			apply(|item| pick(item), h.one) or { panic(err) },
		]
		for kind in [0, 1, 2, 4] {
			copies << from_long_if(h, items, kind) or { panic(err) }
			copies << from_mixed_if(h, n, kind) or { panic(err) }
		}
		for literal in literals(h, items) {
			copies << literal(h.one) or { panic(err) }
		}
		reuse(n)
		for item in copies {
			check_item(item, n)
		}
	}
	// The result of each call is freed here, before the next one reads the same item.
	for _ in 0 .. 3 {
		check_item(from_call(h) or { panic(err) }, n)
		check_item(or_error(items, 'x') or { panic(err) }, n)
		check_item(propagated(h, true) or { panic(err) }, n)
		check_item(from_if(h, true) or { panic(err) }, n)
		local := from_local_if(n, true) or { panic(err) }
		mixed := from_mixed_if(h, n, 1) or { panic(err) }
		reuse(n)
		check_item(local, n)
		check_item(mixed, n)
	}
	if _ := or_error(items, 'y') {
		assert false
	}
	if _ := propagated(h, false) {
		assert false
	}
	if _ := from_long_if(h, items, 3) {
		assert false
	}
	check_item(*h.one, n)
	check_item(*h.items[0], n)
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_return_reference_as_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_return_reference_as_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_return_reference_as_value_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}

// A function that returns its own `&Item` parameter or receiver makes the only copy: the
// caller frees that copy, and does not copy the result again as a part of its argument.
const autofree_returned_reference_parameter_source = "import os

struct Item {
	name string
	tags []string
}

fn from_param(item &Item) !Item {
	return item
}

fn from_deref(item &Item) !Item {
	return *item
}

fn (item &Item) copy() !Item {
	return item
}

fn after_error(item &Item, n int) !Item {
	if n == 0 {
		return error('no item')
	}
	return item
}

fn in_if(item &Item, n int) !Item {
	if n > 0 {
		return item
	}
	return error('no item')
}

fn in_match(item &Item, n int) !Item {
	match n {
		0 { return error('no item') }
		else { return item }
	}
}

fn with_defer(item &Item, n int) !Item {
	mut left := n
	defer {
		left--
	}
	return item
}

fn either(a &Item, b &Item, first bool) !Item {
	return if first { a } else { b }
}

fn pick(item &Item) &Item {
	return item
}

fn from_call(item &Item) !Item {
	return pick(item)
}

fn find(item &Item, n int) !&Item {
	if n > 0 {
		return error('no item')
	}
	return item
}

fn or_param(item &Item, n int) !Item {
	return find(item, n) or { item }
}

// The other result is a value that only the caller frees.
fn or_new(item &Item, n int, first bool) !Item {
	if first {
		return item
	}
	return Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
}

// The other result still belongs to the caller's argument.
fn or_value(item &Item, value Item, first bool) !Item {
	if first {
		return item
	}
	return value
}

fn check_item(item Item, n int) {
	assert item.name.len == n && item.name[0] == `a`
	assert item.tags.len == 1 && item.tags[0].len == n && item.tags[0][0] == `b`
}

fn run(kind string, n int) ! {
	item := Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
	for i in 0 .. 4 {
		first := i % 2 == 0
		value := match kind {
			'param' { from_param(&item)! }
			'deref' { from_deref(&item)! }
			'receiver' { item.copy()! }
			'error' { after_error(&item, n)! }
			'if' { in_if(&item, n)! }
			'match' { in_match(&item, n)! }
			'defer' { with_defer(&item, n)! }
			'either' { either(&item, &item, first)! }
			'call' { from_call(&item)! }
			'or' { or_param(&item, n)! }
			'new' { or_new(&item, n, first)! }
			else { or_value(&item, item, first)! }
		}
		check_item(value, n)
	}
	check_item(item, n)
}

fn run_locals(n int) ! {
	item := Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
	a := from_param(&item)!
	b := item.copy()!
	c := after_error(&item, n)!
	d := in_if(&item, n)!
	e := in_match(&item, n)!
	f := with_defer(&item, n)!
	g := either(&item, &item, true)!
	h := from_call(&item)!
	i := or_param(&item, n)!
	j := or_new(&item, n, true)!
	k := or_value(&item, item, true)!
	l := or_value(&item, item, false)!
	for value in [a, b, c, d, e, f, g, h, i, j, k, l] {
		check_item(value, n)
	}
	check_item(item, n)
}

fn main() {
	n := os.args.len + 3
	eprintln('BEGIN locals')
	run_locals(n) or { panic(err) }
	eprintln('END locals')
	for kind in ['param', 'deref', 'receiver', 'error', 'if', 'match', 'defer', 'either', 'call',
		'or', 'new', 'value'] {
		eprintln('BEGIN ' + kind)
		run(kind, n) or { panic(err) }
		eprintln('END ' + kind)
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_reference_parameter_is_copied_once() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_reference_parameter_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_reference_parameter_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['locals', 'param', 'deref', 'receiver', 'error', 'if', 'match', 'defer', 'either',
			'call', 'or', 'new', 'value'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${r}'
		}
	}
}

// Another path can return a call whose result is still a part of an argument, so the caller
// must not free it.
const autofree_returned_reference_or_borrowing_call_source = "import os

struct Item {
	name string
	tags []string
}

struct Box {
	item Item
}

fn same(item Item) Item {
	return item
}

fn read[T](p &T) T {
	return *p
}

fn pick_string(p &string, first bool) !string {
	if first {
		return p
	}
	return read(p)
}

fn pick_item(p &Item, box Box, first bool) !Item {
	if first {
		return p
	}
	return same(box.item)
}

fn pick_part(p &string, list []string, first bool) !string {
	if first {
		return p
	}
	return list[0..1][0]
}

fn new_item(n int) Item {
	return Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
}

fn check(n int) ! {
	text := 'a'.repeat(n)
	item := new_item(n)
	box := Box{new_item(n + 1)}
	list := ['b'.repeat(n), 'c'.repeat(n)]
	for first in [true, false] {
		value := pick_string(&text, first)!
		other := 'x'.repeat(n)
		assert value == 'a'.repeat(n) && other == 'x'.repeat(n)
		len := pick_item(&item, box, first)!.name.len
		assert len == if first { n } else { n + 1 }
		part := pick_part(&text, list, first)!
		assert part == if first { 'a'.repeat(n) } else { 'b'.repeat(n) }
		churn := ['y'.repeat(n + 1), 'z'.repeat(n + 1)]
		assert churn[0] != churn[1]
	}
	assert list == ['b'.repeat(n), 'c'.repeat(n)]
	assert text == 'a'.repeat(n)
	assert item == new_item(n)
	assert box.item == new_item(n + 1)
}

fn main() {
	for _ in 0 .. 3 {
		check(os.args.len + 3) or { panic(err) }
	}
	println('ok')
}
"

fn test_autofree_returned_reference_or_borrowing_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_reference_or_call_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_reference_or_borrowing_call_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${jobs}: ${out.output}'
	}
}
