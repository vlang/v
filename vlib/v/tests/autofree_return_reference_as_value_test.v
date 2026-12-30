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
