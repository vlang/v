import os
import v.compiler_tests.testdir

// Returning the address of a by-value `for` loop variable hands back the
// iteration copy. Under `-gc none` the transform heap-promoted that copy with
// an unfreed `memdup`, and the pointer named a copy rather than the element.
// Reject it with a diagnostic, even from an `unsafe` block, and accept the
// reference iteration and indexed forms instead.

const for_in_return_address_rejections = {
	'plain':           'module main

struct Item {
	a i64
}

fn find(items []Item, target i64) ?&Item {
	for x in items {
		if x.a == target {
			return &x
		}
	}
	return none
}

fn main() {
	_ = find([Item{
		a: 7
	}], 7)
}
'
	'unsafe_block':    'module main

struct Item {
	a i64
}

fn find(items []Item, target i64) ?&Item {
	for x in items {
		if x.a == target {
			return unsafe { &x }
		}
	}
	return none
}

fn main() {
	_ = find([Item{
		a: 7
	}], 7)
}
'
	'field':           'module main

struct Item {
	a i64
}

fn find(items []Item, target i64) ?&i64 {
	for x in items {
		if x.a == target {
			return &x.a
		}
	}
	return none
}

fn main() {
	_ = find([Item{
		a: 7
	}], 7)
}
'
	'range':           'fn find(target int) ?&int {
	for i in 0 .. 5 {
		if i == target {
			return unsafe { &i }
		}
	}
	return none
}

fn main() {
	_ = find(2)
}
'
	'string':          'fn find(s string, target u8) ?&u8 {
	for c in s {
		if c == target {
			return unsafe { &c }
		}
	}
	return none
}

fn main() {
	_ = find("abc", `b`)
}
'
	'custom_iterator': 'struct Iter {
mut:
	value int
}

fn (mut it Iter) next() ?int {
	if it.value >= 2 {
		return none
	}
	it.value++
	return it.value
}

fn find() ?&int {
	for mut x in Iter{} {
		if x == 1 {
			return &x
		}
	}
	return none
}

fn main() {
	_ = find()
}
'
}

const for_in_return_address_accepted = 'module main

struct Item {
	a i64
}

struct Bag {
mut:
	items []Item
}

fn by_reference(b &Bag, target i64) ?&Item {
	for x in &b.items {
		if x.a == target {
			return x
		}
	}
	return none
}

fn by_index(b &Bag, target i64) ?&Item {
	for i, x in b.items {
		if x.a == target {
			return &b.items[i]
		}
	}
	return none
}

fn by_mut_reference(mut b Bag, target i64) ?&Item {
	for mut x in b.items {
		if x.a == target {
			return &x
		}
	}
	return none
}

fn shadowed(items []Item) ?&Item {
	for x in items {
		_ = x
	}
	x := Item{
		a: 9
	}
	return unsafe { &x }
}

fn main() {
	bag := Bag{
		items: [Item{
			a: 7
		}]
	}
	if p := by_reference(&bag, 7) {
		println(p.a)
	}
	if p := by_index(&bag, 7) {
		println(p.a)
	}
	mut mutable_bag := Bag{
		items: [Item{
			a: 7
		}]
	}
	if p := by_mut_reference(mut mutable_bag, 7) {
		println(p.a)
	}
	if p := shadowed(bag.items) {
		println(p.a)
	}
}
'

fn test_for_in_return_address_is_rejected() {
	root := testdir.create('for_in_return_address_rejected')!
	defer { os.rmdir_all(root) or {} }
	for name, source in for_in_return_address_rejections {
		src := os.join_path(root, '${name}.v')
		os.write_file(src, source) or { panic(err) }
		result := os.exec([@VEXE, '-nocache', '-nocolor', '-cc', 'gcc', '-gc', 'none', '-o',
			os.join_path(root, name), src])
		assert result.exit_code != 0, '${name}: expected a diagnostic\n${result.output}'
		assert !result.output.contains('C compilation failed'), '${name}: ${result.output}'
		assert result.output.contains('is a by-value `for` loop variable, so `&'), '${name}: ${result.output}'
		assert result.output.contains('cannot be returned'), '${name}: ${result.output}'
	}
}

fn test_for_in_return_address_accepts_reference_and_index_forms() {
	root := testdir.create('for_in_return_address_accepted')!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, for_in_return_address_accepted) or { panic(err) }
	bin := os.join_path(root, 'app')
	result := os.exec([@VEXE, '-nocache', '-nocolor', '-cc', 'gcc', '-gc', 'none', '-o', bin, src])
	assert result.exit_code == 0, result.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '7\n7\n7\n9', run.output
}
