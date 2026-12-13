import os

const autofree_self_reassign_call_source = r"struct Entry {
	text string
}

fn one(a Entry) Entry { return a }
fn pair(a Entry, b Entry) (Entry, Entry) { return b, a }
fn copied(a Entry) Entry { return Entry{a.text.clone()} }
fn copied_pair(a Entry, b Entry) (Entry, Entry) {
	return Entry{b.text.clone()}, Entry{a.text.clone()}
}
fn (a Entry) copied() Entry { return Entry{a.text.clone()} }

fn single() {
	for i in 0 .. 3 {
		mut a := Entry{'a'.repeat(i + 3)}
		a = one(a)
		assert a.text.len == i + 3 && a.text[0] == `a`
	}
}

fn multiple() {
	for i in 0 .. 3 {
		mut a := Entry{'a'.repeat(i + 3)}
		mut b := Entry{'b'.repeat(i + 3)}
		a, b = pair(a, b)
		assert a.text.len == i + 3 && a.text[0] == `b`
		assert b.text.len == i + 3 && b.text[0] == `a`
	}
}

fn method() {
	mut a := Entry{'method'.clone()}
	a = a.copied()
	assert a.text == 'method'
}

fn fresh_single() {
	mut a := Entry{'fresh'.clone()}
	a = copied(a)
	assert a.text == 'fresh'
}

fn fresh_multiple() {
	mut a := Entry{'left'.clone()}
	mut b := Entry{'right'.clone()}
	a, b = copied_pair(a, b)
	assert a.text == 'right' && b.text == 'left'
}

fn plain_multiple() {
	mut a := Entry{'left'.clone()}
	mut b := Entry{'right'.clone()}
	a, b = copied(b), copied(a)
	assert a.text == 'right' && b.text == 'left'
}

fn nested() {
	mut a := Entry{'nested'.clone()}
	a = copied(copied(a))
	assert a.text == 'nested'
}

// Regression for #33535: the tuple call borrows the old array-owning value.
struct Num {
	digits []u64
}

fn (a Num) halve() (Num, Num) {
	return Num{digits: [a.digits[0] / 2]}, Num{digits: [a.digits[0] % 2]}
}

fn halve(a Num) (Num, Num) {
	return Num{digits: [a.digits[0] / 2]}, Num{digits: [a.digits[0] % 2]}
}

fn array_tuple_method() {
	mut cur := Num{digits: [u64(9)]}
	mut bit := Num{digits: [u64(0)]}
	for cur.digits[0] > 0 {
		cur, bit = cur.halve()
	}
	assert cur.digits[0] == 0
	assert bit.digits[0] == 1
}

fn array_tuple_function() {
	mut cur := Num{digits: [u64(9)]}
	mut bit := Num{digits: [u64(0)]}
	for cur.digits[0] > 0 {
		cur, bit = halve(cur)
	}
	assert cur.digits[0] == 0
	assert bit.digits[0] == 1
}

struct Bag {
mut:
	values []int
}

fn (mut b Bag) free() {
	unsafe { b.values.free() }
}

fn grow(mut b Bag) Bag {
	b.values << 2
	return b
}

fn mutable_alias() {
	mut b := Bag{values: []int{cap: 8}}
	b.values << 1
	b = grow(mut b)
	assert b.values.len == 2
	assert b.values[0] == 1 && b.values[1] == 2
}

fn replace_alias(b Bag) Bag { return Bag{values: b.values.clone()} }
fn preserve_alias(b Bag) Bag { return b }

fn callback_shadow(replace_alias fn (Bag) Bag) {
	mut b := Bag{values: [1, 2]}
	b = replace_alias(b)
	assert b.values.len == 2
	assert b.values[0] == 1 && b.values[1] == 2
}

@[manualfree]
fn manual_single() {
	mut a := Entry{'left'.clone()}
	old := a
	a = copied(a)
	assert old.text == 'left' && a.text == 'left'
	unsafe {
		old.text.free()
		a.text.free()
	}
}

@[manualfree]
fn manual_multiple() {
	mut a := Entry{'left'.clone()}
	mut b := Entry{'right'.clone()}
	old_a := a
	old_b := b
	a, b = copied_pair(a, b)
	assert old_a.text == 'left' && old_b.text == 'right'
	assert a.text == 'right' && b.text == 'left'
	unsafe {
		old_a.text.free()
		old_b.text.free()
		a.text.free()
		b.text.free()
	}
}

@[manualfree]
fn manual_plain_multiple() {
	mut a := Entry{'left'.clone()}
	mut b := Entry{'right'.clone()}
	old_a := a
	old_b := b
	a, b = copied(b), copied(a)
	assert old_a.text == 'left' && old_b.text == 'right'
	assert a.text == 'right' && b.text == 'left'
	unsafe {
		old_a.text.free()
		old_b.text.free()
		a.text.free()
		b.text.free()
	}
}

fn main() {
	eprintln('BEGIN single')
	single()
	eprintln('END single')
	eprintln('BEGIN multiple')
	multiple()
	eprintln('END multiple')
	eprintln('BEGIN method')
	method()
	eprintln('END method')
	eprintln('BEGIN fresh_single')
	fresh_single()
	eprintln('END fresh_single')
	eprintln('BEGIN fresh_multiple')
	fresh_multiple()
	eprintln('END fresh_multiple')
	eprintln('BEGIN plain_multiple')
	plain_multiple()
	eprintln('END plain_multiple')
	eprintln('BEGIN nested')
	nested()
	eprintln('END nested')
	eprintln('BEGIN array_tuple_method')
	array_tuple_method()
	eprintln('END array_tuple_method')
	eprintln('BEGIN array_tuple_function')
	array_tuple_function()
	eprintln('END array_tuple_function')
	eprintln('BEGIN mutable_alias')
	mutable_alias()
	eprintln('END mutable_alias')
	eprintln('BEGIN callback_shadow')
	callback_shadow(preserve_alias)
	eprintln('END callback_shadow')
	eprintln('BEGIN manual_single')
	manual_single()
	eprintln('END manual_single')
	eprintln('BEGIN manual_multiple')
	manual_multiple()
	eprintln('END manual_multiple')
	eprintln('BEGIN manual_plain_multiple')
	manual_plain_multiple()
	eprintln('END manual_plain_multiple')
}
"

fn test_autofree_releases_values_replaced_by_calls_using_their_old_values() {
	root := os.join_path(os.vtmp_dir(), 'autofree_self_reassign_call_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_self_reassign_call_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'single':                6
			'multiple':              6
			'method':                2
			'fresh_single':          2
			'fresh_multiple':        4
			'plain_multiple':        4
			'nested':                3
			'array_tuple_method':    10
			'array_tuple_function':  10
			'mutable_alias':         1
			'callback_shadow':       1
			'manual_single':         2
			'manual_multiple':       4
			'manual_plain_multiple': 4
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
