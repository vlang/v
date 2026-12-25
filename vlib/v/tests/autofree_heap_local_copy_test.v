// vtest vflags: -autofree -gc none

// V moves a local to the heap when its struct is `@[heap]` or when its address escapes. Such a
// local must own a copy of a borrowed value, because the caller frees the argument after the call.
struct Plain {
	digits []u32
	name   string
}

@[heap]
struct Num {
mut:
	digits []u32
	name   string
}

struct Outer {
	inner Num
	items []Num
	tag   string
}

fn make_plain(n int) Plain {
	return Plain{[u32(n), 1], 'n'.repeat(n + 1)}
}

fn make_num(n int) Num {
	return Num{[u32(n), 1], 'n'.repeat(n + 1)}
}

fn make_outer(n int) Outer {
	return Outer{make_num(n), [make_num(n), make_num(n)], 't'.repeat(n + 1)}
}

fn (a &Plain) escaping_address() &Plain {
	b := *a
	return &b
}

fn (a &Num) copied() Num {
	b := *a
	return b
}

fn (a &Num) copied_address() &Num {
	b := *a
	return &b
}

fn (a &Num) copied_name() string {
	b := *a
	return b.name
}

fn (a &Num) wrapped() Outer {
	b := *a
	return Outer{
		inner: b
		tag:   'x'
	}
}

fn (a &Num) changed() Num {
	mut b := *a
	b.digits << 7
	b.name += '!'
	return b
}

fn (a &Num) chosen(first bool) Num {
	b := if first { *a } else { make_num(9) }
	return b
}

fn (a &Num) matched(n int) Num {
	b := match n {
		1 { *a }
		else { make_num(9) }
	}
	return b
}

fn (o &Outer) grouped_match(n int) Num {
	b, _ := match n {
		1 { o.inner }
		else { make_num(9) }
	}, 3
	return b
}

fn (a &Num) branched() Num {
	if a.name.len > 9 {
		b := make_num(2)
		return b
	} else {
		b := *a
		return b
	}
}

fn (a &Num) again() Num {
	b := *a
	c := b
	return c
}

fn (a &Num) grouped() Num {
	b, n := *a, 3
	return if n == 3 { b } else { make_num(n) }
}

fn (a &Num) grouped_owner() Num {
	b, _ := *a, 3
	return b
}

fn (a &Plain) grouped_plain() Plain {
	b, n := *a, 3
	return if n == 3 { b } else { make_plain(n) }
}

fn (o &Outer) grouped_fields() (Num, Num, string) {
	b, c, d := o.inner, o.items[0], o.tag
	return b, c, d
}

fn (o &Outer) field() Num {
	b := o.inner
	return b
}

fn (o &Outer) element() Num {
	b := o.items[1]
	return b
}

fn (o &Outer) element_or() Num {
	b := o.items[1] or { make_num(1) }
	return b
}

fn (o &Outer) last() Num {
	mut r := make_num(1)
	for item in o.items {
		b := item
		r = b
	}
	return r
}

fn argument(a &Num) Num {
	b := *a
	return b
}

fn argument_field(o &Outer) Num {
	b := o.inner
	return b
}

fn (a Num) value_receiver() Num {
	b := a
	return b
}

fn value_argument(a Num) Num {
	b := a
	return b
}

fn value_argument_address(a Num) &Num {
	b := a
	return &b
}

fn value_field(o Outer) Num {
	b := o.inner
	return b
}

// churn reuses the storage that the calls before it freed.
fn churn(n int) [][]u32 {
	mut blocks := [][]u32{}
	for i in 0 .. 64 {
		blocks << [u32(90 + i), 91]
		blocks << 'zzzzzz'[..n].bytes().map(u32(it))
	}
	return blocks
}

fn is_num(a &Num) bool {
	return a.digits == [u32(5), 1] && a.name == 'nnnnnn'
}

fn test_reference_receiver() {
	n := 5
	plain := make_plain(n).escaping_address()
	copied := make_num(n).copied()
	address := make_num(n).copied_address()
	name := make_num(n).copied_name()
	wrapped := make_num(n).wrapped()
	changed := make_num(n).changed()
	chosen := make_num(n).chosen(true)
	matched := make_num(n).matched(1)
	grouped_match := make_outer(n).grouped_match(1)
	branched := make_num(n).branched()
	again := make_num(n).again()
	grouped := make_num(n).grouped()
	grouped_owner := make_num(n).grouped_owner()
	grouped_plain := make_plain(n).grouped_plain()
	inner, item, tag := make_outer(n).grouped_fields()
	field := make_outer(n).field()
	element := make_outer(n).element()
	element_or := make_outer(n).element_or()
	last := make_outer(n).last()
	blocks := churn(n)
	assert plain.digits == [u32(5), 1] && plain.name == 'nnnnnn'
	assert is_num(copied)
	assert is_num(address)
	assert name == 'nnnnnn'
	assert is_num(wrapped.inner) && wrapped.tag == 'x'
	assert changed.digits == [u32(5), 1, 7] && changed.name == 'nnnnnn!'
	assert is_num(chosen)
	assert is_num(matched)
	assert is_num(grouped_match)
	assert is_num(branched)
	assert is_num(again)
	assert is_num(grouped)
	assert is_num(grouped_owner)
	assert grouped_plain.digits == [u32(5), 1] && grouped_plain.name == 'nnnnnn'
	assert is_num(inner) && is_num(item) && tag == 'tttttt'
	assert is_num(field)
	assert is_num(element)
	assert is_num(element_or)
	assert is_num(last)
	assert blocks.len == 128
}

fn test_reference_argument() {
	n := 5
	copied := argument(make_num(n))
	field := argument_field(make_outer(n))
	blocks := churn(n)
	assert is_num(copied)
	assert is_num(field)
	assert blocks.len == 128
}

fn test_value_argument() {
	n := 5
	receiver := make_num(n).value_receiver()
	copied := value_argument(make_num(n))
	address := value_argument_address(make_num(n))
	field := value_field(make_outer(n))
	blocks := churn(n)
	assert is_num(receiver)
	assert is_num(copied)
	assert is_num(address)
	assert is_num(field)
	assert blocks.len == 128
}

// The local is a copy, so a change to it does not reach the source.
fn test_source_is_unchanged() {
	source := make_num(5)
	changed := source.changed()
	assert is_num(source)
	assert changed.name == 'nnnnnn!'
}
