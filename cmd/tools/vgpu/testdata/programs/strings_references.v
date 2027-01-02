struct Empty {
}

struct Num {
	n int
}

type Value = Empty | Num | string

type Bytes = []u8

struct Entry {
mut:
	id   int
	name string
}

struct Scope {
	names  &map[string]int = unsafe { nil }
	parent &map[string]int = unsafe { nil }
	value  &Value
}

fn (s Scope) has(name string) bool {
	if name in s.names {
		return true
	}
	return !isnil(s.parent) && unsafe { s.parent[name] } > 0
}

// V dereferences the reference in a list of results.
fn (s Scope) find(name string) (Value, bool) {
	if name in s.names {
		return 'found ${name}', true
	}
	return s.value, false
}

fn overlap(a []u8, b []u8) bool {
	return a.len > 0 && b.len > 0 && &a[0] <= &b[b.len - 1] && &b[0] <= &a[a.len - 1]
}

fn sum(a int, b int, c int) int {
	return a * 100 + b * 10 + c
}

fn rename(mut entries []Entry, name string) int {
	entries[0].name = name
	entries << Entry{9, name}
	return entries.len
}

fn option(n int) ?Value {
	if n > 0 {
		return Num{n}
	}
	return none
}

fn kind(v Value) string {
	return match v {
		Empty { 'empty' }
		Num { 'num ${v.n}' }
		string { 'string ${v}' }
	}
}

fn chain(n int, v Value) string {
	all := [Value('first'), Num{n}, Empty{}]!
	first := all[0]
	picked := if n > 1 {
		first
	} else if n > 0 {
		all[1]
	} else {
		v
	}
	return kind(picked)
}

fn either(skip bool, n int) string {
	found := option(n)
	if skip || found == none {
		return 'skipped'
	}
	value := found or { Value(Empty{}) }
	return kind(value)
}

fn main() {
	data := [u8(65), 66, 67, 68]
	println(overlap(data, data[1..]))
	println(overlap(data[1..], data))
	p := &data[1]
	println(p > &data[0] && p >= &data[1] && !(p < &data[1]) && p <= &data[2])
	println('${p == &data[1]} ${p == &data[0]} ${p != &data[0]}')
	first := unsafe { voidptr(p) }
	println('${first == unsafe { voidptr(&data[1]) }} ${first != unsafe { voidptr(&data[1]) }} ${first < unsafe { voidptr(&data[2]) }}')
	println(sum(1, 2, 3))
	println(sum(
		if data.len > 3 {
			4
		} else {
			5
		},
		int(data[0]) - 60,
		if data.len > 4 { 6 } else { 7 },
	))
	names := {
		'a': 1
	}
	outer := {
		'b': 2
	}
	value := Value('default')
	scope := Scope{&names, &outer, &value}
	println('${scope.has('a')} ${scope.has('b')} ${scope.has('c')}')
	println(Scope{ names: &outer, value: &value }.has('a'))
	for name in ['a', 'b'] {
		v, ok := scope.find(name)
		println('${kind(v)} ${ok}')
	}
	for m in [&names, &outer] {
		for key, n in *m {
			println('${key} ${n}')
		}
	}
	mut entries := [Entry{1, 'one'}, Entry{2, 'two'}]
	mut alias := unsafe { &[]Entry(voidptr(&entries)) }
	println(rename(mut alias, 'new'))
	println(entries)
	for n in 0 .. 3 {
		println(chain(n, value))
	}
	println('${either(true, 1)} ${either(false, 0)} ${either(false, 5)}')
	mut bytes := Bytes([]u8{})
	bytes << data[1..3]
	bytes << data
	bytes << u8(10)
	println('${bytes.len} ${bytes[0]} ${bytes[6]}')
	mut values := [Value('x'), Empty{}]!
	copy := values
	values[1] = Num{3}
	println('${kind(values[1])} ${kind(copy[1])}')
}
