// `f()!.name.contains(..)` called `f` two times, because the receiver was lowered as an array first.
struct Set {
	items []string
}

fn (s Set) contains(item string) bool {
	return item in s.items
}

struct Item {
	name  string
	list  []int
	set   Set
	other &Set = unsafe { nil }
}

struct Loader {
mut:
	calls int
}

fn (mut l Loader) load() !Item {
	l.calls++
	return Item{
		name:  'item'
		list:  [4]
		set:   Set{['a']}
		other: &Set{['b']}
	}
}

fn (mut l Loader) find() ?Item {
	return l.load() or { return none }
}

fn test_string_receiver() {
	mut l := Loader{}
	assert l.load()!.name.contains('te')
	assert l.calls == 1
	assert (l.load() or { Item{} }).name.contains('te')
	assert l.calls == 2
	assert l.find()?.name.contains('te')
	assert l.calls == 3
	found := l.load()!.name.contains('x')
	assert !found
	assert l.calls == 4
	assert l.load()!.name.index('t')? == 1
	assert l.calls == 5
}

fn test_struct_receiver() {
	mut l := Loader{}
	assert l.load()!.set.contains('a')
	assert l.calls == 1
	assert l.load()!.other.contains('b')
	assert l.calls == 2
}

fn test_array_receiver() {
	mut l := Loader{}
	assert l.load()!.list.contains(4)
	assert l.calls == 1
	assert l.load()!.list.map(it + 1).contains(5)
	assert l.calls == 2
}
