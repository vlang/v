// vtest vflags: -autofree
struct Calls {
mut:
	n int
}

struct Inner {
	text string
}

fn (i Inner) str() string {
	return 'Inner ' + i.text
}

struct Outer {
	inner Inner
	name  string
	list  []string
}

fn text(n int) string {
	return 'n'.repeat(n)
}

fn (mut c Calls) outer(s string) &Outer {
	c.n++
	return &Outer{
		inner: Inner{'i' + s}
		name:  'o' + s
		list:  [s + 'l']
	}
}

fn (mut c Calls) clone_name(n int) string {
	return c.outer(text(n)).name.clone()
}

fn (mut c Calls) match_name(n int) string {
	return match n {
		2 { c.outer(text(n)).name.clone() }
		else { 'none' }
	}
}

fn (mut c Calls) interpolated(n int) string {
	return '${c.outer(text(n)).name.clone()}!'
}

fn (mut c Calls) contains(n int) bool {
	return c.outer(text(n)).name.contains('nn')
}

fn (mut c Calls) last_index(n int) int {
	return c.outer(text(n)).name.last_index('n') or { -1 }
}

fn (mut c Calls) inner_str(n int) string {
	return c.outer(text(n)).inner.str()
}

fn (mut c Calls) list_clone(n int) []string {
	return c.outer(text(n)).list.clone()
}

fn test_receiver_of_a_builtin_method_is_evaluated_once() {
	mut c := Calls{}
	assert c.clone_name(2) == 'onn'
	assert c.n == 1
	assert c.match_name(2) == 'onn'
	assert c.n == 2
	assert c.interpolated(2) == 'onn!'
	assert c.n == 3
	assert c.contains(2)
	assert c.n == 4
	assert c.last_index(2) == 2
	assert c.n == 5
	assert c.inner_str(2) == 'Inner inn'
	assert c.n == 6
	assert c.list_clone(2) == ['nnl']
	assert c.n == 7
}
