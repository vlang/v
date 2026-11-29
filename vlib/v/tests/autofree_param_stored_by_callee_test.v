// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// The caller frees what it passes to a by-value parameter under -autofree, so a callee
// that stores the parameter must keep its own copy.
const code = 'V403-02'

struct Func {
	name string
}

struct Registry {
mut:
	funcs []Func
	last  string
}

fn text(s string) string {
	return s.repeat(2)
}

fn new_func(name string) Func {
	return Func{name}
}

fn keep(mut all []string, s string) {
	all << s
}

fn (mut r Registry) add(f Func) {
	r.funcs << f
}

fn (mut r Registry) set_last(s string) {
	r.last = s
}

fn ident(s string) string {
	return s
}

fn test_loop_variable_returned_in_a_struct() {
	mut funcs := []Func{}
	for name in [text('abs'), text('mod')] {
		funcs << new_func(name)
	}
	assert funcs.map(it.name) == ['absabs', 'modmod']
}

fn test_loop_local_pushed_into_a_mut_param() {
	mut all := []string{}
	for _ in 0 .. 2 {
		feature := code
		keep(mut all, feature)
	}
	assert all == ['V403-02', 'V403-02']
}

fn test_loop_local_stored_by_a_method() {
	mut r := Registry{}
	for name in [text('round'), text('trunc')] {
		r.add(Func{name})
		r.set_last(name)
	}
	assert r.funcs.map(it.name) == ['roundround', 'trunctrunc']
	assert r.last == 'trunctrunc'
}

fn test_local_returned_by_the_callee() {
	mut all := []string{}
	for name in [text('a'), text('b')] {
		all << ident(name)
	}
	assert all == ['aa', 'bb']
}

fn pick(s string) string {
	return s
}

fn pick_option(s string) ?string {
	if s.len > 0 {
		return s
	}
	return none
}

fn pick_result(s string) !string {
	if s.len > 0 {
		return s
	}
	return error('empty')
}

fn picked(s string) string {
	x := text(s)
	a := pick(x)
	b := pick_option(x) or { '' }
	c := pick_result(x) or { '' }
	return a + b + c
}

fn test_param_returned_as_plain_option_and_result() {
	for _ in 0 .. 3 {
		assert picked('ab') == 'abababababab'
	}
}
