module main

const nested_call_result = c(c(c('123') or { '456' }) or { '444' }) or { 'xx' }

fn a(s string) ?string {
	if s == 'b' {
		return 'a'
	} else {
		return none
	}
}

fn b(s string) ?string {
	if s == 'a' {
		return 'b'
	} else {
		return none
	}
}

fn c(s string) !string {
	return a(s) or { b(s) or { 'c' } }
}

fn test_nested_result_fallbacks() {
	assert nested_call_result == 'c'
}

@[heap]
struct MyStruct {
	a int
}

fn (m &MyStruct) set(s string) !&MyStruct {
	return m
}

fn test_chained_result_calls() {
	mut m := MyStruct{}
	x := m.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
		.set('2')!
	dump(x)
}
