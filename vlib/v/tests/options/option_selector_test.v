module main

struct JsonParser {
mut:
	js        string
	tokens    []string
	pos       int
	tok_next  int
	tok_super ?int
}

fn new_parser(qty int) JsonParser {
	return JsonParser{
		tokens: []string{cap: qty}
	}
}

fn (mut p JsonParser) parse() int {
	j := p.tok_super or { 999 }
	return j
}

fn test_optional_field_fallback() {
	mut x := new_parser(100)
	i := x.parse()
	assert i == 999
}

@[params]
struct ConnectParams {
	password ?string
}

pub fn connect(params ConnectParams) ? {
	password2 := ?string(params.password)
	assert password2? == 'foo'
}

fn test_cast_optional_field() {
	connect(ConnectParams{
		password: 'foo'
	})
}

struct Foo {
mut:
	func ?fn (voidptr) ?bool
}

fn callback(foo &Foo) ?bool {
	return foo.func? == callback
}

fn test_missing_optional_callback() {
	t := Foo{}
	assert callback(&t) == none
}

struct Options {
	option_1 ?[]int
	option_2 ?[]int
}

fn test_none() {
	values := Options{
		option_1: [1, 2, 3]
		option_2: none
	}
	mut res := 0.0
	if values.option_1 != none && values.option_2 != none {
		res = values.option_1[0] + values.option_2[0]
	}
	assert res == 0
}

fn test_add() {
	values := Options{
		option_1: [1, 2, 3]
		option_2: [3]
	}
	mut res := 0.0
	if values.option_1 != none && values.option_2 != none {
		res = values.option_1[0] + values.option_2[0]
	}
	assert res == 4
}
