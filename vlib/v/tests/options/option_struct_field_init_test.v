pub struct Client {
pub:
	token   string
	intents int
mut:
	ready    bool
	sequence ?int
}

enum Intents {
	foo
}

pub type IntentsOrInt = Intents | int

@[params]
pub struct BotConfig {
pub:
	intents IntentsOrInt
}

pub fn bot(token string, config BotConfig) Client {
	return Client{
		token:   'Bot ${token}'
		intents: match config.intents {
			Intents { int(config.intents) }
			int { config.intents }
		}
	}
}

fn test_client_with_optional_sequence() {
	assert true
}

interface TestIntf {
	test()
}

struct TestStruct {
	ti ?TestIntf
}

fn TestStruct.new() TestStruct {
	return TestStruct{
		ti: none
	}
}

fn test_initialize_optional_interface_to_none() {
	t := TestStruct.new()
	assert t.ti == none
}

type SumType = int | string

interface Interface {
	a int
}

struct Struct {
	a int
}

struct Foo {
	a ?int
	b ?string
	c ?SumType
	d ?Struct
	e ?Interface
}

fn test_unwrap_optional_fields_of_different_types() {
	w := Foo{
		a: 123
		b: 'foo'
		c: SumType(123)
		d: Struct{
			a: 123
		}
		e: Struct{
			a: 456
		}
	}
	if w.a != none {
		dump(w.a)
		assert w.a == 123
	} else {
		assert false
	}
	if w.b != none {
		dump(w.b)
		assert w.b == 'foo'
	} else {
		assert false
	}
	if w.c != none {
		dump(w.c)
		assert w.c is int
	} else {
		assert false
	}
	if w.d != none {
		dump(w.d)
		assert w.d.a == 123
	} else {
		assert false
	}
	if w.e != none {
		dump(w.e)
		assert w.e.a == 456
	} else {
		assert false
	}
}

struct Circle27440 {
	radius int
}

struct Square27440 {
	size int
}

type Shape27440 = Circle27440 | Square27440

struct Box27440 {
	shape ?Shape27440
}

fn new_box27440(use_circle bool, n int) Box27440 {
	return Box27440{
		shape: if use_circle {
			Shape27440(Circle27440{
				radius: n
			})
		} else {
			Shape27440(Square27440{
				size: n
			})
		}
	}
}

fn test_option_sumtype_if_expr_struct_field() {
	circle_box := new_box27440(true, 4)
	circle_shape := circle_box.shape or {
		assert false
		return
	}

	assert circle_shape is Circle27440
	assert circle_shape.radius == 4

	square_box := new_box27440(false, 5)
	square_shape := square_box.shape or {
		assert false
		return
	}

	assert square_shape is Square27440
	assert square_shape.size == 5
}
