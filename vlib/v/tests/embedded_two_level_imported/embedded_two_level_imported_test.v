import base

struct Middle {
	base.Base
}

struct Outer {
	Middle
}

fn (mut o Outer) setup() ! {
	o.Base.setup()!
	o.n++
}

fn test_two_level_embedded_struct_from_another_module() {
	mut o := Outer{}
	o.setup()!
	assert o.n == 6
}
