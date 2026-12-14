module parser

import v.pref

// Anonymous functions used as statements start with `fn (` like a method
// declaration does; none of them may be taken for a declaration that is missing
// the `}` of the enclosing function.
fn test_function_body_distinguishes_function_literals_from_declarations() {
	anonymous := 'fn pair() (int, int) {
	return 1, 2
}

fn main() {
	fn () thread (int, int) {
		return spawn pair()
	}().wait()
	fn (x int) thread (int, int) {
		return spawn pair()
	}(1).wait()
	fn (x int) int {
		return x
	}(2)
	fn (x int) Box[int] {
		return Box[int]{x}
	}(3)
	fn (x int) (int, int) {
		return x, x
	}(4)
	y := 5
	fn [y] () {}()
}
'
	declaration := 'struct Foo {}

fn (f Foo) helper(x int) int {
	if x > 0 {
		return x
	return 0
}

fn (f Foo) other[T](v T) T {
	return v
}

pub fn third() int {
	return 3
}
'
	operator_overload := 'struct V2 {
	x int
}

fn helper(x int) int {
	if x > 0 {
		return x
	return 0
}

fn (a V2) + (b V2) V2 {
	return V2{a.x + b.x}
}

fn main() {
	println(helper(3))
}
'
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		p.parse_text('v3_fn_decl_inside_fn_anon_${is_fmt}.v', anonymous)
		assert p.diagnostics.len == 0, p.diagnostics.str()

		p.parse_text('v3_fn_decl_inside_fn_decl_${is_fmt}.v', declaration)
		assert p.diagnostics.len == 1, p.diagnostics.str()
		assert p.diagnostics[0].message == 'unexpected function declaration, expecting `}` to close function `Foo.helper`'
		assert p.diagnostics[0].line == 9

		p.parse_text('v3_fn_decl_inside_fn_op_${is_fmt}.v', operator_overload)
		assert p.diagnostics.len == 2, p.diagnostics.str()
		assert p.diagnostics[1].message == 'unexpected function declaration, expecting `}` to close function `helper`'
		assert p.diagnostics[1].line == 11
	}
}
