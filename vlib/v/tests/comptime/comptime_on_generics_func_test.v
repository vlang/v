module main

struct MyStruct {
	b string
	c bool
}

fn get_type[T](t T) T {
	return t
}

fn test_generic_call_with_reflected_field() {
	my := MyStruct{'cool', false}
	$for field2 in MyStruct.fields {
		$if field2.typ is string {
			var := get_type(my.$(field2.name))
			assert dump(var) == 'cool'
		}
		$if field2.typ is bool {
			var := get_type(my.$(field2.name))
			assert dump(var).str() == 'false'
		}
	}
}

struct Struct {
	a int
	b string
}

struct Abc {}

fn (a Abc) generic[T](b T) {
	$if T is $struct {
		$for f in T.fields {
			a.generic(b.$(f.name))
		}
	}
}

fn test_generic_method_with_reflected_field() {
	Abc{}.generic(Struct{})
	assert true
}
