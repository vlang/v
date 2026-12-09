import v.tests.testdata.option_inputs

struct Parent {
	name   string
	child1 Child1
	child2 Child2
}

struct Child1 {
	name string
}

struct Child2 {
	age int
}

fn decode[T](doc map[string]option_inputs.Value) T {
	return decode_struct(option_inputs.Value(doc), &T{})
}

// `T` param serves here as a workaround to allow to infer types of nested struct fields.
fn decode_struct[T](doc option_inputs.Value, typ &T) T {
	fields := doc as map[string]option_inputs.Value
	mut res := T{}
	$for field in T.fields {
		val := fields[field.name] or { panic('missing fixture field ${field.name}') }
		$if field.typ is string {
			res.$(field.name) = val as string
		} $else $if field.typ is int {
			res.$(field.name) = val as int
		} $else $if field.is_struct {
			typ_ := typ.$(field.name)
			res.$(field.name) = decode_struct(val, &typ_)
		}
	}
	return res
}

fn test_main() {
	doc := {
		'name':   option_inputs.Value('John')
		'child1': option_inputs.Value({
			'name': option_inputs.Value('abc')
		})
		'child2': option_inputs.Value({
			'age': option_inputs.Value(5)
		})
	}
	a := dump(decode[Parent](doc))
	assert a.name == 'John'
	assert a.child1 == Child1{
		name: 'abc'
	}
	assert a.child2 == Child2{
		age: 5
	}
}
