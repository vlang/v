// The receiver's type parameter `D` shares its name with the alias `main.D`.
// A local holding `foo()`'s result took the alias as its source type, so
// `'${r}'` called `int.str` on a string.
type D = int

type Label = string

fn (l Label) str() string {
	return 'Label(${string(l)})'
}

struct Generic[D] {
	field D
}

fn (j Generic[D]) foo() D {
	return j.field
}

fn (j Generic[D]) label() Label {
	return Label('x')
}

fn test_receiver_param_is_not_the_main_alias_of_its_name() {
	g := Generic[string]{
		field: 'hello'
	}
	r := g.foo()
	assert typeof(r).name == 'string'
	assert '${r}' == 'hello'
	n := Generic[int]{
		field: 3
	}.foo()
	assert '${n}' == '3'
}

fn test_alias_return_of_a_generic_method_keeps_its_alias() {
	l := Generic[string]{}.label()
	assert typeof(l).name == 'Label'
	assert '${l}' == 'Label(x)'
}

fn test_receiver_type_parameter_preserves_an_alias() {
	box := Generic[Label]{ field: Label('test') }
	value := box.foo()
	assert typeof(value).name == 'Label'
	assert value.str() == 'Label(test)'
	assert '${value}' == 'Label(test)'
}
