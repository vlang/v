type Master = Sub1 | Sub2

struct Sub1 {
mut:
	val  int
	name string
}

struct Sub2 {
	name string
	val  int
}

struct Sub3 {
	name string
	val  int
}

type Master2 = Master | Sub3

fn test_common_sumtype_field_access() {
	mut out := []Master{}
	out << Sub1{
		val:  1
		name: 'one'
	}
	out << Sub2{
		val:  2
		name: 'two'
	}
	out << Sub2{
		val:  3
		name: 'three'
	}
	assert out[0].val == 1
	assert out[0].name == 'one'

	assert out[1].val == 2
	assert out[1].name == 'two'

	assert out[2].val == 3
	assert out[2].name == 'three'

	mut out0 := Master2(out[0]) // common fields on a doubly-wrapped sumtype
	assert out0.val == 1
	assert out0.name == 'one'
}

struct Foo {
mut:
	num int
}

struct Bar {
mut:
	text string
}

struct Baz {
mut:
	text string
}

type FBB = Bar | Baz | Foo

fn test_sumtype_assign() {
	mut arr := []FBB{}
	arr << Foo{
		num: 22
	}
	arr << Bar{
		text: 'bar'
	}
	arr << Baz{
		text: 'baz'
	}
	mut results := []string{}
	for mut a in arr {
		match mut a {
			Bar, Baz {
				a.text = 'I am ' + a.text
				println(a.text)
				results << a.text
			}
			Foo {
				a.num = 11
				results << 'Num is ${a.num}'
			}
		}
	}
	assert results[0] == 'Num is 11'
	assert results[1] == 'I am bar'
	assert results[2] == 'I am baz'
}

type NotIsElseSumtype = NotIsElseBb | NotIsElseCc

struct NotIsElseBb {
	b int
}

struct NotIsElseCc {
	c int
}

fn test_sumtype_not_is_else_smartcast() {
	aa := NotIsElseSumtype(NotIsElseBb{0})
	if aa !is NotIsElseBb {
		assert false
	} else {
		assert aa.b == 0
	}
}

struct Aa {
	a int
}

struct Bb {
	b int
}

type Type = Aa | Bb

fn test_capture_smartcast_variant_in_closure() {
	t := Type(Aa{
		a: 2
	})
	match t {
		Aa {
			assert t.a == 2
			func := fn [t] () {
				assert typeof(t).name == 'Aa'
				assert t.a == 2
			}
			func()
		}
		Bb {}
	}
}

type AstNode = BoolCondition | Expression

struct Expression {
	value int
}

struct BoolCondition {
mut:
	con_simple &AstNode
	is_simple  bool
}

fn parse_expression() Expression {
	return Expression{
		value: 1
	}
}

fn parse_simple_boolean_expr() BoolCondition {
	mut value := AstNode(parse_expression() as Expression)
	return BoolCondition{ con_simple: &value, is_simple: true }
}

fn test_sumtype_as_cast_of_fn_call() {
	result := parse_simple_boolean_expr()
	assert result.is_simple
	assert (result.con_simple as Expression).value == 1
}

struct Number {}

struct String {}

struct Variable {}

struct FunctionCall {}

type Value = Number | String | Variable | FunctionCall
type Statement = Value

fn test_sumtype_cast_alias() {
	s := Value(Statement(Value(Number{})))
	assert '${s}' == 'Value(Number{})'

	s2 := Statement(Value(Number{}))
	assert '${s2}' == 'Statement(Value(Number{}))'
}
