// Nothing in this file but the comparisons in the `$for` loops uses the `==` of these types.
// Another use of one would hide the bug: a loop that ignores an operator nobody marked as used.
struct Same {
	n int
}

fn (a Same) == (b Same) bool {
	return a.n % 10 == b.n % 10
}

struct Different {
	n int
}

fn (a Different) == (b Different) bool {
	return a.n % 10 == b.n % 10
}

struct Item {
	n int
}

fn (a Item) == (b Item) bool {
	return a.n % 10 == b.n % 10
}

struct Inner {
	n int
}

fn (a Inner) == (b Inner) bool {
	return a.n % 10 == b.n % 10
}

struct Outer {
	inner Inner
}

type Celsius = f64

fn (a Celsius) == (b Celsius) bool {
	return int(a) == int(b)
}

struct EqFields {
	same Same
}

struct NeFields {
	different Different
}

struct ArrayFields {
	items []Item
}

struct NestedFields {
	outer Outer
}

struct AliasFields {
	degrees Celsius
}

fn test_equality_of_reflected_fields_calls_the_declared_operator() {
	mut results := []bool{}
	$for field in EqFields.fields {
		x, y, z := EqFields{Same{2}}, EqFields{Same{12}}, EqFields{Same{3}}
		results << (x.$(field.name) == y.$(field.name))
		results << (x.$(field.name) == z.$(field.name))
	}
	assert results == [true, false]
}

fn test_inequality_of_reflected_fields_calls_the_declared_operator() {
	mut results := []bool{}
	$for field in NeFields.fields {
		x, y, z := NeFields{Different{2}}, NeFields{Different{12}}, NeFields{Different{3}}
		results << (x.$(field.name) != y.$(field.name))
		results << (x.$(field.name) != z.$(field.name))
	}
	assert results == [false, true]
}

fn test_equality_of_reflected_fields_that_contain_a_type_with_an_operator() {
	mut results := []bool{}
	$for field in ArrayFields.fields {
		x, y := ArrayFields{[Item{2}]}, ArrayFields{[Item{12}]}
		results << (x.$(field.name) == y.$(field.name))
	}
	$for field in NestedFields.fields {
		x, y := NestedFields{Outer{Inner{2}}}, NestedFields{Outer{Inner{12}}}
		results << (x.$(field.name) == y.$(field.name))
	}
	$for field in AliasFields.fields {
		x, y := AliasFields{2.25}, AliasFields{2.75}
		results << (x.$(field.name) == y.$(field.name))
	}
	assert results == [true, true, true]
}
