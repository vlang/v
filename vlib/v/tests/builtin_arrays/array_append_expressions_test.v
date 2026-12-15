fn test_array_2d_append_empty_array() {
	mut b := [][]int{}
	b << [1, 2, 3]
	b << []
	assert b[0][0] == 1
	assert b[1] == []
}

struct AppendNode {
	n int
}

fn test_3d_append_typed_empty_array_literal() {
	mut runs := [][][]AppendNode{len: 1, init: [][]AppendNode{len: 1}}
	runs << [[]AppendNode{}]
	assert runs.len == 2
	assert runs[1].len == 1
	assert runs[1][0].len == 0
	// the `<< [][]T{len: 1}` workaround shape keeps working
	runs << [][]AppendNode{len: 1}
	assert runs.len == 3
	assert runs[2].len == 1
}

type IntStr = int | string

fn test_array_of_sumtype_append_array_of_sumtype() {
	mut a := [IntStr(1), 2, 'a']
	a << [3, 4, 'dsafa']
	println(a)
	assert '${a}' == "[IntStr(1), IntStr(2), IntStr('a'), IntStr(3), IntStr(4), IntStr('dsafa')]"
}

fn test_array_append_map_with_or_expr() {
	foobar := {
		'foo': 'Foo'
		'bar': 'Bar'
	}
	mut arr := []string{}
	arr << foobar['foo']
	arr << foobar['baz'] or { 'Unknown' }
	assert arr == ['Foo', 'Unknown']
}
