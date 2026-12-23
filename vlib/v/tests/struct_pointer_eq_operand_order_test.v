// Comparing a struct value with a struct pointer evaluates the operands from left to right.
struct EqOrderNode {
	id   int
	name string
}

struct EqOrderLog {
mut:
	calls []string
}

fn (mut l EqOrderLog) val(tag string, id int) EqOrderNode {
	l.calls << tag
	return EqOrderNode{
		id: id
	}
}

fn (mut l EqOrderLog) ptr(tag string, id int) &EqOrderNode {
	l.calls << tag
	return &EqOrderNode{
		id: id
	}
}

fn test_value_and_pointer_operands_evaluate_left_to_right() {
	mut l := EqOrderLog{}
	assert l.val('L', 1) == l.ptr('R', 1)
	assert l.calls == ['L', 'R']
	l.calls = []
	assert l.val('L', 1) != l.ptr('R', 2)
	assert l.calls == ['L', 'R']
	l.calls = []
	assert l.ptr('L', 1) == l.val('R', 1)
	assert l.calls == ['L', 'R']
	l.calls = []
	assert l.ptr('L', 1) == l.ptr('R', 1)
	assert l.calls == ['L', 'R']
	l.calls = []
	assert l.ptr('L', 1) != l.ptr('R', 2)
	assert l.calls == ['L', 'R']
}

fn test_value_and_pointer_operand_order_in_expressions() {
	mut l := EqOrderLog{}
	same := l.val('L', 3) == l.ptr('R', 3)
	assert same
	assert l.calls == ['L', 'R']
	l.calls = []
	different := if l.val('L', 3) != l.ptr('R', 4) { 'yes' } else { 'no' }
	assert different == 'yes'
	assert l.calls == ['L', 'R']
	l.calls = []
	list := [&EqOrderNode{
		id: 1
	}, &EqOrderNode{
		id: 2
	}]
	mut found := 0
	for i in 0 .. list.len {
		if l.val('L', i + 1) == list[i] {
			found++
		}
	}
	assert found == 2
	assert l.calls == ['L', 'L']
}

fn test_nil_pointer_and_struct_value_equality() {
	absent := unsafe { &EqOrderNode(nil) }
	mut l := EqOrderLog{}
	assert !(absent == l.val('a', 1))
	assert !(l.val('b', 1) == absent)
	assert absent != l.val('c', 1)
	assert l.val('d', 1) != absent
	assert l.calls == ['a', 'b', 'c', 'd']
}
