module types

import v.flat
import v.token

struct FastdfaTestBuilder {
mut:
	a   &flat.FlatAst
	pos int
}

fn (mut b FastdfaTestBuilder) add(kind flat.NodeKind, value string, op flat.Op, children []flat.NodeId) flat.NodeId {
	b.pos += 2
	start := b.a.children.len
	for child in children {
		b.a.children << child
	}
	return b.a.add_node(flat.Node{
		kind:           kind
		value:          value
		op:             op
		children_start: start
		children_count: flat.child_count(children.len)
		pos:            token.Pos{ id: 1, offset: b.pos, end: b.pos + 1 }
	})
}

fn fastdfa_test_notices(b &FastdfaTestBuilder, fn_id flat.NodeId) []string {
	mut tc := TypeChecker{
		a:          b.a
		fastdfa:    true
		cur_file:   'fastdfa_test.v'
		fn_context: FunctionCheckContext{ node_id: -1 }
	}
	tc.check_fastdfa_fn(fn_id, *tc.a.node(fn_id))
	return tc.notices.map(it.msg)
}

fn test_fastdfa_definite_uninitialized_read() {
	mut a := flat.FlatAst.new()
	mut b := FastdfaTestBuilder{ a: &a }
	x_decl := b.add(.ident, 'x', .none, [])
	decl := b.add(.decl_assign, '', .assign, [x_decl])
	x_read := b.add(.ident, 'x', .none, [])
	read := b.add(.expr_stmt, '', .none, [x_read])
	fn_id := b.add(.fn_decl, 'f', .none, [decl, read])
	notices := fastdfa_test_notices(&b, fn_id)
	assert notices == ['fastdfa: definite uninitialized read of local `x`'], notices.str()
}

fn test_fastdfa_initialized_on_all_paths() {
	mut a := flat.FlatAst.new()
	mut b := FastdfaTestBuilder{ a: &a }
	x_decl := b.add(.ident, 'x', .none, [])
	decl := b.add(.decl_assign, '', .assign, [x_decl])
	cond := b.add(.ident, 'cond', .none, [])
	x_then := b.add(.ident, 'x', .none, [])
	one := b.add(.int_literal, '1', .none, [])
	then_assign := b.add(.assign, '', .assign, [x_then, one])
	then_block := b.add(.block, '', .none, [then_assign])
	x_else := b.add(.ident, 'x', .none, [])
	two := b.add(.int_literal, '2', .none, [])
	else_assign := b.add(.assign, '', .assign, [x_else, two])
	else_block := b.add(.block, '', .none, [else_assign])
	branch := b.add(.if_expr, '', .none, [cond, then_block, else_block])
	x_read := b.add(.ident, 'x', .none, [])
	read := b.add(.expr_stmt, '', .none, [x_read])
	fn_id := b.add(.fn_decl, 'f', .none, [decl, branch, read])
	assert fastdfa_test_notices(&b, fn_id).len == 0
}

fn test_fastdfa_conditional_init_gives_up() {
	mut a := flat.FlatAst.new()
	mut b := FastdfaTestBuilder{ a: &a }
	x_decl := b.add(.ident, 'x', .none, [])
	decl := b.add(.decl_assign, '', .assign, [x_decl])
	cond := b.add(.ident, 'cond', .none, [])
	x_then := b.add(.ident, 'x', .none, [])
	one := b.add(.int_literal, '1', .none, [])
	then_assign := b.add(.assign, '', .assign, [x_then, one])
	then_block := b.add(.block, '', .none, [then_assign])
	branch := b.add(.if_expr, '', .none, [cond, then_block])
	x_read := b.add(.ident, 'x', .none, [])
	read := b.add(.expr_stmt, '', .none, [x_read])
	fn_id := b.add(.fn_decl, 'f', .none, [decl, branch, read])
	assert fastdfa_test_notices(&b, fn_id).len == 0
}
