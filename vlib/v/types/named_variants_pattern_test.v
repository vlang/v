module types

import v.flat

fn test_named_variant_pattern_binding_finds_the_param_child() {
	mut a := flat.FlatAst.new()
	start := a.begin_children()
	a.add_child(a.add_val(.ident, 'Expr'))
	param := a.add_node(flat.Node{
		kind:  .param
		value: 'n'
	})
	a.add_child(param)
	cond := a.add_node(flat.Node{
		kind:           .selector
		children_start: start
		children_count: 2
	})
	assert named_variant_pattern_binding(&a, a.node(cond))? == param
}

fn test_named_variant_pattern_binding_requires_a_pattern_kind() {
	mut a := flat.FlatAst.new()
	start := a.begin_children()
	a.add_child(a.add_val(.ident, 'Expr'))
	a.add_child(a.add_node(flat.Node{
		kind:  .param
		value: 'n'
	}))
	// An ident with a param child still qualifies, a non-pattern node does not.
	ident := a.add_node(flat.Node{
		kind:           .ident
		children_start: start
		children_count: 2
	})
	assert named_variant_pattern_binding(&a, a.node(ident)) != none
	literal := a.add_node(flat.Node{
		kind:           .int_literal
		children_start: start
		children_count: 2
	})
	assert named_variant_pattern_binding(&a, a.node(literal)) == none
}
