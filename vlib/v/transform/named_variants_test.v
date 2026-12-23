module transform

import v.flat
import v.types

fn test_named_variant_display_short_demangles_hidden_structs() {
	assert named_variant_display_short('mod.Expr@variant@Count') == 'Expr.Count'
	assert named_variant_display_short('Expr@variant@Count') == 'Expr.Count'
	assert named_variant_display_short('Opt@variant@Some[int]') == 'Opt[int].Some'
	assert named_variant_display_short('plain.Type') == 'plain.Type'
	assert named_variant_display_short('') == ''
}

fn test_demangle_named_variant_literal_rewrites_type_name_literals() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	named := t.make_string_literal('main.Expr@variant@Count')
	plain := t.make_string_literal('main.Expr')
	other := t.make_int_literal(1)
	demangled := t.demangle_named_variant_literal(named)
	assert demangled != named
	assert a.nodes[int(demangled)].kind == .string_literal
	assert a.nodes[int(demangled)].value == 'main.Expr.Count'
	assert t.demangle_named_variant_literal(plain) == plain
	assert t.demangle_named_variant_literal(other) == other
	assert t.demangle_named_variant_literal(flat.empty_node) == flat.empty_node
}

fn test_named_variant_str_without_payload_metadata_prints_the_display_name() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	expr := t.make_ident('value')
	variant := flat.source_type_id('main.Expr@variant@Count')
	result := t.named_variant_str(expr, variant, false)
	node := a.nodes[int(result)]
	assert node.kind == .string_literal
	assert node.value == 'Expr.Count'
}
