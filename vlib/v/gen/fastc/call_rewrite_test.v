module fastc

fn test_fastc_call_head_rewriting_ignores_c_literals() {
	assert fastc_replace_c_call_at_head(r'"m->get(1)" + m->get(id(2))', 'm->get(',
		'replacement()') == r'"m->get(1)" + replacement()'
	assert fastc_replace_c_call_at_head(r'"escaped \" m->get(1)" + m->get(2)', 'm->get(',
		'replacement()') == r'"escaped \" m->get(1)" + replacement()'
	assert fastc_replace_c_name(r'"m->get(2)" + m->get(2)', 'm->get(2)',
		'replacement()', true) == r'"m->get(2)" + replacement()'
}
