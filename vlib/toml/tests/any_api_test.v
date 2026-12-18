import toml
import toml.ast

fn test_any_scalar_conversions() {
	assert toml.Any(true).int() == 1
	assert toml.Any(2.9).int() == 2
	assert toml.Any(f32(1.5)).f64() == 1.5
	assert toml.Any(f32(2.5)).f32() == f32(2.5)
	assert toml.Any(f64(2.0)).f32() == f32(2.0)
	assert toml.Any(int(3)).i64() == 3
	assert toml.Any(int(-3)).u64() == u64(0)
	assert toml.Any(true).u64() == u64(1)
	assert toml.Any('7').int() == 0
	assert toml.Any('7').i64() == 0
	assert toml.Any('7').u64() == 0
	assert toml.Any('7').f32() == f32(0.0)
	assert toml.Any('7').f64() == 0.0
}

fn test_any_array_and_map_views() {
	table := toml.Any(map[string]toml.Any{
		'a': toml.Any(1)
		'b': toml.Any(2)
	})
	values := table.array().map(it.int())
	assert values.len == 2
	assert 1 in values
	assert 2 in values
	assert table.as_map().len == 2

	list := toml.Any([toml.Any(10), toml.Any(20)])
	assert (list.as_map()['0'] or { toml.Any(0) }).int() == 10
	assert (list.as_map()['1'] or { toml.Any(0) }).int() == 20
	assert list.array().len == 2

	scalar := toml.Any(5)
	assert scalar.array() == [toml.Any(5)]
	assert (scalar.as_map()['0'] or { toml.Any(0) }).int() == 5
}

fn test_any_bool_and_temporal_fallbacks() {
	assert toml.Any('true').bool()
	assert !toml.Any('false').bool()
	assert !toml.Any('not-a-bool').bool()
	assert !toml.Any(1).bool()
	assert toml.Any('x').date() == toml.Date{}
	assert toml.Any('x').time() == toml.Time{}
	assert toml.Any('x').datetime() == toml.DateTime{}
}

fn test_default_to_keeps_a_present_value() {
	assert toml.Any(3).default_to(toml.Any(4)).int() == 3
}

fn test_value_opt() {
	doc := toml.parse_text('a = 1\n[t]\nb = "x"\n')!
	assert doc.value_opt('t.b')!.string() == 'x'
	if _ := doc.value_opt('missing') {
		assert false
	} else {
		assert err.msg() == 'no value for key'
	}
	if _ := doc.value_opt("'unterminated") {
		assert false
	} else {
		assert err.msg() == 'invalid dotted key'
	}
	table := doc.value('t')
	assert table.value_opt('b')!.string() == 'x'
	if _ := table.value_opt('missing') {
		assert false
	} else {
		assert err.msg() == 'no value for key'
	}
}

fn test_empty_key_queries() {
	doc := toml.parse_text('a = 1')!
	assert doc.value('') == toml.Any(toml.Null{})
	assert doc.value('a').value('') == toml.Any(toml.Null{})
}

fn test_query_into_a_scalar_is_null() {
	doc := toml.parse_text('a = 1\nb = [1, 2]\n[t]\nx = "s"')!
	assert doc.value('a.missing') == toml.Any(toml.Null{})
	assert doc.value('t.x.y') == toml.Any(toml.Null{})
	assert doc.value('b[0].c') == toml.Any(toml.Null{})
	if _ := doc.value_opt('a.missing') {
		assert false
	} else {
		assert err.msg() == 'no value for key'
	}
	root := doc.to_any()
	assert root.value('a.missing') == toml.Any(toml.Null{})
	assert root.value('t.x.y') == toml.Any(toml.Null{})
	assert doc.value('a').value('missing.path') == toml.Any(toml.Null{})
	if _ := root.value_opt('a.missing') {
		assert false
	} else {
		assert err.msg() == 'no value for key'
	}
	// Valid paths through tables and arrays still resolve.
	assert doc.value('t.x').string() == 's'
	assert root.value('b[1]').int() == 2
}

fn test_array_value_query() {
	values := toml.parse_text('a = [{ b = 1 }, { b = 2 }]')!.value('a').array()
	assert values.value('[1].b').int() == 2
}

fn test_ast_to_any_null() {
	assert toml.ast_to_any(ast.Value(ast.Null{})) == toml.Any(toml.Null{})
}
