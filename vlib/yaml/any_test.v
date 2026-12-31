module yaml

import math

fn test_doc_to_any() ! {
	doc := parse_text('name: app\nports: [80, 443]\n')!
	root := doc.to_any()
	assert root is map[string]Any
	assert root.value('name').string() == 'app'
	// An empty document is the null node.
	assert parse_text('')!.to_any() is Null
}

fn test_decode_into_scalar_and_map() ! {
	assert decode[int]('42')! == 42
	m := decode[map[string]int]('a: 1\nb: 2\n')!
	assert m.len == 2
	assert m['a'] == 1
	assert m['b'] == 2
}

fn test_any_str() ! {
	doc := parse_text('a: hello\nn: 3\n')!
	assert doc.value('a').str() == 'hello'
	assert doc.value('n').str() == '3'
	assert null.str() == 'null'
}

fn test_any_default_to() {
	assert null.default_to(Any('fallback')).string() == 'fallback'
	assert Any('kept').default_to(Any('fallback')).string() == 'kept'
}

fn test_container_value_methods() {
	m := {
		'name': Any('app')
		'list': Any([Any(1), Any(2)])
	}
	assert m.value('name').string() == 'app'
	assert m.value('list[1]').int() == 2
	assert m.value('missing') is Null
	arr := [Any('a'), Any('b')]
	assert arr.value('[0]').string() == 'a'
	assert arr.value('[1]').string() == 'b'
	assert arr.value('[2]') is Null
}

fn test_container_to_yaml_methods() {
	arr := [Any('x'), Any(2)]
	assert arr.to_yaml() == '- "x"\n- 2'
	m := {
		'k': Any('v')
	}
	assert m.to_yaml() == '"k": "v"'
}

fn test_special_float_scalars() ! {
	doc := parse_text('[.inf, -.Inf, +.INF, .NaN, ".inf"]')!
	assert math.is_inf(doc.value('[0]').f64(), 1)
	assert math.is_inf(doc.value('[1]').f64(), -1)
	assert math.is_inf(doc.value('[2]').f64(), 1)
	assert math.is_nan(doc.value('[3]').f64())
	assert doc.value('[4]') is string
	assert doc.to_json() == '[".inf","-.inf",".inf",".nan",".inf"]'
	again := parse_text(doc.to_yaml())!
	assert math.is_nan(again.value('[3]').f64())
	assert again.value('[4]') is string
}
