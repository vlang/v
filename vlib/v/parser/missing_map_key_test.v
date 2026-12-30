module parser

import v.pref

fn test_missing_map_key_type() {
	for source in [
		'type Foo = map[]string',
		'struct Aa { m map[]int }',
		'fn f() { _ := map[]int{} }',
		'fn f() { _ := [1]map[]int{} }',
		'fn f(m map[string]map[]int) {}',
	] {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('missing_key.v', source)
		assert p.diagnostics.len == 1, '${source}: ${p.diagnostics}'
		assert p.diagnostics[0].message == 'map key type is missing: use `map[KeyType]ValueType`'
	}
}

fn test_map_key_can_begin_with_an_array_type() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('array_key.v', 'type Lookup = map[[2]int]string\nfn f() { _ := map[[2]int]string{} }')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}
