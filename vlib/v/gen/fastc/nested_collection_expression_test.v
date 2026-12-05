module fastc

import v.pref

const nested_collection_source = $embed_file('testdata/nested_collection_expression.vv').to_string()

fn test_fastc_map_preserves_enclosing_cast_and_struct_prefix() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate(nested_collection_source, 'nested_collection_expression.v', prefs) or {
		panic(err)
	}
	assert c_source.contains('transform(it)'), c_source
	assert c_source.contains('builtin__array_push('), c_source
}
