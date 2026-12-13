module fastc

import v.pref

const nested_index_mutation_source = $embed_file('testdata/nested_index_mutation.vv').to_string()

fn test_fastc_nested_index_mutation_generated_c() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate(nested_index_mutation_source, 'nested_index_mutation.v', prefs) or {
		panic(err)
	}
	assert c_source.contains('(*('), c_source
}
