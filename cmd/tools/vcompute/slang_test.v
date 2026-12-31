module main

import os

fn test_parse_slang_reflection_fixture() ! {
	path := os.join_path(@DIR, 'testdata', 'slang_reflection_v1_1.json')
	entries := parse_slang_reflection(os.read_file(path)!)!
	assert entries.len == 1
	entry := entries[0]
	assert entry.name == 'main'
	assert entry.stage == 'compute'
	assert entry.workgroup_size == [u32(64), 1, 1]
	assert entry.required_capabilities.len == 0
	assert entry.resources.len == 2
	first := entry.resources[0]
	assert first.name == 'a'
	assert first.kind == 'structuredBuffer'
	assert first.access == 'readWrite'
	assert first.group_or_set == 0
	assert first.binding == 0
	assert first.element_type == 'float32'
	assert first.minimum_size == 0
	assert first.layout == ''
	second := entry.resources[1]
	assert second.name == 'b'
	assert second.binding == 1
}

fn test_parse_slang_reflection_binding_space() ! {
	text := '{"parameters":[{"name":"x","binding":{"index":3,"space":4},' +
		'"type":{"baseShape":"sampler","access":"read","resultType":{"scalarType":"float32"}}}],' +
		'"entryPoints":[{"name":"main","stage":"compute","threadGroupSize":[8,4,2],' +
		'"bindings":[{"name":"x","binding":{"index":3,"space":4}}]}]}'
	entries := parse_slang_reflection(text)!
	assert entries.len == 1
	assert entries[0].workgroup_size == [u32(8), 4, 2]
	assert entries[0].resources.len == 1
	resource := entries[0].resources[0]
	assert resource.name == 'x'
	assert resource.kind == 'sampler'
	assert resource.group_or_set == 4
	assert resource.binding == 3
	assert resource.element_type == 'float32'
}

fn test_parse_slang_reflection_sampler_state() ! {
	text := '{"parameters":[{"name":"tex","binding":{"index":0},' +
		'"type":{"kind":"resource","baseShape":"texture2D","resultType":{}}},' +
		'{"name":"samp","binding":{"index":1},"type":{"kind":"samplerState"}}],' +
		'"entryPoints":[{"name":"main","bindings":[{"name":"tex","binding":{"index":0}},' +
		'{"name":"samp","binding":{"index":1}}]}]}'
	entries := parse_slang_reflection(text)!
	assert entries[0].resources.len == 2
	assert entries[0].resources[0].kind == 'texture2D'
	assert entries[0].resources[1].kind == 'samplerState'
}

fn test_parse_slang_reflection_defaults() ! {
	text := '{"parameters":[{"name":"x","binding":{"index":0},' +
		'"type":{"baseShape":"sampler"}}],' +
		'"entryPoints":[{"name":"main","bindings":[{"name":"x","binding":{"index":0}}]}]}'
	entries := parse_slang_reflection(text)!
	assert entries.len == 1
	assert entries[0].stage == 'compute'
	assert entries[0].workgroup_size.len == 0
	assert entries[0].resources.len == 1
	assert entries[0].resources[0].access == ''
	assert entries[0].resources[0].element_type == ''
	assert entries[0].resources[0].group_or_set == 0
}
