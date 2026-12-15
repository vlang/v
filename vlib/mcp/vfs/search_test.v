module vfs

fn must_build(catalogs []Catalog, limit int) Tree {
	return build(catalogs, limit) or { panic(err.msg()) }
}

fn search_catalog() Catalog {
	return Catalog{
		server:    'docs'
		resources: [
			ResourceDesc{
				uri:         'notes://alpha'
				name:        'Alpha notes'
				description: 'Streaming responses'
			},
			ResourceDesc{
				uri:         'notes://beta'
				name:        'Beta'
				description: 'Unrelated'
			},
		]
		tools:     [
			ToolDesc{
				name:        'search_docs'
				description: 'Search the OpenAPI documentation'
			},
			ToolDesc{
				name:        'do_stuff'
				description: 'Does stuff'
			},
		]
		skills:    [
			SkillDesc{
				uri:         'skill://demo'
				frontmatter: '# Demo\nHandles streaming demos.'
			},
		]
	}
}

fn hit_paths(hits []SearchHit) []string {
	return hits.map(it.path)
}

fn test_search_all_namespaces() {
	tree := must_build([search_catalog()], 65536)
	paths := hit_paths(search(&tree, 'streaming', SearchFilter{}))
	assert paths == ['resources/notes/alpha', 'skills/demo/SKILL.md']
}

fn test_search_scope_flags() {
	tree := must_build([search_catalog()], 65536)
	assert hit_paths(search(&tree, 'streaming', SearchFilter{ tools: true })) == []
	assert hit_paths(search(&tree, 'openapi', SearchFilter{ tools: true })) == [
		'tools/search_docs',
	]
	assert hit_paths(search(&tree, 'openapi', SearchFilter{ resources: true })) == []
	assert hit_paths(search(&tree, 'streaming', SearchFilter{ resources: true })) == [
		'resources/notes/alpha',
	]
	assert hit_paths(search(&tree, 'streaming', SearchFilter{ skills: true })) == [
		'skills/demo/SKILL.md',
	]
	combined := hit_paths(search(&tree, 'streaming', SearchFilter{ resources: true, skills: true }))
	assert combined == ['resources/notes/alpha', 'skills/demo/SKILL.md']
}

fn test_search_case_insensitive() {
	tree := must_build([search_catalog()], 65536)
	lower := hit_paths(search(&tree, 'openapi', SearchFilter{}))
	upper := hit_paths(search(&tree, 'OpenAPI', SearchFilter{}))
	mixed := hit_paths(search(&tree, 'OpEnApI', SearchFilter{}))
	assert lower == upper
	assert lower == mixed
	assert lower.len == 1
}

fn test_search_skill_resolves_to_skill_md() {
	tree := must_build([search_catalog()], 65536)
	paths := hit_paths(search(&tree, 'demo', SearchFilter{ skills: true }))
	assert paths == ['skills/demo/SKILL.md']
}

fn test_search_no_match() {
	tree := must_build([search_catalog()], 65536)
	assert search(&tree, 'zzz-not-there', SearchFilter{}).len == 0
	// An empty query matches every searched file.
	assert search(&tree, '', SearchFilter{}).len > 0
}

fn test_search_uses_merged_views_only() {
	first := Catalog{
		server: 'a'
		tools:  [
			ToolDesc{
				name: 't'
			},
		]
	}
	second := Catalog{
		server: 'b'
		tools:  [
			ToolDesc{
				name: 't'
			},
		]
	}
	tree := must_build([first, second], 65536)
	paths := hit_paths(search(&tree, 't', SearchFilter{ tools: true }))
	assert paths == ['tools/a:t', 'tools/b:t']
}
