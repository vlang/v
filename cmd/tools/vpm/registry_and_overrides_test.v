module main

import os
import rand
import v.vmod

fn test_parse_overrides_accepts_names_refs_and_ranges() {
	overrides := parse_overrides(['vsl: 0.1.60', 'publisher.markdown: ^1.2.3', 'other: feature/topic'])!
	assert overrides.len == 3
	assert overrides[0].name == 'vsl'
	assert overrides[0].version == '0.1.60'
	assert overrides[1].name == 'publisher.markdown'
	assert overrides[1].version == '^1.2.3'
	assert overrides[2].version == 'feature/topic'
}

fn test_parse_overrides_rejects_malformed_or_duplicate_entries() {
	for raw in [['vsl'], ['vsl:'], [': 0.1.60'], [''], ['vsl 0.1.60'], ['vsl: 1', 'vsl: 2'],
		['../vsl: 1'], ['vsl: 1', 'malformed']] {
		mut rejected := false
		parse_overrides(raw) or { rejected = true }
		assert rejected, '${raw} must be rejected before any installation'
	}
}

fn test_overridden_request_keeps_the_source_and_supersedes_constraints() {
	overrides := parse_overrides(['vsl: v0.1.60'])!
	assert overridden_request('vsl@^0.1.47', ['vsl'], overrides) == 'vsl@v0.1.60'
	assert overridden_request('https://example.com/owner/vsl.git@^0.1.47', ['vsl'], overrides) == 'https://example.com/owner/vsl.git@v0.1.60'
	assert overridden_request('git@example.com:owner/vsl.git', ['vsl'], overrides) == 'git@example.com:owner/vsl.git@v0.1.60'
	assert overridden_request('markdown@1.0.0', ['markdown'], overrides) == 'markdown@1.0.0'
}

fn test_override_ranges_remain_constraints_for_checkout_and_locks() {
	overrides := parse_overrides(['vsl: ^0.1.60'])!
	request := overridden_request('vsl@old-tag', ['vsl'], overrides)
	assert request == 'vsl@^0.1.60'
	assert requirement_version(request) == '^0.1.60'
	entry := LockedModule{ requested: request, resolved: 'v0.1.59', url: 'https://example.com/vsl' }
	assert lock_mismatch(entry, request, entry.url).contains('outside')
}

fn test_changed_override_invalidates_the_locked_request() {
	entry := LockedModule{ requested: 'vsl@v0.1.60', resolved: 'v0.1.60', url: 'https://example.com/vsl' }
	request := overridden_request('vsl', ['vsl'], parse_overrides(['vsl: v0.1.61'])!)
	assert lock_mismatch(entry, request, entry.url).contains('records `vsl@v0.1.60`')
	assert lockfile_module_key(request) == lockfile_module_key(entry.requested)
}

fn test_overrides_come_from_root_manifest_data() {
	manifest := vmod.decode("Module {\n\tname: 'root'\n\tdependencies: ['vsl']\n\tdependency_overrides: ['vsl: 0.1.60']\n}\n")!
	overrides := parse_overrides(manifest.unknown['dependency_overrides'] or { []string{} })!
	assert overrides.len == 1
	assert overrides[0].name == 'vsl'
	assert parse_overrides([]string{})! == []
}

fn test_scoped_override_selects_only_the_requiring_edge_and_beats_global() {
	overrides := parse_overrides(['c: v3.0.0', 'parent>c: v1.0.0'])!
	assert overridden_request_for_module('c@v2.0.0', ['c'], 'parent', overrides) == 'c@v1.0.0'
	assert overridden_request_for_module('c@v2.0.0', ['c'], 'other', overrides) == 'c@v3.0.0'
	assert overridden_request('c@v2.0.0', ['c'], overrides) == 'c@v3.0.0'
	assert overridden_request_for_module('c@v2.0.0', ['c'], 'other', parse_overrides(['parent>c: v1.0.0'])!) == 'c@v2.0.0'
	assert parse_overrides(['parent>c: v1.0.0', 'other>c: v2.0.0'])!.len == 2
}

fn workspace_overrides_fixture() string {
	root := os.join_path(os.temp_dir(), 'vpm_overrides_ws_${rand.ulid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'members', 'svc')) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'),
		"Module { name: 'root' workspaces: ['members/*'] dependency_overrides: ['vsl: 1.0.0'] }") or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'members', 'svc', 'v.mod'),
		"Module { name: 'svc' dependency_overrides: ['markdown: 2.0.0', 'vsl: 9.9.9'] }") or {
		panic(err)
	}
	return root
}

fn test_workspace_overrides_merges_members_with_root_winning() {
	root := workspace_overrides_fixture()
	defer {
		os.rmdir_all(root) or {}
	}
	manifest := vmod.from_file(os.join_path(root, 'v.mod')) or { panic(err) }
	overrides := workspace_overrides(root, manifest)!
	assert overrides.len == 2
	assert overrides[0].name == 'vsl'
	assert overrides[0].version == '1.0.0'
	assert overrides[1].name == 'markdown'
	assert overrides[1].version == '2.0.0'
	assert overridden_request('vsl@^1', ['vsl'], overrides) == 'vsl@1.0.0'
	assert overridden_request('markdown@^2', ['markdown'], overrides) == 'markdown@2.0.0'
}

fn test_workspace_overrides_plain_project_uses_root_only() {
	manifest := vmod.decode("Module { name: 'plain' dependency_overrides: ['vsl: 1.0.0'] }")!
	overrides := workspace_overrides('/tmp/plain', manifest)!
	assert overrides.len == 1
	assert overrides[0].name == 'vsl'
}

fn test_workspace_overrides_rejects_malformed_member_override() {
	root := os.join_path(os.temp_dir(), 'vpm_overrides_bad_${rand.ulid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'members', 'svc')) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'root' workspaces: ['members/*'] }") or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'members', 'svc', 'v.mod'),
		"Module { name: 'svc' dependency_overrides: ['malformed'] }") or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	manifest := vmod.from_file(os.join_path(root, 'v.mod')) or { panic(err) }
	mut rejected := false
	workspace_overrides(root, manifest) or { rejected = true }
	assert rejected
}

fn test_scoped_overrides_reject_malformed_and_duplicate_selectors() {
	for raw in [['>c: v1.0.0'], ['parent>: v1.0.0'], ['parent>c>extra: v1.0.0'],
		['parent>c: v1.0.0', 'parent>c: v2.0.0'], ['parent>c'], ['parent>c: ']] {
		mut rejected := false
		parse_overrides(raw) or { rejected = true }
		assert rejected, '${raw}'
	}
}

fn modules_with(names ...string) map[string]Module {
	mut result := map[string]Module{}
	for i, name in names {
		result['mod${i}'] = Module{
			name:    name
			version: '0.0.1'
		}
	}
	return result
}

fn test_apply_overrides_replaces_the_version() {
	mut modules := modules_with('vsl', 'markdown')
	apply_overrides(mut modules, parse_overrides(['vsl: 0.1.60'])!, map[string][]string{})
	assert modules['mod0'].version == '0.1.60'
	// A module no override names is left alone.
	assert modules['mod1'].version == '0.0.1'
}

fn test_apply_overrides_clears_the_range_when_the_override_is_exact() {
	mut modules := map[string]Module{}
	modules['k'] = Module{
		name:          'vsl'
		version:       '0.1.47'
		version_range: '^0.1.47'
	}
	apply_overrides(mut modules, parse_overrides(['vsl: 0.1.60'])!, map[string][]string{})
	assert modules['k'].version == '0.1.60'
	assert modules['k'].version_range == ''
}

fn test_apply_overrides_keeps_a_range_when_the_override_is_one() {
	mut modules := map[string]Module{}
	modules['k'] = Module{
		name:    'vsl'
		version: '0.1.47'
	}
	apply_overrides(mut modules, parse_overrides(['vsl: ^0.1.60'])!, map[string][]string{})
	assert modules['k'].version == '^0.1.60'
	assert modules['k'].version_range == '^0.1.60'
}

fn test_apply_overrides_matches_on_name_not_on_key() {
	// The map key is the dependency string as written, which may carry a version or
	// a URL; the override matches the resolved module name.
	mut modules := map[string]Module{}
	modules['vsl@^0.1.47'] = Module{
		name:    'vsl'
		version: '0.1.47'
	}
	apply_overrides(mut modules, parse_overrides(['vsl: 0.1.60'])!, map[string][]string{})
	assert modules['vsl@^0.1.47'].version == '0.1.60'
}

fn test_apply_overrides_applies_to_every_matching_module() {
	mut modules := modules_with('vsl', 'vsl', 'markdown')
	apply_overrides(mut modules, parse_overrides(['vsl: 0.1.60'])!, map[string][]string{})
	assert modules['mod0'].version == '0.1.60'
	assert modules['mod1'].version == '0.1.60'
	assert modules['mod2'].version == '0.0.1'
}

fn test_apply_overrides_with_no_overrides_changes_nothing() {
	mut modules := modules_with('vsl')
	apply_overrides(mut modules, []Override{}, map[string][]string{})
	assert modules['mod0'].version == '0.0.1'
}

fn module_with_deps(name string, deps ...string) Module {
	mut manifest := vmod.Manifest{}
	manifest.name = name
	manifest.dependencies = deps
	return Module{
		name:     name
		version:  '0.0.1'
		manifest: manifest
	}
}

// build_graph reads the dependencies of every module and returns a map from a module
// name to the names it depends on. This is the graph the selector form of an override
// needs: `vsl>c: 1.0.2` can only be applied where vsl actually asks for c.
fn build_graph(modules map[string]Module) map[string][]string {
	mut graph := map[string][]string{}
	for _, m in modules {
		mut deps := []string{}
		for dep in m.manifest.dependencies {
			name := dep.all_before('@').trim_space()
			if name != '' {
				deps << name
			}
		}
		graph[m.name] = deps
	}
	return graph
}

fn test_build_graph_reads_the_dependencies_of_every_module() {
	mut modules := map[string]Module{}
	modules['a'] = module_with_deps('vsl', 'c', 'markdown')
	modules['b'] = module_with_deps('c')
	graph := build_graph(modules)
	assert graph['vsl'] == ['c', 'markdown']
	assert graph['c'] == []
}

fn test_build_graph_strips_the_version_from_a_dependency() {
	mut modules := map[string]Module{}
	modules['a'] = module_with_deps('vsl', 'c@^1.0.0')
	graph := build_graph(modules)
	assert graph['vsl'] == ['c']
}

fn test_a_selector_override_applies_where_the_requiring_module_asks() {
	mut modules := map[string]Module{}
	modules['a'] = module_with_deps('vsl', 'c')
	modules['b'] = module_with_deps('c')
	graph := build_graph(modules)
	apply_overrides(mut modules, parse_overrides(['vsl>c: 1.0.2'])!, graph)
	assert modules['b'].version == '1.0.2'
}

fn test_a_selector_override_is_skipped_where_the_requiring_module_does_not_ask() {
	// The whole point of the selector: `vsl>c` must not force c where vsl is not the
	// one asking for it.
	mut modules := map[string]Module{}
	modules['a'] = module_with_deps('vsl', 'markdown')
	modules['b'] = module_with_deps('c')
	graph := build_graph(modules)
	apply_overrides(mut modules, parse_overrides(['vsl>c: 1.0.2'])!, graph)
	assert modules['b'].version == '0.0.1'
}

fn test_a_selector_override_applies_to_every_match_when_several_modules_ask() {
	mut modules := map[string]Module{}
	modules['a'] = module_with_deps('vsl', 'c')
	modules['b'] = module_with_deps('other', 'c')
	modules['c'] = module_with_deps('c')
	graph := build_graph(modules)
	apply_overrides(mut modules, parse_overrides(['vsl>c: 1.0.2'])!, graph)
	// Only vsl asks for c, so only that edge is overridden. The module is installed
	// once, so the version is forced regardless of which edge asked.
	assert modules['c'].version == '1.0.2'
}

fn test_parse_override_reads_the_requiring_module() {
	o := parse_override('vsl>c: 1.0.2') or { panic(err) }
	assert o.requiring == 'vsl'
	assert o.name == 'c'
	assert o.version == '1.0.2'
}

fn test_parse_override_without_a_selector_has_no_requiring_module() {
	o := parse_override('vsl: 0.1.60') or { panic(err) }
	assert o.requiring == ''
	assert o.name == 'vsl'
	assert o.version == '0.1.60'
}

fn test_package_hash_ignores_vcs_metadata_and_frames_paths_and_contents() {
	root := os.join_path(os.temp_dir(), 'vpm_hash_' + rand.ulid())
	defer { os.rmdir_all(root) or {} }
	a := os.join_path(root, 'a')
	b := os.join_path(root, 'b')
	os.mkdir_all(os.join_path(a, '.git'))!
	os.mkdir_all(os.join_path(b, '.git'))!
	os.write_file(os.join_path(a, '.git', 'config'), 'clone metadata one')!
	os.write_file(os.join_path(b, '.git', 'config'), 'clone metadata two')!
	os.write_file(os.join_path(a, 'one'), 'ab')!
	os.write_file(os.join_path(a, 'two'), 'c')!
	os.write_file(os.join_path(b, 'one'), 'ab')!
	os.write_file(os.join_path(b, 'two'), 'c')!
	assert dir_sha256(a)! == dir_sha256(b)!
	assert dir_sha256(a)!.len == 64
	os.write_file(os.join_path(a, '.package-config'), 'include hidden package files')!
	assert dir_sha256(a)! != dir_sha256(b)!
	os.write_file(os.join_path(b, '.package-config'), 'include hidden package files')!
	assert dir_sha256(a)! == dir_sha256(b)!
	os.write_file(os.join_path(b, 'one'), 'a')!
	os.write_file(os.join_path(b, 'two'), 'bc')!
	assert dir_sha256(a)! != dir_sha256(b)!
	os.write_file(os.join_path(b, 'one'), 'ab')!
	os.write_file(os.join_path(b, 'two'), 'c')!
	os.rename(os.join_path(b, 'one'), os.join_path(b, 'renamed'))!
	assert dir_sha256(a)! != dir_sha256(b)!
	mut failed := false
	dir_sha256(os.join_path(root, 'missing')) or { failed = true }
	assert failed
}

fn caching_demo_info(name string, version string) ModuleInfo {
	return ModuleInfo{
		name:         name
		version:      version
		description:  'demo'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'sha256:deadbeef'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	}
}

fn new_cache_demo_registry() Registry {
	mut r := new_registry()
	r.add_module(caching_demo_info('alpha', '1.0.0'))
	return r
}

fn test_etag_is_stable_for_the_same_body() {
	assert etag_of('{"a":1}') == etag_of('{"a":1}')
}

fn test_etag_separates_different_bodies() {
	assert etag_of('{"a":1}') != etag_of('{"a":2}')
	assert etag_of('') != etag_of('a')
}

// A bare digest would not be a valid entity tag: the HTTP grammar wraps it in
// double quotes, and a client comparing against an unquoted value would never
// match.
fn test_etag_is_quoted_per_the_http_grammar() {
	tag := etag_of('body')
	assert tag.len >= 2
	assert tag[0] == `"`, 'entity tag does not start with a quote: `${tag}`'
	assert tag[tag.len - 1] == `"`, 'entity tag does not end with a quote: `${tag}`'
	assert !tag[1..tag.len - 1].contains('"'), 'the digest itself contains a quote'
}

fn test_no_conditional_header_sends_the_body() {
	r := new_cache_demo_registry()
	resp := serve(r, 'GET', '/alpha/@latest', map[string]string{}, map[string]string{})
	assert resp.status_code == 200
	assert resp.body.len > 0
	assert resp.etag == etag_of(resp.body)
}

// The point of the entity tag: an unchanged registry costs a header exchange.
fn test_a_matching_if_none_match_gets_304_and_no_body() {
	r := new_cache_demo_registry()
	first := serve(r, 'GET', '/alpha/@latest', map[string]string{}, map[string]string{})
	second := serve(r, 'GET', '/alpha/@latest', map[string]string{}, {
		'If-None-Match': first.etag
	})
	assert second.status_code == 304
	assert second.body == '', 'a 304 carried a body'
	assert second.etag == first.etag
}

fn test_a_stale_if_none_match_gets_the_body_again() {
	r := new_cache_demo_registry()
	stale := etag_of('{"something":"else"}')
	resp := serve(r, 'GET', '/alpha/@latest', map[string]string{}, {
		'If-None-Match': stale
	})
	assert resp.status_code == 200
	assert resp.body.len > 0
}

// Editing the registry changes the body, so a client still holding the old tag
// must be sent the new data rather than told its copy is current.
fn test_publishing_a_new_version_invalidates_the_old_tag() {
	mut r := new_cache_demo_registry()
	first := serve(r, 'GET', '/alpha/@latest', map[string]string{}, map[string]string{})
	r.add_module(caching_demo_info('alpha', '2.0.0'))
	second := serve(r, 'GET', '/alpha/@latest', map[string]string{}, {
		'If-None-Match': first.etag
	})
	assert second.status_code == 200
	assert second.body.contains('2.0.0'), second.body
	assert second.etag != first.etag
}

fn test_an_asterisk_asks_for_whatever_is_current() {
	assert etag_matches('*', etag_of('anything'))
	assert !etag_matches('', etag_of('anything'))
}

// A client may send several tags separated by commas.
fn test_a_comma_separated_list_matches_any_held_tag() {
	want := etag_of('wanted')
	other := etag_of('other')
	assert etag_matches('${other}, ${want}', want)
	assert etag_matches('${other}', want) == false
}

// `W/` marks a weak validator, which still compares equal to the strong tag
// for the same body.
fn test_weak_validator_prefix_matches() {
	tag := etag_of('wanted')
	assert etag_matches('W/${tag}', tag)
	assert etag_matches('W/${tag}', etag_of('other')) == false
}

fn test_malformed_tags_do_not_match() {
	assert etag_matches('not-a-tag', etag_of('body')) == false
	assert etag_matches('"unterminated', etag_of('body')) == false
}

fn test_conditional_requests_do_not_change_not_found_status() {
	r := new_registry()
	for path in ['/unknown', '/unknown/@latest', '/unknown/@v/1.0.0.info'] {
		first := serve(r, 'GET', path, map[string]string{}, map[string]string{})
		assert first.status_code == 404
		second := serve(r, 'GET', path, map[string]string{}, {
			'If-None-Match': first.etag
		})
		assert second.status_code == 404
		assert second.body == first.body
	}
}

fn test_post_never_returns_not_modified() {
	r := new_registry()
	first := serve(r, 'POST', '/config.json', map[string]string{}, map[string]string{})
	second := serve(r, 'POST', '/config.json', map[string]string{}, {
		'If-None-Match': '*'
	})
	assert second.status_code == first.status_code
	assert second.status_code != 304
	assert second.body == first.body
}

fn test_extract_modules_from_search_response() {
	html := '
<a href="/packages/settings" class="navigation">Settings</a>
<a class="package-card__title" href="/packages/spytheman.vtray">vtray</a>
<a class="package-card__title hover:underline cursor-pointer" href="/packages/ui">ui</a>
<a href="/packages/markdown" class="featured package-card__title">markdown</a>
<a class="package-card__title" href="/users/spytheman">spytheman</a>
'
	assert extract_modules_from_search_response(html) == ['spytheman.vtray', 'ui', 'markdown']
}
