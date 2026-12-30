// vtest batch: allowed
module main

import json2
import os

// The registry stores under the working directory, so these tests chdir into
// their own tree rather than leaving `.vpm-registry` behind in the checkout.
const surface_root = os.join_path(os.vtmp_dir(), 'vpm_surface_tests')
const surface_original_dir = os.getwd()

fn surface_info(name string, version string, checksum string) ModuleInfo {
	return ModuleInfo{
		name:         name
		version:      version
		description:  'demo'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     checksum
		features:     map[string][]string{}
	}
}

fn write_archive(content string) string {
	path := os.join_path(surface_root, 'archive_${content.len}.zip')
	os.write_file(path, content) or { panic(err) }
	return path
}

fn testsuite_begin() {
	os.rmdir_all(surface_root) or {}
	os.mkdir_all(surface_root)!
	os.chdir(surface_root)!
}

fn testsuite_end() {
	os.chdir(surface_original_dir) or {}
	os.rmdir_all(surface_root) or {}
}

fn test_load_registry_rejects_a_file_in_place_of_the_registry_directory() {
	os.write_file(registry_dir(), 'blocked')!
	defer { os.rm(registry_dir()) or {} }
	if _ := load_registry() {
		assert false, 'a blocked registry path must not look like a fresh registry'
	} else {
		assert err.msg().contains('failed to read registry index'), err.msg()
		assert err.msg().contains(registry_index_path()), err.msg()
	}
}

fn test_load_registry_rejects_a_dangling_index_link() {
	$if windows {
		return
	}
	os.mkdir_all(registry_dir())!
	defer { os.rmdir_all(registry_dir()) or {} }
	os.symlink('missing.json', registry_index_path())!
	if _ := load_registry() {
		assert false, 'a dangling index link must not look like a fresh registry'
	} else {
		assert err.msg().contains('failed to read registry index'), err.msg()
	}
}

// A missing index is a fresh registry; a damaged one must not look like it.
fn test_load_registry_refuses_a_damaged_index() {
	fresh := load_registry()!
	assert fresh.modules.len == 0
	os.mkdir_all(registry_dir())!
	defer { os.rmdir_all(registry_dir()) or {} }
	missing := load_registry()!
	assert missing.modules.len == 0
	os.write_file(registry_index_path(), '{"modules":')!
	if _ := load_registry() {
		assert false, 'a damaged index must not be loaded as an empty registry'
	} else {
		assert err.msg().contains('index.json'), err.msg()
	}
}

// publish refuses an archive whose bytes do not match the claimed checksum.
// A registry that accepted it would hand out sources nobody vouched for.
fn test_publish_refuses_a_mismatched_checksum() {
	mut r := new_registry()
	archive := write_archive('the real bytes')
	claimed := 'sha256:${'0'.repeat(64)}'
	r.publish(surface_info('alpha', '1.0.0', claimed), archive) or {
		assert err.msg().contains('hashes to'), err.msg()
		return
	}
	assert false, 'publish accepted an archive that does not match its checksum'
}

fn test_publish_records_a_checksum_it_did_not_claim() {
	mut r := new_registry()
	archive := write_archive('the real bytes')
	r.publish(surface_info('alpha', '1.0.0', ''), archive)!
	info := r.get_info('alpha', '1.0.0') or {
		assert false, 'no version was recorded'
		return
	}
	// The bytes are the truth when nothing was claimed.
	assert info.checksum.trim_string_left('sha256:').len == sha256_hex('the real bytes'.bytes()).len, 'no checksum was recorded: `${info.checksum}`'
}

// A published version is immutable: replacing it would change what an existing
// lockfile points at. The second publish is self-consistent — its own bytes
// match its own checksum — so it reaches the immutability check rather than
// failing the integrity one.
fn test_publish_refuses_to_replace_a_version() {
	mut r := new_registry()
	first := write_archive('first bytes')
	checksum := 'sha256:${sha256_hex('first bytes'.bytes())}'
	r.publish(surface_info('alpha', '1.0.0', checksum), first)!
	second := write_archive('different bytes entirely')
	newer := 'sha256:${sha256_hex('different bytes entirely'.bytes())}'
	r.publish(surface_info('alpha', '1.0.0', newer), second) or {
		assert err.msg().contains('already published'), err.msg()
		return
	}
	assert false, 'publish replaced a version that was already published'
}

// Re-publishing identical bytes is a no-op rather than an error, so a retry
// after a partial failure is safe.
fn test_republishing_identical_bytes_is_a_no_op() {
	mut r := new_registry()
	archive := write_archive('same bytes')
	checksum := 'sha256:${sha256_hex('same bytes'.bytes())}'
	r.publish(surface_info('alpha', '1.0.0', checksum), archive)!
	r.publish(surface_info('alpha', '1.0.0', checksum), archive)!
	assert r.changes.len == 1, 'a no-op republish recorded a change'
}

// publish stores the archive where the download route finds it.
fn test_the_artifact_endpoint_serves_a_published_archive() {
	mut r := new_registry()
	archive := write_archive('module sources')
	checksum := 'sha256:${sha256_hex('module sources'.bytes())}'
	r.publish(surface_info('alpha', '1.0.0', checksum), archive)!

	resp := artifact_request(r, '/alpha/@v/1.0.0.zip') or {
		assert false, 'the artifact endpoint did not serve a published archive'
		return
	}
	assert os.read_file(resp.artifact_path)! == 'module sources'
}

fn test_the_artifact_endpoint_refuses_an_unpublished_version() {
	r := new_registry()
	assert artifact_request(r, '/alpha/@v/9.9.9.zip') == none
}

fn test_the_artifact_endpoint_ignores_a_non_artifact_path() {
	r := new_registry()
	assert artifact_request(r, '/alpha/@latest') == none
	assert artifact_request(r, '/alpha/@v/list') == none
	assert artifact_request(r, '/alpha/@v/1.0.0.info') == none
}

// An archive is streamed, so `serve` never hashes a body for it and no 304 can
// apply.
fn test_serve_streams_an_artifact_rather_than_hashing_a_body() {
	mut r := new_registry()
	archive := write_archive('module sources')
	checksum := 'sha256:${sha256_hex('module sources'.bytes())}'
	r.publish(surface_info('alpha', '1.0.0', checksum), archive)!

	resp := serve(r, 'GET', '/alpha/@v/1.0.0.zip', map[string]string{}, map[string]string{})
	assert resp.artifact_path != '', 'a zip route was answered with a body'
	assert resp.status_code == 200
	assert resp.etag == '', 'an artifact carried an entity tag'
}

// The bytes on disk are checked against the index before serving, so a store
// tampered with after publishing is caught here rather than at the client.
fn test_the_artifact_endpoint_refuses_a_tampered_store() {
	mut r := new_registry()
	archive := write_archive('module sources')
	checksum := 'sha256:${sha256_hex('module sources'.bytes())}'
	r.publish(surface_info('alpha', '1.0.0', checksum), archive)!

	os.write_file(artifact_path('alpha', '1.0.0'), 'replaced with something else') or { panic(err) }
	assert artifact_request(r, '/alpha/@v/1.0.0.zip') == none, 'a tampered store was served rather than refused'
}

fn test_publish_rejects_artifact_paths_outside_the_store() {
	archive := write_archive('module sources')
	for name in ['..', '.. ', 'name.', '../outside', '..\\outside', '/outside', 'C:\\outside',
		''] {
		mut r := new_registry()
		r.publish(surface_info(name, '1.0.0', ''), archive) or {
			assert r.modules.len == 0
			continue
		}
		assert false, 'unsafe module name `${name}` was published'
	}
	for version in ['', '..', '.. ', '1.0.0.', '../outside', '..\\outside', 'C:\\outside'] {
		mut r := new_registry()
		r.publish(surface_info('alpha', version, ''), archive) or {
			assert r.modules.len == 0
			continue
		}
		assert false, 'unsafe version `${version}` was published'
	}
}

fn test_artifact_endpoint_requires_metadata_for_existing_files() {
	r := new_registry()
	path := artifact_path('orphan', '1.0.0')
	os.mkdir_all(os.dir(path))!
	os.write_file(path, 'unpublished bytes')!
	assert artifact_request(r, '/orphan/@v/1.0.0.zip') == none
	assert artifact_request(r, '/../@v/1.0.0.zip') == none
}

fn test_artifact_endpoint_accepts_an_uppercase_checksum_claim() {
	mut r := new_registry()
	archive := write_archive('module sources')
	r.publish(surface_info('alpha', '1.0.0', 'SHA256:${sha256_hex('module sources'.bytes())}'), archive)!
	assert artifact_request(r, '/alpha/@v/1.0.0.zip') != none
}

fn test_artifact_endpoint_requires_a_get_request() {
	mut r := new_registry()
	archive := write_archive('module sources')
	r.publish(surface_info('alpha', '1.0.0', 'sha256:${sha256_hex('module sources'.bytes())}'), archive)!
	response := serve(r, 'POST', '/alpha/@v/1.0.0.zip', map[string]string{}, map[string]string{})
	assert response.artifact_path == ''
}

fn test_artifact_endpoint_requires_a_recorded_checksum() {
	mut r := new_registry()
	archive := write_archive('module sources')
	r.publish(surface_info('alpha', '1.0.0', 'sha256:${sha256_hex('module sources'.bytes())}'), archive)!
	r.modules['alpha'].versions[0] = surface_info('alpha', '1.0.0', '')
	assert artifact_request(r, '/alpha/@v/1.0.0.zip') == none
}

fn test_checksumless_publish_preserves_metadata_and_can_be_retried() {
	mut r := new_registry()
	archive := write_archive('module sources')
	info := ModuleInfo{
		...surface_info('alpha', '1.0.0', '')
		published_at: '2024-01-01T00:00:00Z'
		yanked:       true
	}
	r.publish(info, archive)!
	published := r.get_info('alpha', '1.0.0') or { panic('publication was not recorded') }
	assert published.published_at == info.published_at
	assert published.yanked
	r.publish(info, archive)!
	assert r.changes.len == 1
}

// A registry without a feed file still answers the route, with an empty array,
// so a client can tell "nothing published" from "route missing".
fn test_the_advisories_endpoint_serves_an_empty_feed_without_a_file() {
	os.rm(registry_advisories_path()) or {}
	r := new_registry()
	response := serve(r, 'GET', '/advisories.json', map[string]string{}, map[string]string{})
	assert response.status_code == 200
	assert json2.decode[[]Advisory](response.body)! == []Advisory{}
}

fn test_the_advisories_endpoint_serves_the_registry_feed_file() {
	os.mkdir_all(registry_dir())!
	os.write_file(registry_advisories_path(), '[{"id":"V-2026-0001","module":"alpha","affected":">=1.0.0 <1.2.0","severity":"high","summary":"demo","url":"https://example.com"}]')!
	defer {
		os.rm(registry_advisories_path()) or {}
	}
	r := new_registry()
	response := serve(r, 'GET', '/advisories.json', map[string]string{}, map[string]string{})
	assert response.status_code == 200
	advisories := json2.decode[[]Advisory](response.body)!
	assert advisories.len == 1
	assert advisories[0].id == 'V-2026-0001'
	assert advisories[0].module == 'alpha'
	assert advisories[0].affected == '>=1.0.0 <1.2.0'
}

// A feed that cannot be parsed is a server error, never an empty feed: an
// empty feed would tell a client there is nothing to fix.
fn test_the_advisories_endpoint_reports_an_unparseable_feed() {
	os.mkdir_all(registry_dir())!
	os.write_file(registry_advisories_path(), 'not an advisory feed')!
	defer {
		os.rm(registry_advisories_path()) or {}
	}
	response := serve(new_registry(), 'GET', '/advisories.json', map[string]string{}, map[string]string{})
	assert response.status_code == 500
}

fn test_accepted_checksum_spellings_reach_spdx_and_preserve_immutability() {
	archive := write_archive('verified sources')
	actual := sha256_hex('verified sources'.bytes())
	for claimed in [actual, 'SHA256:${actual}', ''] {
		mut r := new_registry()
		info := surface_info('normalized', '1.0.0', claimed)
		r.publish(info, archive)!
		document := r.spdx_document('https://example.com/spdx', 'https://example.com/downloads')
		assert document.packages.len == 1
		assert document.packages[0].checksums.len == 1, 'SPDX lost checksum `${claimed}`'
		assert document.packages[0].checksums[0].algorithm == 'SHA256'
		assert document.packages[0].checksums[0].checksum_value == actual
		published := r.get_info('normalized', '1.0.0') or { panic('publication was not recorded') }
		assert published.checksum == 'sha256:${actual}'
		before := r.export_json()
		for retry in ['', actual, 'sha256:${actual}', 'SHA256:${actual}'] {
			r.publish(surface_info('normalized', '1.0.0', retry), archive)!
			assert r.export_json() == before
		}
		replacement := write_archive('replacement sources')
		r.publish(surface_info('normalized', '1.0.0', ''), replacement) or {
			assert err.msg().contains('already published')
			assert r.export_json() == before
			assert os.read_file(artifact_path('normalized', '1.0.0'))! == 'verified sources'
			continue
		}
		assert false, 'replacement bytes overwrote a published version'
	}
}

fn test_the_advisories_endpoint_reports_an_unreadable_feed() {
	path := registry_advisories_path()
	os.mkdir_all(path)!
	defer { os.rmdir(path) or {} }
	response := serve(new_registry(), 'GET', '/advisories.json', map[string]string{}, map[string]string{})
	assert response.status_code == 500
}

fn test_new_registry_is_empty() {
	r := new_registry()
	assert r.modules.len == 0
}

fn test_add_module() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  'A test module'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'abc123'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	})
	assert r.modules.len == 1
	assert r.modules['testmod'].versions.len == 1
	assert r.modules['testmod'].versions[0].version == '1.0.0'
}

fn test_list_versions() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '2.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.5.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	versions := r.list_versions('testmod')
	assert versions.len == 3
	assert versions[0] == '2.0.0'
	assert versions[1] == '1.5.0'
	assert versions[2] == '1.0.0'
}

fn test_get_info() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  'A test module'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'abc123'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	})
	info := r.get_info('testmod', '1.0.0') or {
		assert false
		return
	}
	assert info.name == 'testmod'
	assert info.version == '1.0.0'
	assert info.description == 'A test module'
	assert info.license == 'MIT'
	assert info.checksum == 'abc123'
}

fn test_get_info_not_found() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	assert r.get_info('testmod', '2.0.0') == none
	assert r.get_info('othermod', '1.0.0') == none
}

fn test_get_latest() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '2.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	latest := r.get_latest('testmod') or {
		assert false
		return
	}
	assert latest.version == '2.0.0'
}

fn test_get_latest_skips_yanked() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '2.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	r.yank('testmod', '2.0.0')
	latest := r.get_latest('testmod') or {
		assert false
		return
	}
	assert latest.version == '1.0.0'
}

fn test_yank_and_unyank() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	assert r.yank('testmod', '1.0.0') == true
	info := r.get_info('testmod', '1.0.0') or {
		assert false
		return
	}
	assert info.yanked == true
	assert r.unyank('testmod', '1.0.0') == true
	info2 := r.get_info('testmod', '1.0.0') or {
		assert false
		return
	}
	assert info2.yanked == false
}

fn test_yank_not_found() {
	mut r := new_registry()
	assert r.yank('testmod', '1.0.0') == false
	assert r.unyank('testmod', '1.0.0') == false
}

fn test_search() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  'A test module'
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	r.add_module(ModuleInfo{
		name:         'othermod'
		version:      '1.0.0'
		description:  'Another module'
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	results := r.search('test')
	assert results.len == 1
	assert results[0].name == 'testmod'
}

fn test_search_matches_a_version_description() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'foomod'
		version:      '1.0.0'
		description:  'A JSON parser'
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	results := r.search('JSON')
	assert results.len == 1
	assert results[0].name == 'foomod'
}

fn test_search_does_not_duplicate_a_module_matching_name_and_description() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'jsonmod'
		version:      '1.0.0'
		description:  'A json parser'
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	results := r.search('json')
	assert results.len == 1
}

fn test_search_no_match() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  'A test module'
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	results := r.search('nonexistent')
	assert results.len == 0
}

fn test_export_import_json() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  'A test module'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'abc123'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	})
	data := r.export_json()
	r2 := import_json(data) or {
		assert false
		return
	}
	assert r2.modules.len == 1
	assert r2.modules['testmod'].versions.len == 1
	assert r2.modules['testmod'].versions[0].version == '1.0.0'
}

fn test_handle_request_list_versions() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	result := handle_request(r, 'GET', '/testmod/@v/list', map[string]string{})
	versions := json2.decode[[]string](result) or {
		assert false
		return
	}
	assert versions.len == 1
	assert versions[0] == '1.0.0'
}

fn test_handle_request_get_info() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  'A test module'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'abc123'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	})
	result := handle_request(r, 'GET', '/testmod/@v/1.0.0.info', map[string]string{})
	info := json2.decode[ModuleInfo](result) or {
		assert false
		return
	}
	assert info.name == 'testmod'
	assert info.version == '1.0.0'
}

fn test_handle_request_get_latest() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '2.0.0'
		description:  ''
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	result := handle_request(r, 'GET', '/testmod/@latest', map[string]string{})
	info := json2.decode[ModuleInfo](result) or {
		assert false
		return
	}
	assert info.version == '2.0.0'
}

fn test_handle_request_unknown_module_lists_empty() {
	r := new_registry()
	result := handle_request(r, 'GET', '/nonexistent/@v/list', map[string]string{})
	versions := json2.decode[[]string](result) or {
		assert false
		return
	}
	assert versions.len == 0
}

fn test_handle_request_not_found() {
	r := new_registry()
	result := handle_request(r, 'GET', '/nonexistent/@v/1.0.0.info', map[string]string{})
	assert result.contains('not found')
}

fn test_handle_request_config() {
	// The key is read from the environment at request time, so it is cleared
	// here to make the assertion about an unsigned registry deterministic.
	os.unsetenv(registry_key_env)
	r := new_registry()
	result := handle_request(r, 'GET', '/config.json', map[string]string{})
	config := json2.decode[RegistryConfig](result) or {
		assert false
		return
	}
	assert config.dl != ''
	assert config.api != ''
	assert config.public_key == '', config.public_key
}

fn test_handle_request_search() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  'A test module'
		license:      ''
		dependencies: map[string]string{}
		checksum:     ''
		published_at: ''
		features:     map[string][]string{}
	})
	result := handle_request(r, 'GET', '/api/search', map[string]string{
		'q': 'test'
	})
	results := json2.decode[[]RegistryEntry](result) or {
		assert false
		return
	}
	assert results.len == 1
	assert results[0].name == 'testmod'
}

fn test_handle_request_module_metadata() {
	mut r := new_registry()
	r.add_module(ModuleInfo{
		name:         'testmod'
		version:      '1.0.0'
		description:  'A test module'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'abc123'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	})
	result := handle_request(r, 'GET', '/api/modules/testmod', map[string]string{})
	entry := json2.decode[RegistryEntry](result) or {
		assert false
		return
	}
	assert entry.name == 'testmod'
	assert entry.versions.len == 1
}
