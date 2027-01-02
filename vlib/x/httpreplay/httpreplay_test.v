import os
import strings
import x.httpreplay

fn test_strict_miss_fails_closed() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_strict_miss')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	replay := httpreplay.new(dir, .strict)!
	resp := replay.lookup('GET', 'https://api.example.com/v1/items', '') or {
		assert httpreplay.is_miss(err)
		assert err.msg().contains('strict')
		assert os.ls(dir)!.len == 0
		return
	}
	assert false, 'strict mode must fail on a miss, got ${resp.status}'
}

fn test_record_to_strict_replay_roundtrip() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_roundtrip')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	mut recorder := httpreplay.new(dir, .record)!
	url := 'https://api.example.com/v1/ask'
	body := '{"prompt":"hello"}'
	original := httpreplay.Response{
		status:  201
		headers: {
			'content-type': 'application/json'
		}
		body:    '{"answer":"world"}'
	}
	recorder.store('post', url, body, original)!
	assert os.ls(dir)!.len == 1

	// Canonical body normalization: CRLF and outer whitespace map to the same key.
	replay := httpreplay.load(dir)!
	assert replay.mode == .strict
	got := replay.lookup('POST', url, '  {"prompt":"hello"}\r\n  ')!
	assert got.status == 201
	assert got.headers['content-type'] == 'application/json'
	assert got.body == '{"answer":"world"}'

	// Different canonical bodies remain distinct cassettes.
	replay.lookup('POST', url, '{"prompt":"other"}') or {
		assert httpreplay.is_miss(err)
		return
	}
	assert false, 'a different body must not match the recorded cassette'
}

fn test_endpoint_allowlist() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_allowlist')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	mut replay := httpreplay.new(dir, .strict)!
	replay.set_allowed_endpoints(['https://api.example.com:8443/v1', 'http://localhost',
		'https://[::1]/v1', 'https://[::2]:8443/v1'])

	replay.check_endpoint('https://api.example.com:8443/v1/ask?x=1')!
	replay.check_endpoint('https://API.EXAMPLE.COM:8443/v1')!
	replay.check_endpoint('http://localhost:9000/health')!
	replay.check_endpoint('http://localhost:9000/v1/../health')!
	replay.check_endpoint('https://api.example.com:8443/v1/.well-known/a..b')!
	replay.check_endpoint('https://[::1]:8443/v1/items')!
	replay.check_endpoint('https://[::2]:8443/v1/items')!

	for bad in [
		'https://evil.example.com/v1/ask',
		'https://api.example.com:8443/v1/../admin',
		'https://api.example.com:8443/v1/%2e%2e/admin',
		'https://api.example.com:8443/v1/./ask',
		'https://api.example.com/v1/ask',
		'https://api.example.com/v10/ask',
		'http://api.example.com:8443/v1/ask',
		'https://[::2]:9443/v1/items',
		'https://api.example.com:8443/v1/../../admin',
		'https://api.example.com:8443/v1/%2e%2e/admin',
		'https://api.example.com:8443/v1/%2E%2E/admin',
		'https://api.example.com:8443/v1/..%2fadmin',
		'https://api.example.com:8443/v1/./admin',
		'https://api.example.com:8443/v1/..\\admin',
		'https://api.example.com:8443/v1/%5c..%5cadmin',
	] {
		replay.check_endpoint(bad) or {
			assert err.msg().contains('not in allowlist')
			continue
		}
		assert false, 'expected allowlist rejection for ${bad}'
	}

	replay.lookup('GET', 'https://evil.example.com/v1/ask', '') or {
		assert err.msg().contains('not in allowlist')
		return
	}
	assert false, 'lookup must enforce the allowlist'

	replay.store('GET', 'https://evil.example.com/v1/ask', '', httpreplay.Response{
		status: 200
	}) or {
		assert err.msg().contains('not in allowlist')
		return
	}
	assert false, 'store must enforce the allowlist'
}

fn test_sensitive_headers_redacted_on_disk() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_redaction')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	mut replay := httpreplay.new(dir, .record)!
	url := 'https://api.example.com/v1/secret'
	request_body := '{"api_key":"request-secret-do-not-save"}'
	replay.store('POST', url, request_body, httpreplay.Response{
		status:  200
		headers: {
			'Authorization':       'Bearer top-secret-token'
			'proxy-authorization': 'Basic proxy-secret'
			'X-Api-Key':           'key-secret'
			'Cookie':              'session=secret-cookie'
			'Set-Cookie':          'example=sample-value'
			'content-type':        'application/json'
		}
		body:    '{"ok":true}'
	})!

	// In-memory replay still has the original headers.
	in_memory := replay.lookup('POST', url, request_body)!
	assert in_memory.headers['Authorization'] == 'Bearer top-secret-token'

	files := os.ls(dir)!
	assert files.len == 1
	on_disk := os.read_file(os.join_path(dir, files[0]))!
	assert on_disk.contains('[REDACTED]')
	assert on_disk.contains('"content-type":"application/json"')
	assert on_disk.contains('"status":200')
	for secret in [
		'top-secret-token',
		'proxy-secret',
		'key-secret',
		'secret-cookie',
		'sample-value',
		'request-secret-do-not-save',
	] {
		assert on_disk.contains(secret) == false, 'on-disk cassette leaked ${secret}'
	}

	// save() rewrites cassettes with the same redaction guarantees.
	replay.save()!
	saved := os.read_file(os.join_path(dir, files[0]))!
	assert saved == on_disk
}

fn test_fallthrough_and_record_miss_detection() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_modes')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	for mode in [httpreplay.Mode.record, httpreplay.Mode.fallthrough] {
		replay := httpreplay.new(dir, mode)!
		replay.lookup('GET', 'https://api.example.com/missing', '') or {
			assert httpreplay.is_miss(err)
			assert err.msg().contains('${mode} mode')
			continue
		}
		assert false, '${mode} mode should report a cassette miss'
	}
}

fn test_oversized_cassette_rejected_on_load() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_oversized_load')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	os.mkdir_all(dir)!
	oversized_body := strings.repeat(`x`, httpreplay.max_cassette_bytes + 1)
	os.write_file(os.join_path(dir, 'oversized.json'), '{"key":"abc","method":"GET","url":"https://api.example.com/v1/big","response":{"status":200,"headers":{},"body":"${oversized_body}"}}')!

	httpreplay.load(dir) or {
		assert err.msg().contains('exceeds size limit')
		assert err.msg().contains('${httpreplay.max_cassette_bytes}')
		return
	}
	assert false, 'load must reject a cassette larger than max_cassette_bytes'
}

fn test_oversized_cassette_rejected_on_store() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_oversized_store')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	mut recorder := httpreplay.new(dir, .record)!
	oversized_body := strings.repeat(`x`, httpreplay.max_cassette_bytes + 1)
	recorder.store('GET', 'https://api.example.com/v1/large', '', httpreplay.Response{
		status: 200
		body:   oversized_body
	}) or {
		assert err.msg().contains('exceeds size limit')
		assert os.ls(dir)!.len == 0
		return
	}
	assert false, 'store must reject a cassette larger than max_cassette_bytes'
}

fn test_configured_entry_limit_enforced_on_store() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_entry_limit')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	url := 'https://api.example.com/v1/large'
	mut recorder := httpreplay.new(dir, .record)!
	recorder.max_entry_bytes = 256
	recorder.store('GET', url, '', httpreplay.Response{
		status: 200
		body:   strings.repeat(`x`, 512)
	}) or {
		assert err.msg().contains('exceeds size limit')
		assert err.msg().contains('256')
		assert os.ls(dir)!.len == 0
		return
	}
	assert false, 'store must enforce max_entry_bytes'
}

fn test_store_rejected_in_strict_mode() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_store_strict')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	mut strict := httpreplay.new(dir, .strict)!
	strict.store('GET', 'https://api.example.com/v1/ask', '', httpreplay.Response{
		status: 200
		body:   'synthetic'
	}) or {
		assert err.msg() == 'httpreplay: cannot store cassettes in strict mode'
		assert os.ls(dir)!.len == 0
		return
	}
	assert false, 'strict mode must reject store()'
}

fn test_store_rejected_in_fallthrough_mode() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_store_fallthrough')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	mut fallthrough := httpreplay.new(dir, .fallthrough)!
	fallthrough.store('GET', 'https://api.example.com/v1/ask', '', httpreplay.Response{
		status: 200
		body:   'synthetic'
	}) or {
		assert err.msg().contains('requires .record mode')
		assert os.ls(dir)!.len == 0
		return
	}
	assert false, 'fallthrough mode must reject store()'
}

fn test_allowlist_blocks_store_in_record_mode() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_allowlist_store')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	mut recorder := httpreplay.new(dir, .record)!
	recorder.set_allowed_endpoints(['https://api.example.com/v1'])
	recorder.store('GET', 'https://evil.example.com/v1/ask', '', httpreplay.Response{
		status: 200
		body:   'unapproved'
	}) or {
		assert err.msg().contains('not in allowlist')
		assert os.ls(dir)!.len == 0
		return
	}
	assert false, 'store must reject URLs outside the allowlist'
}

fn test_allowlisted_store_then_strict_lookup() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_allowlist_roundtrip')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	mut recorder := httpreplay.new(dir, .record)!
	recorder.set_allowed_endpoints(['https://api.example.com/v1'])
	url := 'https://api.example.com/v1/ask'
	recorder.store('GET', url, '', httpreplay.Response{
		status: 200
		body:   'approved'
	})!
	assert os.ls(dir)!.len == 1

	mut strict := httpreplay.load(dir)!
	strict.set_allowed_endpoints(['https://api.example.com/v1'])
	assert strict.lookup('GET', url, '')!.body == 'approved'
}

fn test_strict_load_redacts_credential_headers() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_strict_headers')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}

	url := 'https://api.example.com/v1/secret'
	mut recorder := httpreplay.new(dir, .record)!
	recorder.store('GET', url, '', httpreplay.Response{
		status: 200
		body:   'ok'
	})!

	// Simulate a cassette on disk that still carries a credential header.
	path := os.join_path(dir, os.ls(dir)![0])
	on_disk := os.read_file(path)!.replace('"headers":{}', '"headers":{"Authorization":"Bearer injected-token","SET-cookie":"test=value","content-type":"text/plain"}')
	os.write_file(path, on_disk)!

	strict := httpreplay.load(dir)!
	resp := strict.lookup('GET', url, '')!
	assert resp.headers['Authorization'] == httpreplay.redacted_marker
	assert resp.headers['SET-cookie'] == httpreplay.redacted_marker
	assert resp.headers['content-type'] == 'text/plain'
}

fn test_write_limit_cannot_exceed_the_load_limit() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_max_limit')
	os.rmdir_all(dir) or {}
	defer { os.rmdir_all(dir) or {} }
	mut recorder := httpreplay.new(dir, .record)!
	recorder.max_entry_bytes = 2 * httpreplay.max_cassette_bytes
	recorder.store('GET', 'https://example.com', '', httpreplay.Response{
		status: 200
		body:   strings.repeat(`x`, httpreplay.max_cassette_bytes)
	}) or {
		assert err.msg().contains('exceeds size limit')
		assert os.ls(dir)!.len == 0
		return
	}
	assert false, 'a stored entry must fit under the load limit'
}

fn test_load_validates_cassette_key_and_filename() {
	dir := os.join_path(os.vtmp_dir(), 'x_httpreplay_key_format')
	os.rmdir_all(dir) or {}
	defer { os.rmdir_all(dir) or {} }
	os.mkdir_all(dir)!
	for key in ['abc', 'g'.repeat(64), 'a'.repeat(64)] {
		name := if key.starts_with('a') && key.len == 64 { 'b'.repeat(64) } else { key }
		path := os.join_path(dir, '${name}.json')
		os.write_file(path, '{"key":"${key}","method":"GET","url":"https://example.com","response":{"status":200,"headers":{},"body":""}}')!
		httpreplay.load(dir) or {
			assert err.msg().contains('invalid cassette key')
			os.rm(path)!
			continue
		}
		assert false, 'load accepted an invalid key or mismatched filename'
	}
}
