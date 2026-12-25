import os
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
	replay.set_allowed_endpoints(['https://api.example.com:8443/v1', 'http://localhost'])

	replay.check_endpoint('https://api.example.com:8443/v1/ask?x=1')!
	replay.check_endpoint('https://API.EXAMPLE.COM:8443/v1')!
	replay.check_endpoint('http://localhost:9000/health')!

	for bad in [
		'https://evil.example.com/v1/ask',
		'https://api.example.com/v1/ask',
		'https://api.example.com/v10/ask',
		'http://api.example.com:8443/v1/ask',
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
