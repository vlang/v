module main

import encoding.base64
import encoding.binary
import hash.crc32
import json2
import net
import net.http
import os

fn test_pkce_s256_matches_rfc7636_vector() {
	verifier := 'dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFOEjXk'
	assert pkce_challenge(verifier) == 'E9Melhoa2OwvFrEMTJguCHaoeK1t8URWbuGJSstw-cM'
}

fn test_short_module_name_and_repo_url_normalization() {
	assert short_module_name('vlang.ui2') == 'ui2'
	assert short_module_name('ui2') == 'ui2'
	assert same_repo_url('https://github.com/vlang/v.git', 'git@github.com:vlang/v')
	assert same_repo_url('https://github.com/vlang/v/', 'https://github.com/vlang/v.git')
	assert !same_repo_url('https://github.com/vlang/v', 'https://github.com/vlang/vpm')
	assert repo_owner('https://github.com/vlang/v.git') == 'vlang'
	assert strip_git_suffix('https://github.com/vlang/v.git') == 'https://github.com/vlang/v'
	assert auth_header_value('site-tok') == 'Bearer site-tok'
	assert auth_header_value('Bearer site-tok') == 'Bearer site-tok'
	mut name, mut version := split_published_version('demo@1.0.0')
	assert name == 'demo' && version == '1.0.0'
	name, version = split_published_version('publisher.demo@v1.2.3')
	assert name == 'publisher.demo' && version == 'v1.2.3'
	name, version = split_published_version('no-version')
	assert name == '' && version == ''
}

fn test_publish_categories_parsing() {
	slugs := publish_categories(['publish', '--categories=web, db', '--category=database',
		'--category=../escape', '--category=web'])
	assert slugs == ['web', 'db', 'database']
	assert publish_categories(['publish']).len == 0
}

fn test_registry_access_token_prefers_origin_credential() {
	os.setenv('VPM_REGISTRY', 'https://vpm.vlang.io', true)
	os.setenv('VPM_TOKEN', 'site-token', true)
	os.setenv('VPM_TOKEN_127_0_0_1', 'glt-gitly', true)
	defer {
		os.unsetenv('VPM_REGISTRY')
		os.unsetenv('VPM_TOKEN')
		os.unsetenv('VPM_TOKEN_127_0_0_1')
	}
	assert registry_access_token('http://127.0.0.1:18083') == 'glt-gitly'
	assert registry_access_token('https://registry.example.com') == 'site-token'
}

fn test_repo_owner_on_site_allows_github_and_gitly() {
	mut owner, mut repo := repo_owner_on_site('https://github.com/vlang/v.git',
		'https://vpm.vlang.io')!
	assert owner == 'vlang' && repo == 'v'
	owner, repo = repo_owner_on_site('https://gitly.example.test/alice/demo.git',
		'http://gitly.example.test')!
	assert owner == 'alice' && repo == 'demo'
}

fn test_make_stored_zip_has_valid_headers_and_crc() {
	dir := os.join_path(os.vtmp_dir(), 'vpm_publish_zip_test')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'v.mod'), "name: 'demo'\n")!
	files := collect_publish_files(dir)
	assert files == ['v.mod']
	archive := make_stored_zip(dir, files)!
	assert archive.len > 30 + 46 + 22
	assert binary.little_endian_u32(archive[0..4]) == 0x04034b50
	cd_offset := int(binary.little_endian_u32(archive[archive.len - 6..archive.len - 2]))
	assert binary.little_endian_u32(archive[cd_offset..cd_offset + 4]) == 0x02014b50
	assert binary.little_endian_u32(archive[archive.len - 22..archive.len - 18]) == 0x06054b50
	content := "name: 'demo'\n".bytes()
	assert binary.little_endian_u32(archive[14..18]) == crc32.sum(content)
	assert binary.little_endian_u32(archive[18..22]) == u32(content.len)
	assert binary.little_endian_u32(archive[22..26]) == u32(content.len)
}

struct FakeAuthHandler {
	allow_push bool
}

fn (h &FakeAuthHandler) handle(req http.Request) http.Response {
	if req.url.starts_with('/api/me') {
		if req.header.get(.authorization) or { '' } != 'Bearer site-token' {
			return http.new_response(http.ResponseConfig{
				status: http.Status.unauthorized
				body:   '{"error":"bad token"}'
			})
		}
		return http.new_response(http.ResponseConfig{
			status: http.Status.ok
			body:   '{"username":"alice"}'
		})
	}
	if req.url.starts_with('/api/repos/') {
		return http.new_response(http.ResponseConfig{
			status: http.Status.ok
			body:   '{"push":${h.allow_push}}'
		})
	}
	return http.new_response(http.ResponseConfig{
		status: http.Status.not_found
		body:   '{"error":"not found"}'
	})
}

fn start_fake_auth_site(allow_push bool) (string, &http.Server) {
	mut srv := &http.Server{
		addr:    '127.0.0.1:0'
		handler: &FakeAuthHandler{ allow_push: allow_push }
	}
	// Choose a port by binding a temporary listener before starting the server.
	mut probe := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	addr := probe.sock.address() or { panic(err) }
	port := addr.port() or { panic(err) }
	probe.close() or {}
	srv.addr = '127.0.0.1:${port}'
	spawn srv.listen_and_serve()
	return 'http://127.0.0.1:${port}', srv
}

fn test_registry_publish_requires_auth_and_push_access() {
	// Auth verification only: no registry disk state is touched by these checks.
	site_url, srv := start_fake_auth_site(false)
	defer {
		srv.shutdown()
	}
	os.setenv('VPM_REGISTRY_AUTH_SITE', site_url, true)
	defer {
		os.unsetenv('VPM_REGISTRY_AUTH_SITE')
	}
	mut r := new_registry()
	archive_bytes := 'hello module'.bytes()
	data := base64.encode(archive_bytes)
	payload := json2.encode(RegistryPublishPayload{
		info:       ModuleInfo{
			name:     'alice.demo'
			version:  '1.0.0'
			checksum: 'sha256:${sha256_hex(archive_bytes)}'
		}
		archive:    data
		repository: 'https://github.com/alice/demo'
	})
	unauth := registry_handle_publish(mut r, 'alice.demo', '1.0.0', payload, RequestOptions{})
	assert unauth.status_code == 401
	denied := registry_handle_publish(mut r, 'alice.demo', '1.0.0', payload,
		RequestOptions{ authorization: 'Bearer site-token' })
	assert denied.status_code == 403
	wrong_ns := json2.encode(RegistryPublishPayload{
		info:       ModuleInfo{
			name:     'bob.demo'
			version:  '1.0.0'
			checksum: 'sha256:${sha256_hex(archive_bytes)}'
		}
		archive:    data
		repository: 'https://github.com/alice/demo'
	})
	wrong := registry_handle_publish(mut r, 'bob.demo', '1.0.0', wrong_ns,
		RequestOptions{ authorization: 'Bearer site-token' })
	assert wrong.status_code == 403
}
