module main

import json2
import net.http
import os
import sync
import test_utils

fn test_registry_archive_base_resolves_configuration_url_references() {
	assert resolve_registry_archive_base('https://registry.invalid/prefix', '/')! == 'https://registry.invalid'
	assert resolve_registry_archive_base('https://registry.invalid/prefix', 'archives/')! == 'https://registry.invalid/prefix/archives'
	assert resolve_registry_archive_base('https://registry.invalid', '//cdn.invalid/archives')! == 'https://cdn.invalid/archives'
	assert resolve_registry_archive_base('https://registry.invalid', 'http://cdn.invalid/archives/')! == 'http://cdn.invalid/archives'
	for invalid in ['', 'file:///archives', 'data:text/plain,archives', 'https://example.com/downloads'] {
		if result := resolve_registry_archive_base('https://registry.invalid', invalid) {
			assert false, 'accepted unusable archive base ${result}'
		}
	}
}

// These tests never bind a port. The protocol is exercised through the two pure
// functions the fetches are built from, so a failure here names a field or a
// status rule rather than a networking problem. What that leaves uncovered is the
// request itself, which route is asked for and under which token:
// registry_server_test.v asserts the routes against a bound port, but no test in
// this tree asserts that the `Authorization` header `vpm_http_request` builds
// actually reaches the server. The tests at the foot of this file cover that hop.
//
// The bodies below are copied from what `registry.v` puts on the wire. Keeping
// them literal rather than deriving them from `json2.encode` is the point: only a
// hand-copied body can fail when the two halves of the protocol drift.

// What `/<module>/@v/1.0.0.info` answers for a version that declares one
// dependency and one feature.
const client_info_body = '{"name":"alpha","version":"1.0.0","description":"A demo module","license":"MIT","dependencies":{"vtray":"^1.2.0"},"checksum":"sha256:deadbeef","published_at":"2024-01-01T00:00:00Z","features":{"default":["net","os"]},"yanked":false}'

const client_registry_url = 'https://vpm.example.com'

fn client_demo_info() ModuleInfo {
	return ModuleInfo{
		name:         'alpha'
		version:      '1.0.0'
		description:  'A demo module'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'sha256:deadbeef'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	}
}

fn client_demo_module() RegistryModule {
	return RegistryModule{
		name:         'alpha'
		version:      '1.0.0'
		description:  'A demo module'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'sha256:deadbeef'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	}
}

// The single assertion that keeps the client's type in step with the server's.
// Both structs are encoded by the same encoder, so a field renamed, dropped or
// added on either side changes one of these two strings and fails here, whatever
// the field happens to be called.
fn test_the_client_and_server_field_names_agree() {
	server_bytes := json2.encode(client_demo_info())
	client_bytes := json2.encode(client_demo_module())
	assert server_bytes == client_bytes, 'the client decodes a different module than the server serves:\n served:  ${server_bytes}\n decoded: ${client_bytes}'
}

// The literal body must be the one the server actually emits, or the test above
// would be checking a fixture nobody serves. This is the one comparison that
// fails when `json2` changes its layout rather than when the protocol does; the
// remedy there is to re-copy the body, not to loosen the test.
fn test_the_info_body_is_the_one_the_server_encodes() {
	assert json2.encode(client_demo_info()) == '{"name":"alpha","version":"1.0.0","description":"A demo module","license":"MIT","dependencies":{},"checksum":"sha256:deadbeef","published_at":"2024-01-01T00:00:00Z","features":{},"yanked":false}', json2.encode(client_demo_info())
}

fn test_the_info_body_decodes_field_by_field() {
	info := decode_registry_module(client_registry_url, 'alpha', '1.0.0', client_info_body) or {
		assert false, 'the info body did not decode: ${err.msg()}'
		return
	}
	assert info.name == 'alpha'
	assert info.version == '1.0.0'
	assert info.description == 'A demo module'
	assert info.license == 'MIT'
	assert info.dependencies['vtray'] == '^1.2.0'
	assert info.checksum == 'sha256:deadbeef'
	assert info.published_at == '2024-01-01T00:00:00Z'
	assert info.features['default'] == ['net', 'os']
	assert info.yanked == false
}

fn test_registry_metadata_for_another_module_is_rejected() {
	wrong_name_body := client_info_body.replace('"name":"alpha"', '"name":"beta"')
	decode_registry_module(client_registry_url, 'alpha', '', wrong_name_body) or { return }
	assert false, 'metadata for another module was accepted for the requested route'
}

fn test_registry_metadata_for_another_version_is_rejected() {
	wrong_version_body := client_info_body.replace('"version":"1.0.0"', '"version":"2.0.0"')
	decode_registry_module(client_registry_url, 'alpha', '1.0.0', wrong_version_body) or { return }
	assert false, 'metadata for another version was accepted for the requested route'
}

// The status line is the contract, and a 404 is the only failure status the
// router can produce.
fn test_a_404_answer_is_absent() {
	assert registry_answer_is_absent(404, client_info_body)
	assert registry_answer_is_absent(404, not_found_body)
}

// A registry reached through something that rewrites status lines answers the
// not-found body with a 200. Reading it as a module would hand back a struct with
// an empty name, which no caller can tell from a real one.
fn test_a_not_found_body_is_noticed_whatever_the_status() {
	assert registry_answer_is_absent(200, not_found_body)
	assert !registry_answer_is_absent(200, client_info_body)
	// A 304 is "your copy is current", which this client cannot act on because it
	// never sends a conditional request; it must be reported, not read as absence.
	assert !registry_answer_is_absent(304, '')
}

// What the fetches do with an absent answer: an error, so a caller can go on to
// the next candidate registry, rather than a module that installs nothing.
fn test_the_not_found_body_is_an_error_not_an_empty_module() {
	decode_registry_module(client_registry_url, 'alpha', '', not_found_body) or { return }
	assert false, 'the not-found body was decoded as a module'
}

fn test_the_not_found_body_is_not_an_empty_version_list() {
	decode_registry_versions(client_registry_url, 'alpha', not_found_body) or { return }
	assert false, 'the not-found body was decoded as a version list'
}

// An answer that is not JSON at all is a proxy's page or a truncated body, and is
// reported as such rather than as a module.
fn test_a_body_that_is_not_a_module_is_an_error() {
	decode_registry_module(client_registry_url, 'alpha', '', '<html>502 Bad Gateway</html>') or { return }
	assert false, 'an html error page was decoded as a module'
}

fn test_the_version_list_body_decodes_highest_first() {
	versions := decode_registry_versions(client_registry_url, 'alpha', '["2.0.0","1.5.0","1.0.0"]') or {
		assert false, 'the version list did not decode: ${err.msg()}'
		return
	}
	assert versions == ['2.0.0', '1.5.0', '1.0.0']
}

// An unknown module answers 200 with an empty array, so a registry that has never
// heard of it is a usable answer rather than a failure.
fn test_an_empty_version_list_is_not_an_error() {
	versions := decode_registry_versions(client_registry_url, 'unknown', '[]') or {
		assert false, 'an empty version list was reported as an error: ${err.msg()}'
		return
	}
	assert versions.len == 0
}

// --- the token on the wire ---

// Everything above is either a pure function or a route answered without a
// credential, so nothing has yet observed the one hop that matters for a private
// registry: the header `vpm_http_request` builds from `registry_token` leaving
// the process. These tests bind a real port, send a real request through
// `registry_http_get` and read back the header the server received, so the assertion
// is about bytes on a socket rather than about which variable was parsed.
//
// The handler answers with the `Authorization` header it was sent instead of
// recording it in a field. The value has then crossed a socket in both
// directions, which is the thing under test, and a value read back from a
// response needs no lock against the thread that served it.
struct TokenEchoHandler {}

fn (mut h TokenEchoHandler) handle(req http.Request) http.Response {
	return http.Response{
		status_code: 200
		body:        req.header.get(.authorization) or { '' }
	}
}

// RunningTokenEcho is an echo server that has finished binding its port.
struct RunningTokenEcho {
mut:
	base   string
	server test_utils.MockHttpServer
}

fn start_token_echo() !RunningTokenEcho {
	server := test_utils.start_mock_http_server(TokenEchoHandler{})!
	return RunningTokenEcho{
		base:   server.base_url
		server: server
	}
}

// The echo server is reached as `127.0.0.1`, which folds to the scoped name
// below. The other two are named so a case can set one without disturbing the
// next: the scoped variable is this host's, the other one is a token that
// belongs to a different registry entirely.
const wire_scoped_token_var = 'VPM_TOKEN_127_0_0_1'
const wire_fallback_token_var = 'VPM_TOKEN'
const wire_other_host_token_var = 'VPM_TOKEN_VPM_EXAMPLE_COM'

// clear_wire_tokens removes every variable any case below sets, so the
// environment the suite started with cannot decide a case and one case cannot
// leak its token into the next.
fn clear_wire_tokens() {
	os.unsetenv('VPM_REGISTRY')
	os.unsetenv(wire_scoped_token_var)
	os.unsetenv(wire_fallback_token_var)
	os.unsetenv(wire_other_host_token_var)
}

// authorization_on_the_wire asks the echo server for a protocol route and
// returns the `Authorization` header it received, or '' when it received none.
fn authorization_on_the_wire(base string) !string {
	resp := registry_http_get('${base}/alpha/@v/list')!
	return resp.body.trim_space()
}

// A token scoped to the host being asked is what the server reads, so the
// scoped name is not only parsed but carried across the connection.
fn test_the_scoped_token_reaches_the_server() {
	clear_wire_tokens()
	mut running := start_token_echo() or {
		assert false, 'the echo server did not start: ${err.msg()}'
		return
	}
	os.setenv(wire_scoped_token_var, 'tok-scoped', true)
	defer {
		running.server.close()
		clear_wire_tokens()
	}
	seen := authorization_on_the_wire(running.base) or {
		assert false, 'the request did not reach the server: ${err.msg()}'
		return
	}
	assert seen == 'Bearer tok-scoped', 'the server received `${seen}`, not the scoped token'
}

// The unqualified variable is the fallback for a machine with one private
// registry, and it is carried the same way.
fn test_the_fallback_token_reaches_the_server() {
	clear_wire_tokens()
	mut running := start_token_echo() or {
		assert false, 'the echo server did not start: ${err.msg()}'
		return
	}
	os.setenv(wire_fallback_token_var, 'tok-fallback', true)
	os.setenv('VPM_REGISTRY', running.base, true)
	defer {
		running.server.close()
		clear_wire_tokens()
	}
	seen := authorization_on_the_wire(running.base) or {
		assert false, 'the request did not reach the server: ${err.msg()}'
		return
	}
	assert seen == 'Bearer tok-fallback', 'the server received `${seen}`, not the fallback token'
}

// With nothing configured the header is absent rather than empty, because
// `vpm_http_request` adds it only when `registry_token` returns something.
fn test_no_configured_token_sends_no_authorization_header() {
	clear_wire_tokens()
	mut running := start_token_echo() or {
		assert false, 'the echo server did not start: ${err.msg()}'
		return
	}
	defer {
		running.server.close()
		clear_wire_tokens()
	}
	seen := authorization_on_the_wire(running.base) or {
		assert false, 'the request did not reach the server: ${err.msg()}'
		return
	}
	assert seen == '', 'the server received `${seen}` with no token configured'
}

// A token scoped to another host must not be sent here. That is the leak the
// scoped name exists to prevent, and only the wire shows it does not happen.
fn test_a_token_scoped_to_another_host_is_not_sent() {
	clear_wire_tokens()
	mut running := start_token_echo() or {
		assert false, 'the echo server did not start: ${err.msg()}'
		return
	}
	os.setenv(wire_other_host_token_var, 'tok-elsewhere', true)
	defer {
		running.server.close()
		clear_wire_tokens()
	}
	seen := authorization_on_the_wire(running.base) or {
		assert false, 'the request did not reach the server: ${err.msg()}'
		return
	}
	assert seen == '', 'the server received `${seen}`, a token scoped to another host'
}

fn test_public_metadata_requests_do_not_send_registry_tokens() {
	clear_wire_tokens()
	mut running := start_token_echo()!
	os.setenv(wire_fallback_token_var, 'private-secret', true)
	os.setenv(wire_scoped_token_var, 'scoped-secret', true)
	os.setenv('VPM_REGISTRY', running.base, true)
	defer {
		running.server.close()
		clear_wire_tokens()
	}
	// Even metadata served on the registry's own host must not inherit its token.
	response := vpm_http_get('${running.base}/api/packages/alpha')!
	assert response.body == ''
}

fn test_unqualified_token_is_not_sent_to_another_registry_port() {
	clear_wire_tokens()
	mut running := start_token_echo()!
	os.setenv(wire_fallback_token_var, 'private-secret', true)
	os.setenv('VPM_REGISTRY', 'http://127.0.0.1:1', true)
	defer {
		running.server.close()
		clear_wire_tokens()
	}
	assert authorization_on_the_wire(running.base)! == ''
}

// The registry is one metadata source among several, so these tests answer each
// source in-process on loopback and record every path it was asked for. What
// proves the wiring is not that a module resolves, but which source answered
// which route, and in which order.

// SourceLog records the paths a test endpoint was asked for. It is held by
// reference, because the server answers requests from a copy of the handler it
// was given and a copy would otherwise record into a struct nobody reads.
struct SourceLog {
mut:
	mutex &sync.Mutex = sync.new_mutex()
	asked []string
}

fn (mut log SourceLog) record(path string) {
	log.mutex.lock()
	defer { log.mutex.unlock() }
	log.asked << path
}

fn (mut log SourceLog) requests() []string {
	log.mutex.lock()
	defer { log.mutex.unlock() }
	return log.asked.clone()
}

// SourceHandler answers the routes of one metadata source and 404s anything
// else, which is both what a server that does not hold a module does and what a
// host that does not speak a route at all does.
struct SourceHandler {
	paths map[string]string
mut:
	log &SourceLog
}

fn (mut h SourceHandler) handle(req http.Request) http.Response {
	path := req.url.all_before('?')
	h.log.record(path)
	body := h.paths[path] or {
		return http.new_response(http.ResponseConfig{
			status: .not_found
			body:   '{"error": "not found"}'
		})
	}
	return http.new_response(http.ResponseConfig{
		status: .ok
		body:   body
	})
}

// RunningSource is a test endpoint that has finished binding its port.
struct RunningSource {
	base string
mut:
	server test_utils.MockHttpServer
	log    &SourceLog
}

fn start_source(paths map[string]string) !RunningSource {
	mut log := &SourceLog{}
	server := test_utils.start_mock_http_server(SourceHandler{
		paths: paths
		log:   log
	})!
	return RunningSource{
		base:   server.base_url
		server: server
		log:    log
	}
}

// vpm_module_body is what `/api/packages/<name>` answers: the metadata the
// existing install path clones a repository from.
fn vpm_module_body(name string, url string) string {
	return json2.encode(ModuleVpmInfo{
		name:         name
		url:          url
		vcs:          'git'
		nr_downloads: 7
	})
}

fn registry_module_body(name string, version string) string {
	return json2.encode(RegistryModule{
		name:         name
		version:      version
		description:  'served by a registry'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'sha256:demo'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	})
}

// What `registry.v` serves at `/config.json` today: fixed placeholder values
// for `dl` and `api`, so the archive base of the reference registry is not one.
const placeholder_config_body = '{"dl":"https://example.com/downloads","api":"https://example.com/api","auth_required":false,"public_key":""}'

const served_config_body = '{"dl":"https://artifacts.alpharegistry.io/modules","api":"https://alpharegistry.io/api","auth_required":false,"public_key":""}'

const registry_test_module_url = 'https://github.com/example/alpha'

// resolve_from_sources resolves `name` with `registry_base` as the only
// configured registry and `selector` naming the vpm servers, and restores the
// environment afterwards: a resolution records the server it used there, and a
// recorded port this test has closed by now would send a later test looking for
// a server that is gone.
fn resolve_from_sources(name string, registry_base string, mut selector VpmInstallServerSelector) !ModuleVpmInfo {
	saved_registry := os.getenv_opt(registry_url_env) or { '' }
	saved_selected := os.getenv(selected_server_url_env)
	defer {
		os.setenv(registry_url_env, saved_registry, true)
		os.setenv(selected_server_url_env, saved_selected, true)
	}
	if registry_base == '' {
		os.unsetenv(registry_url_env)
	} else {
		os.setenv(registry_url_env, registry_base, true)
	}
	// The selected server starts unset, or the loop prefers a server an earlier
	// resolution recorded instead of the candidates this one gave it.
	os.setenv(selected_server_url_env, '', true)
	return get_mod_vpm_info_with_selector(name, mut selector)
}

// A registry that answers `200` with an empty version list has never heard of
// the module. Reading that as a hit would pin the registry that answered first
// as the source of a module it does not hold, and the install would then fail
// naming neither a module nor a registry.
fn test_an_empty_version_list_is_not_a_hit() {
	mut registry := start_source({
		'/alpha/@v/list': '[]'
	})!
	defer {
		registry.server.close()
	}
	mut server := start_source({
		'/api/packages/alpha': vpm_module_body('alpha', registry_test_module_url)
	})!
	defer {
		server.server.close()
	}
	mut selector := VpmInstallServerSelector{
		candidate_urls: [server.base]
	}
	mod := resolve_from_sources('alpha', registry.base, mut selector) or {
		assert false, 'a registry that does not hold the module stopped the resolution: ${err.msg()}'
		return
	}
	assert mod.url == registry_test_module_url, mod.url
	// The registry was asked, and the server that holds the module answered.
	assert registry.log.requests() == ['/alpha/@v/list'], registry.log.requests().join(', ')
	assert server.log.requests() == ['/api/packages/alpha'], server.log.requests().join(', ')
	assert selector.selected_url == server.base, selector.selected_url
}

// A host that answers 404 for the version list does not speak the registry
// protocol at all. That is a miss rather than a failure: the resolution has to
// reach the servers that do answer, or a registry that is merely not a registry
// would make every module uninstallable.
fn test_a_registry_404_does_not_abort_the_resolution() {
	mut absent := start_source(map[string]string{})!
	defer {
		absent.server.close()
	}
	mut server := start_source({
		'/api/packages/alpha': vpm_module_body('alpha', registry_test_module_url)
	})!
	defer {
		server.server.close()
	}
	mut selector := VpmInstallServerSelector{
		candidate_urls: [server.base]
	}
	mod := resolve_from_sources('alpha', absent.base, mut selector) or {
		assert false, 'a registry that does not speak the protocol stopped the resolution: ${err.msg()}'
		return
	}
	assert mod.url == registry_test_module_url, mod.url
	assert absent.log.requests() == ['/alpha/@v/list'], absent.log.requests().join(', ')
	assert server.log.requests() == ['/api/packages/alpha'], server.log.requests().join(', ')
}

// With no registry configured the resolution asks exactly the route it asked
// before registries existed: one GET of `/api/packages/<name>` against the
// selected server, and no request for a registry route at all. A registry route
// asked here would mean an unset `VPM_REGISTRY` is not the no-registry case it
// is documented to be.
fn test_no_registry_keeps_the_existing_call_sequence() {
	mut server := start_source({
		'/api/packages/alpha': vpm_module_body('alpha', registry_test_module_url)
	})!
	defer {
		server.server.close()
	}
	mut selector := VpmInstallServerSelector{
		candidate_urls: [server.base]
	}
	mod := resolve_from_sources('alpha', '', mut selector) or {
		assert false, 'resolving a module with no registry configured failed: ${err.msg()}'
		return
	}
	assert mod.name == 'alpha', mod.name
	assert mod.url == registry_test_module_url, mod.url
	assert server.log.requests() == ['/api/packages/alpha'], server.log.requests().join(', ')
	assert selector.selected_url == server.base, selector.selected_url
}

// A registry that holds the module but names a placeholder archive base had it
// and still cannot say where its sources are. The resolution has to say that,
// naming the module, instead of falling back to cloning the base as if it were
// a repository.
fn test_a_placeholder_archive_base_fails_clearly() {
	mut registry := start_source({
		'/alpha/@v/list':       '["1.0.0"]'
		'/alpha/@v/1.0.0.info': registry_module_body('alpha', '1.0.0')
		'/config.json':         placeholder_config_body
	})!
	defer {
		registry.server.close()
	}
	mut server := start_source(map[string]string{})!
	defer {
		server.server.close()
	}
	mut selector := VpmInstallServerSelector{
		candidate_urls: [server.base]
	}
	resolve_from_sources('alpha', registry.base, mut selector) or {
		assert err.msg().contains('alpha@1.0.0'), err.msg()
		assert err.msg().contains('placeholder archive base'), err.msg()
		// Version list, metadata, then configuration: that order is what tells a
		// registry that holds the module from one that missed.
		assert registry.log.requests() == ['/alpha/@v/list', '/alpha/@v/1.0.0.info', '/config.json'], registry.log.requests().join(', ')
		return
	}
	assert false, 'a registry whose archive base is a placeholder was read as installable'
}

// A real archive base is still not an install, because nothing here downloads
// and unpacks an archive. The resolution reports that and names the base,
// because inventing a download path would point `v install` at a url the
// protocol never promised.
fn test_a_real_archive_base_is_reported_rather_than_invented() {
	mut registry := start_source({
		'/alpha/@v/list':       '["1.0.0"]'
		'/alpha/@v/1.0.0.info': registry_module_body('alpha', '1.0.0')
		'/config.json':         served_config_body
	})!
	defer {
		registry.server.close()
	}
	mut server := start_source(map[string]string{})!
	defer {
		server.server.close()
	}
	mut selector := VpmInstallServerSelector{
		candidate_urls: [server.base]
	}
	resolve_from_sources('alpha', registry.base, mut selector) or {
		assert err.msg().contains('alpha@1.0.0'), err.msg()
		assert err.msg().contains('https://artifacts.alpharegistry.io/modules'), err.msg()
		return
	}
	assert false, 'a registry archive base was turned into an installable source'
}
