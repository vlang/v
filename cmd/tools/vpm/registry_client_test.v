// vtest batch: allowed
module main

import crypto.ed25519
import encoding.hex as hexcode
import json2
import net.http
import os
import sync
import test_utils
import time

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
		assert registry.log.requests() == ['/alpha/@v/list', '/index.json', '/alpha/@v/1.0.0.info',
			'/config.json'], registry.log.requests().join(', ')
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

fn feed_demo_info(name string, version string) ModuleInfo {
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

// A registry whose change log holds `module<i>` at each of `times`. The
// timestamps are fixed rather than taken from the clock, because `.unix()`
// truncates to seconds and every change made inside a test run lands in the
// same one, which makes `since` untestable against a wall-clock mark.
fn registry_with_changes_at(times []i64) Registry {
	mut r := new_registry()
	for i, ts in times {
		r.changes << Change{
			module:      'module${i}'
			version:     '1.0.0'
			kind:        'publish'
			occurred_at: time.unix(ts).format_rfc3339()
		}
	}
	return r
}

fn testsuite_begin() {
	os.unsetenv('VPM_REGISTRY_KEY')
}

fn testsuite_end() {
	os.unsetenv('VPM_REGISTRY_KEY')
}

fn test_publishing_records_a_change() {
	mut r := new_registry()
	r.add_module(feed_demo_info('alpha', '1.0.0'))
	assert r.changes.len == 1
	assert r.changes[0].module == 'alpha'
	assert r.changes[0].version == '1.0.0'
	assert r.changes[0].kind == 'publish'
	assert r.changes[0].occurred_at != ''
}

fn test_yanking_records_a_change_of_kind_not_of_content() {
	mut r := new_registry()
	r.add_module(feed_demo_info('alpha', '1.0.0'))
	assert r.yank('alpha', '1.0.0')
	assert r.changes.len == 2
	assert r.changes[1].kind == 'yank'
	assert r.unyank('alpha', '1.0.0')
	assert r.changes.len == 3
	assert r.changes[2].kind == 'unyank'
}

// Yanking something that is not there must not leave a phantom entry, or a
// mirror would be told about a change that never happened.
fn test_yanking_an_absent_version_records_nothing() {
	mut r := new_registry()
	r.add_module(feed_demo_info('alpha', '1.0.0'))
	assert r.yank('alpha', '9.9.9') == false
	assert r.changes.len == 1
	assert r.yank('missing', '1.0.0') == false
	assert r.changes.len == 1
}

fn test_changes_since_returns_what_came_after_the_mark() {
	r := registry_with_changes_at([1000, 2000, 3000])
	after := r.changes_since(2000)
	assert after.len == 2, 'expected 2 changes after the mark, got ${after.len}'
	assert after[0].module == 'module1'
	assert after[1].module == 'module2'
}

// The mark itself is included: a mirror that read up to second N must be sent a
// change stamped N, or it would silently miss it.
fn test_a_change_stamped_exactly_at_the_mark_is_served() {
	r := registry_with_changes_at([1000, 2000])
	assert r.changes_since(2000).len == 1
}

fn test_a_mark_in_the_future_serves_nothing() {
	r := registry_with_changes_at([1000, 2000])
	assert r.changes_since(5000).len == 0
}

// No mark means everything, which is what a mirror with no copy needs.
fn test_a_mark_of_zero_serves_everything() {
	r := registry_with_changes_at([1000, 2000, 3000])
	assert r.changes_since(0).len == 3
}

// RFC 8032 section 7.1, tests 1 and 2.
const registry_test_seed_hex = '9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60'
const registry_test_public_hex = 'd75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a'
const registry_other_public_hex = '3d4017c3e843895a92b70aa74d1b7ebc9c982ccf2ec4968cc0cd55f12af4660c'

// The signature must not move when the change log grows, or appending to the
// log would invalidate every signature the registry has already published.
fn test_an_identical_registry_with_a_different_log_signs_the_same() {
	os.setenv('VPM_REGISTRY_KEY', registry_test_seed_hex, true)
	defer { os.unsetenv('VPM_REGISTRY_KEY') }
	mut a := new_registry()
	a.add_module(feed_demo_info('alpha', '1.0.0'))
	mut b := new_registry()
	b.add_module(feed_demo_info('alpha', '1.0.0'))
	// Give b a longer history without touching its module metadata.
	b.record_change('note', 'alpha', '1.0.0')
	assert a.changes.len == 1
	assert b.changes.len == 2
	sig := b.signature()
	assert a.signature() == sig, 'the change log changed the signature'
	assert a.verify_signature(registry_test_public_hex, sig), 'a signature over one registry did not verify against an identical one'
}

// An unparseable timestamp is skipped rather than reported, so a mirror asking
// about a bad entry is told nothing happened instead of failing.
fn test_an_unparseable_timestamp_is_skipped() {
	mut r := new_registry()
	r.changes << Change{
		module:      'alpha'
		version:     '1.0.0'
		kind:        'publish'
		occurred_at: 'not-a-timestamp'
	}
	assert r.changes_since(0).len == 0
}

fn test_the_changes_endpoint_answers_only_what_changed() {
	r := registry_with_changes_at([1000, 2000, 3000])
	body := handle_request(r, 'GET', '/api/changes', {
		'since': '2000'
	})
	changes := json2.decode[[]Change](body) or {
		assert false, 'could not decode the change feed: ${err}'
		return
	}
	assert changes.len == 2, changes.len.str()
	assert changes[0].module == 'module1'
	assert changes[1].module == 'module2'
}

// No `since` means "everything since the beginning", which is what a mirror
// with no copy at all needs.
fn test_the_changes_endpoint_without_a_mark_serves_everything() {
	r := registry_with_changes_at([1000, 2000])
	body := handle_request(r, 'GET', '/api/changes', map[string]string{})
	changes := json2.decode[[]Change](body) or {
		assert false, 'could not decode the change feed: ${err}'
		return
	}
	assert changes.len == 2
}

// A garbage `since` is treated as "beginning", never as an error, so a mirror
// sending a malformed value still gets a usable answer.
fn test_the_changes_endpoint_with_a_garbage_mark_serves_everything() {
	r := registry_with_changes_at([1000, 2000])
	body := handle_request(r, 'GET', '/api/changes', {
		'since': 'not-a-number'
	})
	changes := json2.decode[[]Change](body) or {
		assert false, 'could not decode the change feed: ${err}'
		return
	}
	assert changes.len == 2
}

fn signing_demo_info(name string, version string) ModuleInfo {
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

fn new_demo_registry() Registry {
	mut r := new_registry()
	r.add_module(signing_demo_info('alpha', '1.0.0'))
	return r
}

// A pin is only a trust anchor if the server cannot replace it. First use
// records the served key; a changed or dropped key is refused.
fn test_registry_key_decision_refuses_a_changed_or_dropped_key() {
	first := registry_key_decision('', 'abcd', false) or {
		assert false, 'first use was refused: ${err.msg()}'
		''
	}
	assert first == 'abcd'
	kept := registry_key_decision('abcd', 'abcd', true) or {
		assert false, 'the pinned key was refused: ${err.msg()}'
		''
	}
	assert kept == 'abcd'
	if _ := registry_key_decision('abcd', 'ef01', false) {
		assert false, 'a changed key was accepted'
	}
	if _ := registry_key_decision('abcd', '', false) {
		assert false, 'a dropped key was accepted'
	}
	if _ := registry_key_decision('', '', true) {
		assert false, 'an unsigned default registry was accepted'
	}
	unsigned := registry_key_decision('', '', false) or {
		assert false, 'an unsigned non-default registry was refused: ${err.msg()}'
		''
	}
	assert unsigned == ''
}

// The verifier checks the bytes that were served, against the key that was
// pinned, so an edited index and an unrelated key both fail.
fn test_registry_index_verification_covers_the_served_bytes() {
	seed := hexcode.decode(registry_test_seed_hex)!
	key := ed25519.new_key_from_seed(seed)
	body := '{"modules":{}}'
	sig := ed25519.sign(key, body.bytes())!.hex()
	verify_registry_index('https://registry.invalid', registry_test_public_hex, body, sig) or {
		assert false, 'a valid signature was refused: ${err.msg()}'
		return
	}
	mut edited_verified := true
	verify_registry_index('https://registry.invalid', registry_test_public_hex, body + ' ', sig) or {
		edited_verified = false
	}
	assert !edited_verified, 'an edited index verified'
	mut wrong_key_verified := true
	verify_registry_index('https://registry.invalid', registry_other_public_hex, body, sig) or {
		wrong_key_verified = false
	}
	assert !wrong_key_verified, 'a signature verified under another key'
}

fn test_an_unsigned_registry_vouches_for_nothing() {
	r := new_demo_registry()
	assert r.signature() == '', 'an unsigned registry produced a signature'
	assert r.public_key_hex() == '', 'an unsigned registry produced a public key'
}

fn test_registry_signature_requires_matching_key_and_contents() {
	os.unsetenv('VPM_REGISTRY_KEY')
	r := new_demo_registry()
	os.setenv('VPM_REGISTRY_KEY', registry_test_seed_hex, true)
	defer { os.unsetenv('VPM_REGISTRY_KEY') }
	public_key := r.public_key_hex()
	assert public_key.len == ed25519.public_key_size * 2
	assert public_key == registry_test_public_hex
	sig := r.signature()
	assert sig.len == ed25519.signature_size * 2
	assert r.verify_signature(public_key, sig), 'the holder of the key could not verify its own registry'
	assert !r.verify_signature(registry_other_public_hex, sig), 'a signature verified under an unrelated key'

	// A mirror that edits a checkout before serving it changes the canonical form,
	// so the original signature no longer verifies. That is the whole point of
	// signing: the mirror has no key of its own to re-sign with.
	mut tampered := new_demo_registry()
	tampered.add_module(signing_demo_info('injected', '9.9.9'))
	assert !tampered.verify_signature(public_key, sig), 'a signature over an edited registry verified'
}

fn test_malformed_hex_is_rejected_rather_than_trusted() {
	r := new_demo_registry()
	assert !r.verify_signature('zzzz', 'zzzz'), 'malformed hex was accepted'
	assert !r.verify_signature('', ''), 'empty hex was accepted'
	// A correct-length but all-zero key is not a valid point on the curve, so
	// verification must fail rather than panic.
	assert !r.verify_signature('0'.repeat(ed25519.public_key_size * 2), '0'.repeat(ed25519.signature_size * 2)), 'an all-zero key and signature were accepted'
}

fn test_signatures_do_not_depend_on_nested_map_insertion_order() {
	os.setenv('VPM_REGISTRY_KEY', registry_test_seed_hex, true)
	defer { os.unsetenv('VPM_REGISTRY_KEY') }
	mut a := new_registry()
	mut b := new_registry()
	for name in ['alpha', 'beta'] {
		a.add_module(ModuleInfo{
			...signing_demo_info(name, '1.0.0')
			dependencies: {
				'first':  '^1'
				'second': '^2'
			}
			features:     {
				'first':  ['one']
				'second': ['two']
			}
		})
	}
	for name in ['beta', 'alpha'] {
		b.add_module(ModuleInfo{
			...signing_demo_info(name, '1.0.0')
			dependencies: {
				'second': '^2'
				'first':  '^1'
			}
			features:     {
				'second': ['two']
				'first':  ['one']
			}
		})
	}
	before := json2.encode(b.modules)
	assert a.canonical_json() == b.canonical_json()
	sig := a.signature()
	assert sig == b.signature()
	assert b.verify_signature(registry_test_public_hex, sig)
	assert json2.encode(b.modules) == before
}

fn test_configuration_exposes_the_key_that_signs_the_registry() {
	os.setenv('VPM_REGISTRY_KEY', registry_test_seed_hex, true)
	defer { os.unsetenv('VPM_REGISTRY_KEY') }
	r := new_demo_registry()
	config := json2.decode[RegistryConfig](handle_request(r, 'GET', '/config.json',
		map[string]string{}))!
	assert config.public_key == registry_test_public_hex
	assert config.public_key != ''
}

fn test_the_config_route_names_the_vouching_key() {
	os.unsetenv('VPM_REGISTRY_KEY')
	r := new_demo_registry()
	os.setenv('VPM_REGISTRY_KEY', registry_test_seed_hex, true)
	defer { os.unsetenv('VPM_REGISTRY_KEY') }
	result := handle_request(r, 'GET', '/config.json', map[string]string{})
	assert result.contains(registry_test_public_hex), result
}

// A key file readable by group or others lets any local user forge
// signatures, so it must not be loaded. Unix-only: Windows has no equivalent
// mode check and accepts the file there.
fn test_group_readable_signing_key_is_not_loaded() {
	$if windows {
		return
	}
	os.unsetenv('VPM_REGISTRY_KEY')
	original := os.getwd()
	root := os.join_path(os.vtmp_dir(), 'vpm_signing_key_perm')
	os.mkdir_all(os.join_path(root, '.vpm-registry')) or { panic(err) }
	os.chdir(root) or { panic(err) }
	defer {
		os.chdir(original) or {}
		os.rmdir_all(root) or {}
	}
	key_file := os.join_path('.vpm-registry', 'signing.key')
	os.write_file(key_file, registry_test_seed_hex) or { panic(err) }
	r := new_registry()
	os.chmod(key_file, 0o644) or { panic(err) }
	assert r.public_key_hex() == '', 'a group-readable signing key was loaded'
	os.chmod(key_file, 0o600) or { panic(err) }
	assert r.public_key_hex() == registry_test_public_hex, 'a private signing key was refused'
}

// The permission gate above is Unix-only by design: Windows has no equivalent
// mode check, so the loader accepts the file there, while a missing file is
// refused everywhere. This pins that split on every platform, including the
// ones where the test above returns immediately.
fn test_key_file_gate_is_platform_split() {
	$if windows {
		assert registry_key_is_private('C:\\nonexistent-signing.key')
	} $else {
		assert !registry_key_is_private('/nonexistent-signing-key')
	}
}

fn test_registry_key_identity_is_scoped_to_the_registry_url() {
	a := registry_index_pin_path('https://Registry.invalid:443/A/')
	assert a != ''
	assert a == registry_index_pin_path('https://registry.invalid/A')
	assert a != registry_index_pin_path('https://registry.invalid/a')
	assert a != registry_index_pin_path('https://registry.invalid/b')
	assert a != registry_index_pin_path('http://registry.invalid/A')
	assert a != registry_index_pin_path('https://registry.invalid:9000/A')
}

fn test_signed_registry_rejects_conflicting_metadata_and_bad_first_signatures() {
	root := os.join_path(os.vtmp_dir(), 'vpm_registry_pins_${os.getpid()}')
	os.mkdir(root)!
	old := os.getenv_opt('VMODULES')
	os.setenv('VMODULES', root, true)
	defer {
		if value := old {
			os.setenv('VMODULES', value, true)
		} else {
			os.unsetenv('VMODULES')
		}
		os.rmdir_all(root) or {}
	}
	key := ed25519.new_key_from_seed(hexcode.decode(registry_test_seed_hex)!)
	config := json2.encode(RegistryConfig{ public_key: registry_test_public_hex })
	mut registry := new_registry()
	original := signing_demo_info('alpha', '1.0.0')
	registry.add_module(ModuleInfo{
		...original
		yanked: true
	})
	beta := signing_demo_info('beta', '1.0.0')
	registry.add_module(ModuleInfo{
		...beta
		dependencies: {
			'dep': '1.0.0'
		}
	})
	body := registry.canonical_json()
	signature := json2.encode(ed25519.sign(key, body.bytes())!.hex())
	feed_signature := json2.encode(ed25519.sign(key, '[]'.bytes())!.hex())
	mut source := start_source({
		'/config.json':            config
		'/index.json':             body
		'/signature.sig':          signature
		'/alpha/@v/list':          '["1.0.0"]'
		'/alpha/@v/1.0.0.info':    json2.encode(original)
		'/beta/@v/list':           '["1.0.0"]'
		'/beta/@v/1.0.0.info':     json2.encode(signing_demo_info('beta', '1.0.0'))
		'/bad/config.json':        config
		'/bad/index.json':         body + ' '
		'/bad/signature.sig':      signature
		'/bad/advisories.json':    '[] '
		'/bad/advisories.json.sig': feed_signature
	})!
	defer { source.server.close() }
	bad := source.base + '/bad'
	if _ := registry_index_check(bad) {
		assert false, 'accepted an edited index on first use'
	}
	assert !os.exists(registry_index_pin_path(bad))
	if _ := fetch_signed_advisories(bad + '/advisories.json') {
		assert false, 'accepted an edited advisory feed on first use'
	}
	assert !os.exists(registry_index_pin_path(bad))
	for name in ['alpha', 'beta'] {
		mut errors := []string{}
		resolve_registry_module(source.base, name, mut errors)
		assert errors.len == 1 && errors[0].contains('conflicts with the signed index'), errors.str()
	}
	assert os.read_file(registry_index_pin_path(source.base))!.trim_space() == registry_test_public_hex
}
