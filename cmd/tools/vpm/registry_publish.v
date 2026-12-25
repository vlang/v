// Authenticated write routes for `v registry serve`. Tokens are issued by the
// VPM site after GitHub authentication; ownership of the target repository is
// checked against that site before any archive is accepted.
module main

import encoding.base64
import json2
import net.http
import net.urllib
import os
import time

const default_registry_auth_site = 'https://vpm.vlang.io'

struct RegistryPublishPayload {
	info       ModuleInfo
	archive    string
	repository string
}

struct RegistryAuthUser {
	username string
}

struct RegistryRepoAccess {
	push bool
}

struct RegistryYankPayload {
	repository string
}

// mutating_request handles authenticated registry writes. It returns none for
// read routes and for anything that is not a write route, leaving those to the
// ordinary read-only router.
fn mutating_request(mut r Registry, method string, path string, _ map[string]string, body string, opts RequestOptions) ?RegistryResponse {
	if method != 'POST' && method != 'PUT' && method != 'DELETE' {
		return none
	}
	parts := path.trim_left('/').split('/')
	// POST /api/modules/<name>/@v/<version>
	if method == 'POST' && parts.len == 5 && parts[0] == 'api' && parts[1] == 'modules'
		&& parts[3] == '@v' {
		return registry_handle_publish(mut r, parts[2], parts[4], body, opts)
	}
	// POST /api/modules/<name>/@v/<version>/yank|unyank
	if method == 'POST' && parts.len == 6 && parts[0] == 'api' && parts[1] == 'modules'
		&& parts[3] == '@v' && parts[5] in ['yank', 'unyank'] {
		return registry_handle_yank(mut r, parts[2], parts[4], parts[5], body, opts)
	}
	return none
}

// registry_auth_sites returns the origins that can verify a publish token:
// an explicitly configured auth site, or the VPM site followed by the registry's
// own origin so a Gitly-backed registry works without extra configuration.
fn registry_auth_sites(opts RequestOptions) []string {
	explicit := os.getenv_opt('VPM_REGISTRY_AUTH_SITE') or { '' }
	if explicit != '' {
		return [normalize_server_url(explicit)]
	}
	mut sites := [default_registry_auth_site]
	if opts.base_url != '' {
		origin := normalize_server_url(opts.base_url)
		if origin != default_registry_auth_site && origin !in sites {
			sites << origin
		}
	}
	return sites
}

fn registry_error_response(status int, message string) RegistryResponse {
	return RegistryResponse{
		status_code: status
		body:        json2.encode({
			'error': message
		})
	}
}

fn registry_ok_response() RegistryResponse {
	return RegistryResponse{
		status_code: 200
		body:        '{"ok":true}'
	}
}

// auth_header_value accepts either a raw token or a complete Authorization
// header value, so the same verifier works for local callers and HTTP handlers.
fn auth_header_value(authorization string) string {
	if authorization.to_lower().starts_with('bearer ') {
		return authorization
	}
	return 'Bearer ${authorization}'
}

fn registry_auth_get(site string, path string, authorization string) !http.Response {
	value := auth_header_value(authorization)
	resp := http.fetch(
		method:                   .get
		url:                      '${site}${path}'
		header:                   http.new_header(key: .authorization, value: value)
		validate:                 registry_validates_tls(true, '${site}${path}')
		read_timeout:             vpm_http_timeout
		write_timeout:            vpm_http_timeout
		max_retries:              1
		enable_http2:             false
		disable_connection_reuse: true
		on_redirect:              vpm_registry_redirect
	)!
	return resp
}

fn repo_owner_on_site(repository string, site string) !(string, string) {
	parsed := urllib.parse(repository) or { return error('a valid repository URL is required') }
	if parsed.scheme.to_lower() !in ['http', 'https'] {
		return error('repository URLs must use http or https')
	}
	repo_host := parsed.hostname().to_lower()
	site_url := urllib.parse(site) or { return error('invalid auth site') }
	expected_host := if site == default_registry_auth_site {
		'github.com'
	} else {
		site_url.hostname().to_lower()
	}
	if site == default_registry_auth_site && parsed.scheme.to_lower() != 'https' {
		return error('GitHub repository URLs must use https')
	}
	if repo_host != expected_host {
		return error('repository must belong to ${expected_host}')
	}
	segments := parsed.path.trim_left('/').trim_right('/').split('/')
	if segments.len != 2 || segments[0] == '' || segments[1] == '' {
		return error('a valid <owner>/<repo> URL is required')
	}
	return segments[0], segments[1].trim_string_right('.git')
}

// authorize_registry_write verifies the token with an auth site and checks that
// the account has push access to the repository backing this module's namespace.
// The VPM site checks GitHub repositories; a Gitly instance checks its own repos.
fn authorize_registry_write(token string, repository string, module_name string, sites []string) !string {
	mut last_error := 'no auth site could verify the token'
	for site in sites {
		owner, repo_name := repo_owner_on_site(repository, site) or {
			last_error = err.msg()
			continue
		}
		me := registry_auth_get(site, '/api/me', token) or {
			last_error = 'could not verify the token with ${site}: ${err.msg()}'
			continue
		}
		if me.status_code != 200 {
			last_error = '${site} rejected the token (${me.status_code})'
			continue
		}
		user := json2.decode[RegistryAuthUser](me.body) or {
			last_error = 'could not read the account from ${site}'
			continue
		}
		if user.username == '' {
			last_error = '${site} did not return a username'
			continue
		}
		if dot := module_name.index('.') {
			if module_name[..dot].to_lower() != owner.to_lower() {
				return error('module `${module_name}` cannot be published under `${owner}`')
			}
		} else if user.username.to_lower() != owner.to_lower() {
			return error('an unprefixed module name must belong to your own account')
		}
		access_path := '/api/repos/${urllib.query_escape(owner)}/${urllib.query_escape(repo_name)}/access'
		access := registry_auth_get(site, access_path, token) or {
			last_error = 'could not check repository access: ${err.msg()}'
			continue
		}
		if access.status_code != 200 {
			last_error = 'could not verify push access to ${owner}/${repo_name} (${access.status_code})'
			continue
		}
		perms := json2.decode[RegistryRepoAccess](access.body) or {
			last_error = 'could not read repository permissions'
			continue
		}
		if !perms.push {
			return error('you do not have push access to ${owner}/${repo_name}')
		}
		return user.username
	}
	return error(last_error)
}

fn parse_registry_publish_payload(body string) !RegistryPublishPayload {
	payload := json2.decode[RegistryPublishPayload](body)!
	if !registry_artifact_component(payload.info.name)
		|| !registry_artifact_component(payload.info.version) {
		return error('module name and version must be nonempty artifact path components')
	}
	if payload.archive == '' {
		return error('a base64-encoded archive is required')
	}
	bytes := base64.decode_strict(payload.archive)!
	claimed := payload.info.checksum.trim_string_left('sha256:').trim_string_left('SHA256:')
	if claimed == '' {
		return error('a sha256 checksum is required')
	}
	actual := sha256_hex(bytes)
	if claimed != actual {
		return error('archive checksum mismatch: expected ${actual}, got ${claimed}')
	}
	return payload
}

fn registry_handle_publish(mut r Registry, name string, version string, body string, opts RequestOptions) RegistryResponse {
	if opts.authorization == '' {
		return registry_error_response(401, 'authentication required')
	}
	payload := parse_registry_publish_payload(body) or {
		return registry_error_response(400, err.msg())
	}
	if payload.info.name != name || payload.info.version != version {
		return registry_error_response(400, 'payload metadata does not match the request URL')
	}
	authorize_registry_write(opts.authorization, payload.repository, payload.info.name,
		registry_auth_sites(opts)) or {
		return registry_error_response(403, err.msg())
	}
	bytes := base64.decode_strict(payload.archive) or {
		return registry_error_response(400, 'invalid base64 archive')
	}
	// The checksum was verified against these exact bytes; write them to a
	// temporary file first so a failed store never leaves a partial archive.
	tmp_path := '${artifact_path(name, version)}.${time.now().unix_nano()}.tmp'
	os.mkdir_all(os.dir(tmp_path)) or {}
	os.write_file(tmp_path, bytes.bytestr()) or {
		return registry_error_response(500, 'failed to stage the archive')
	}
	defer {
		os.rm(tmp_path) or {}
	}
	r.publish(payload.info, tmp_path) or {
		if err.msg().contains('already published') {
			return registry_error_response(409, err.msg())
		}
		return registry_error_response(400, err.msg())
	}
	r.save() or { return registry_error_response(500, 'failed to save the registry index') }
	return registry_ok_response()
}

fn registry_handle_yank(mut r Registry, name string, version string, action string, body string, opts RequestOptions) RegistryResponse {
	if opts.authorization == '' {
		return registry_error_response(401, 'authentication required')
	}
	if r.get_info(name, version) == none {
		return registry_error_response(404, 'module version not found')
	}
	payload := json2.decode[RegistryYankPayload](body) or {
		return registry_error_response(400, 'a repository URL is required for this operation')
	}
	authorize_registry_write(opts.authorization, payload.repository, name,
		registry_auth_sites(opts)) or {
		return registry_error_response(403, err.msg())
	}
	changed := if action == 'yank' {
		r.yank(name, version)
	} else {
		r.unyank(name, version)
	}
	if !changed {
		return registry_error_response(404, 'module version not found')
	}
	r.save() or { return registry_error_response(500, 'failed to save the registry index') }
	return registry_ok_response()
}
