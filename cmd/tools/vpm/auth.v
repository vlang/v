// Terminal authentication for the VPM site. All flows end with a site-scoped
// bearer token; no GitHub credential is sent on publish requests.
module main

import crypto.rand as crand
import crypto.sha256
import encoding.base64
import json2
import net.http
import net.urllib
import os
import time
import net

const default_publish_site = 'https://vpm.vlang.io'

struct VpmCredential {
	token    string
	username string
}

struct DeviceCodeResponse {
	device_code      string
	user_code        string
	verification_uri string
	expires_in       int
	interval         int
}

struct DeviceTokenResponse {
	access_token string
	token_type   string
	username     string
	expires_in   int
	error        string
	interval     int
}

struct AuthTokenResponse {
	access_token string
	token_type   string
	username     string
	error        string
}

struct WhoamiResponse {
	username string
}

// publish_site_url is the origin used for login, publish and token checks.
// It is deliberately never chosen from the shuffled mirror list: writes must
// go to one origin, and mirrors stay read-only.
fn publish_site_url() string {
	if settings.server_urls.len > 0 {
		return normalize_server_url(settings.server_urls[0])
	}
	return default_publish_site
}

fn credential_dir() string {
	if dir := os.getenv_opt('VPM_CONFIG_DIR') {
		if dir.trim_space() != '' {
			return dir.trim_space()
		}
	}
	$if windows {
		return os.join_path(home_dir, 'AppData', 'Roaming', 'vpm')
	} $else {
		config_home := os.getenv_opt('XDG_CONFIG_HOME') or {
			os.join_path(home_dir, '.config')
		}
		return os.join_path(config_home, 'vpm')
	}
}

fn credential_file_path() string {
	return os.join_path(credential_dir(), 'credentials.json')
}

fn load_credentials() !map[string]VpmCredential {
	path := credential_file_path()
	if !os.exists(path) {
		return map[string]VpmCredential{}
	}
	data := os.read_file(path)!
	if data.trim_space() == '' {
		return map[string]VpmCredential{}
	}
	return json2.decode[map[string]VpmCredential](data)!
}

fn save_credentials(creds map[string]VpmCredential) ! {
	dir := credential_dir()
	os.mkdir_all(dir, mode: 0o700)!
	path := credential_file_path()
	os.write_file(path, json2.encode(creds))!
	$if !windows {
		os.chmod(path, 0o600)!
	}
}

// site_token returns the token to send to `origin`: an explicitly configured
// `VPM_TOKEN_<HOST>` / `VPM_TOKEN` wins over the stored per-origin credential.
fn site_token(origin string) string {
	env_token := registry_token('${origin}/')
	if env_token != '' {
		return env_token
	}
	creds := load_credentials() or { return '' }
	return creds[origin].token
}

fn save_site_token(origin string, token string, username string) ! {
	mut creds := load_credentials() or { map[string]VpmCredential{} }
	creds[origin] = VpmCredential{
		token:    token
		username: username
	}
	return save_credentials(creds)
}

fn forget_site_token(origin string) ! {
	mut creds := load_credentials() or { map[string]VpmCredential{} }
	creds.delete(origin)
	return save_credentials(creds)
}

// vpm_auth_request sends one authenticated JSON request.
fn vpm_auth_request(method http.Method, url string, data string, token string) !http.Response {
	return vpm_auth_request_with_type(method, url, data, token, 'application/json')
}

// vpm_auth_request_with_type sends one authenticated request. It uses the same
// TLS and same-origin redirect rules as registry requests, so a bearer token is
// never forwarded to another host by a redirect.
fn vpm_auth_request_with_type(method http.Method, url string, data string, token string, content_type string) !http.Response {
	mut header := http.Header{}
	if token != '' {
		header.add_custom('Authorization', 'Bearer ${token}') or {}
	}
	if data != '' {
		header.add(.content_type, content_type)
	}
	return http.fetch(
		method:                   method
		url:                      url
		data:                     data
		header:                   header
		validate:                 registry_validates_tls(true, url)
		read_timeout:             vpm_http_timeout
		write_timeout:            vpm_http_timeout
		max_retries:              1
		enable_http2:             false
		disable_connection_reuse: true
		on_redirect:              vpm_registry_redirect
	)!
}

fn response_error(resp http.Response) string {
	mut message := resp.body.trim_space()
	if message.starts_with('{') {
		parsed := json2.decode[map[string]json2.Any](message) or { return message }
		if err_val := parsed['error'] {
			err_str := err_val.str()
			if err_str != '' {
				return err_str
			}
		}
	}
	if message == '' {
		return 'HTTP ${resp.status_code}'
	}
	return message
}

fn vpm_login(_ []string) {
	// Options are stripped from `query` by parse_query_args, so login parses the
	// raw argument list for `--method` (both `--method=x` and `--method x`).
	args := os.args[1..]
	origin := publish_site_url()
	mut method := 'device'
	mut skip_next := false
	for i := 0; i < args.len; i++ {
		arg := args[i]
		if skip_next {
			skip_next = false
			continue
		}
		if arg == '--method' {
			i++
			if i >= args.len {
				vpm_error('`--method` needs a value: device, loopback, github-token, or gitly.')
				exit(1)
			}
			method = args[i]
			continue
		}
		if arg.starts_with('--method=') {
			method = arg.after('--method=')
			continue
		}
		if arg in value_option_names {
			skip_next = true
			continue
		}
		if arg == 'login' || arg.starts_with('-') {
			continue
		}
		vpm_error('unknown `v login` option `${arg}`.',
			details: 'Usage: v login [--method=device|loopback|github-token|gitly]'
		)
		exit(1)
	}
	mut token := ''
	mut username := ''
	match method {
		'device' {
			token, username = login_device(origin)
		}
		'loopback' {
			token, username = login_loopback(origin)
		}
		'github-token' {
			token, username = login_github_token(origin)
		}
		'gitly' {
			token, username = login_gitly(origin)
		}
		else {
			vpm_error('unknown login method `${method}`.')
			exit(1)
		}
	}
	save_site_token(origin, token, username) or {
		vpm_error('logged in as ${username}, but could not save the token: ${err.msg()}')
		exit(1)
	}
	println('Logged in as ${username} (${origin}).')
}

fn login_device(origin string) (string, string) {
	resp := vpm_auth_request(.post, '${origin}/api/auth/device/code', '', '') or {
		vpm_error('could not start device login: ${err.msg()}')
		exit(1)
	}
	if resp.status_code != 200 && resp.status_code != 201 {
		vpm_error('device login was refused: ${response_error(resp)}')
		exit(1)
	}
	code := json2.decode[DeviceCodeResponse](resp.body) or {
		vpm_error('could not read device login response: ${err.msg()}')
		exit(1)
	}
	println('Open ${code.verification_uri} and enter the code: ${code.user_code}')
	mut interval := if code.interval > 0 { code.interval } else { 5 }
	deadline := time.now().unix() + i64(if code.expires_in > 0 { code.expires_in } else { 900 })
	for time.now().unix() < deadline {
		time.sleep(interval * time.second)
		url := '${origin}/api/auth/device/token?device_code=${urllib.query_escape(code.device_code)}'
		poll := vpm_auth_request(.get, url, '', '') or {
			vpm_error('device login poll failed: ${err.msg()}')
			exit(1)
		}
		if poll.status_code == 200 {
			tok := json2.decode[DeviceTokenResponse](poll.body) or {
				vpm_error('could not read device token: ${err.msg()}')
				exit(1)
			}
			if tok.access_token == '' {
				vpm_error('device login returned an empty token.')
				exit(1)
			}
			return tok.access_token, tok.username
		}
		state := json2.decode[DeviceTokenResponse](poll.body) or {
			vpm_error('device login failed: ${response_error(poll)}')
			exit(1)
		}
		match state.error {
			'authorization_pending' {
				continue
			}
			'slow_down' {
				interval += 5
				continue
			}
			'expired_token' {
				vpm_error('the device code expired; run `v login` again.')
				exit(1)
			}
			'access_denied' {
				vpm_error('device authorization was denied.')
				exit(1)
			}
			else {
				vpm_error('device login failed: ${response_error(poll)}')
				exit(1)
			}
		}
	}
	vpm_error('the device code expired; run `v login` again.')
	exit(1)
	return '', ''
}

// pkce_challenge returns the S256 challenge GitHub expects: base64url of the
// SHA-256 digest of the verifier, without padding.
fn pkce_challenge(verifier string) string {
	return base64.url_encode(sha256.sum(verifier.bytes()))
}

fn random_url_token(nbytes int) !string {
	bytes := crand.bytes(nbytes)!
	return base64.url_encode(bytes)
}

fn login_loopback(origin string) (string, string) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0') or {
		vpm_error('could not open a loopback listener: ${err.msg()}')
		exit(1)
	}
	defer {
		listener.close() or {}
	}
	addr := listener.sock.address() or {
		vpm_error('could not read the loopback address: ${err.msg()}')
		exit(1)
	}
	port := addr.port() or {
		vpm_error('could not read the loopback port: ${err.msg()}')
		exit(1)
	}
	redirect_uri := 'http://127.0.0.1:${port}/callback'
	verifier := random_url_token(32) or {
		vpm_error('could not generate a PKCE verifier: ${err.msg()}')
		exit(1)
	}
	challenge := pkce_challenge(verifier)
	state := random_url_token(16) or {
		vpm_error('could not generate an OAuth state: ${err.msg()}')
		exit(1)
	}
	authorize_url := '${origin}/api/auth/cli/authorize?redirect_uri=${urllib.query_escape(redirect_uri)}&code_challenge=${challenge}&state=${state}'
	start := vpm_auth_request(.get, authorize_url, '', '') or {
		vpm_error('could not start browser login: ${err.msg()}')
		exit(1)
	}
	if start.status_code != 302 && start.status_code != 301 {
		vpm_error('browser login was refused: ${response_error(start)}')
		exit(1)
	}
	github_url := start.header.get(.location) or { '' }
	if github_url == '' {
		vpm_error('the site did not redirect to GitHub for browser login.')
		exit(1)
	}
	parsed_github := urllib.parse(github_url) or {
		vpm_error('the site returned an invalid GitHub authorize URL.')
		exit(1)
	}
	if parsed_github.scheme.to_lower() != 'https' || parsed_github.hostname().to_lower() != 'github.com' {
		vpm_error('refusing to open a non-GitHub authorization URL: ${github_url}')
		exit(1)
	}
	println('Opening your browser to authorize VPM with GitHub...')
	os.open_uri(github_url) or {
		println('Could not open a browser automatically. Open this URL manually:')
		println(github_url)
	}
	mut conn := listener.accept() or {
		vpm_error('could not receive the login callback: ${err.msg()}')
		exit(1)
	}
	defer {
		conn.close() or {}
	}
	request_line := conn.read_line()
	// Drain the headers of the callback request.
	for {
		line := conn.read_line()
		if line == '' || line == '\r' {
			break
		}
	}
	parts := request_line.split(' ')
	if parts.len < 2 {
		vpm_error('received a malformed login callback.')
		exit(1)
	}
	callback := urllib.parse(parts[1]) or {
		vpm_error('received a malformed login callback URL.')
		exit(1)
	}
	values := callback.query()
	if values.get('state') or { '' } != state {
		conn.write_string('HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\nConnection: close\r\n\r\n') or {}
		vpm_error('the login callback state did not match; aborting.')
		exit(1)
	}
	code := values.get('code') or { '' }
	if code == '' {
		conn.write_string('HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\nConnection: close\r\n\r\n') or {}
		vpm_error('GitHub authorization was denied.')
		exit(1)
	}
	body := json2.encode({
		'code':          code
		'code_verifier': verifier
		'redirect_uri':  redirect_uri
	})
	token_resp := vpm_auth_request(.post, '${origin}/api/auth/cli/token', body, '') or {
		vpm_error('could not exchange the login code: ${err.msg()}')
		exit(1)
	}
	if token_resp.status_code != 200 {
		conn.write_string('HTTP/1.1 401 Unauthorized\r\nContent-Length: 0\r\nConnection: close\r\n\r\n') or {}
		vpm_error('browser login failed: ${response_error(token_resp)}')
		exit(1)
	}
	tok := json2.decode[AuthTokenResponse](token_resp.body) or {
		vpm_error('could not read the login token: ${err.msg()}')
		exit(1)
	}
	message := 'VPM login complete. You can close this tab.'
	conn.write_string('HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: ${message.len}\r\nConnection: close\r\n\r\n${message}') or {}
	return tok.access_token, tok.username
}

fn github_token_from_env_or_gh() string {
	if token := os.getenv_opt('GITHUB_TOKEN') {
		if token.trim_space() != '' {
			return token.trim_space()
		}
	}
	result := os.exec_opt(['gh', 'auth', 'token']) or { return '' }
	if result.exit_code != 0 {
		return ''
	}
	return result.output.trim_space()
}

// login_gitly authenticates against a Gitly instance using one of its scoped
// API tokens (`glt_...`), created in Gitly's /:username/settings/api-tokens UI.
fn login_gitly(origin string) (string, string) {
	mut gitly_token := os.getenv_opt('GITLY_TOKEN') or { '' }
	if gitly_token == '' {
		gitly_token = os.input_password('Gitly API token (glt_...): ') or {
			os.input_opt('Gitly API token (glt_...): ') or { '' }
		}
	}
	gitly_token = gitly_token.trim_space()
	if !gitly_token.starts_with('glt_') {
		vpm_error('a Gitly API token starting with `glt_` is required.',
			details: 'Create one in Gitly under /:username/settings/api-tokens, or set GITLY_TOKEN.'
		)
		exit(1)
	}
	resp := vpm_auth_request(.get, '${origin}/api/me', '', gitly_token) or {
		vpm_error('could not contact Gitly at ${origin}: ${err.msg()}')
		exit(1)
	}
	if resp.status_code != 200 {
		vpm_error('Gitly rejected the API token (${resp.status_code}): ${response_error(resp)}')
		exit(1)
	}
	user := json2.decode[WhoamiResponse](resp.body) or {
		vpm_error('could not read the Gitly account: ${err.msg()}')
		exit(1)
	}
	if user.username == '' {
		vpm_error('Gitly did not return a username.')
		exit(1)
	}
	return gitly_token, user.username
}

// registry_access_token returns the token to send to a registry or Gitly host:
// a credential stored for that origin wins, and `v registry serve` instances
// otherwise fall back to the VPM site token used for auth-site checks.
fn registry_access_token(registry string) string {
	token := site_token(registry)
	if token != '' {
		return token
	}
	return site_token(publish_site_url())
}

fn login_github_token(origin string) (string, string) {
	github_token := github_token_from_env_or_gh()
	if github_token == '' {
		vpm_error('no GitHub token found. Install `gh` and run `gh auth login`, or set GITHUB_TOKEN.')
		exit(1)
	}
	resp := vpm_auth_request(.post, '${origin}/api/auth/github-token', '', github_token) or {
		vpm_error('could not exchange the GitHub token: ${err.msg()}')
		exit(1)
	}
	if resp.status_code != 200 && resp.status_code != 201 {
		vpm_error('GitHub token exchange failed: ${response_error(resp)}')
		exit(1)
	}
	tok := json2.decode[AuthTokenResponse](resp.body) or {
		vpm_error('could not read the login token: ${err.msg()}')
		exit(1)
	}
	if tok.access_token == '' {
		vpm_error('the site returned an empty token.')
		exit(1)
	}
	return tok.access_token, tok.username
}

fn vpm_logout() {
	origin := publish_site_url()
	token := site_token(origin)
	if token != '' {
		resp := vpm_auth_request(.delete, '${origin}/api/tokens/current', '', token) or {
			vpm_error('could not revoke the token: ${err.msg()}')
			exit(1)
		}
		if resp.status_code != 200 {
			vpm_error('could not revoke the token: ${response_error(resp)}')
			exit(1)
		}
	}
	forget_site_token(origin) or {
		vpm_error('could not remove the local credential: ${err.msg()}')
		exit(1)
	}
	println('Logged out from ${origin}.')
}

fn vpm_whoami() {
	origin := publish_site_url()
	token := site_token(origin)
	if token == '' {
		vpm_error('not logged in to ${origin}; run `v login` first.')
		exit(1)
	}
	resp := vpm_auth_request(.get, '${origin}/api/me', '', token) or {
		vpm_error('could not check login status: ${err.msg()}')
		exit(1)
	}
	if resp.status_code != 200 {
		vpm_error('could not check login status: ${response_error(resp)}')
		exit(1)
	}
	user := json2.decode[WhoamiResponse](resp.body) or {
		vpm_error('could not read login status: ${err.msg()}')
		exit(1)
	}
	username := user.username
	if username == '' {
		vpm_error('the site did not return a username.')
		exit(1)
	}
	println('${username} (${origin})')
}
