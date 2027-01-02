// Registry protocol implementation for VPM.
// Defines the API endpoints and metadata format for VPM registries.
module main

import crypto.ed25519
import crypto.sha256
import encoding.hex as hexcode
import json2
import os
import semver
import time

const registry_key_env = 'VPM_REGISTRY_KEY'
const registry_key_file_name = 'signing.key'
const registry_signature_file_name = 'signature.sig'
const registry_advisories_file_name = 'advisories.json'

// RegistryConfig is the configuration document served at the registry root.
// It tells clients where to find artifacts and whether authentication is required.
pub struct RegistryConfig {
pub:
	// dl is the base URL for downloading module artifacts.
	dl string
	// api is the base URL for the registry API (publishing, search, etc.).
	api string
	// auth_required is served in `/config.json` for a client to parse. This
	// registry authenticates nothing: the field is hardcoded to `false` and no
	// code reads it, so it describes no behaviour of this server.
	auth_required bool
	// public_key is the hex-encoded ed25519 key that vouches for the metadata
	// served by this registry. A mirror cannot be forged against it, because it
	// holds no key of its own to sign with.
	public_key string
}

// ModuleInfo is the metadata for one version of a module.
pub struct ModuleInfo {
pub:
	name         string
	version      string
	description  string
	license      string
	dependencies map[string]string
	checksum     string
	published_at string
	features     map[string][]string
pub mut:
	yanked bool
}

// RegistryEntry represents one entry in the registry index.
pub struct RegistryEntry {
pub mut:
	name     string
	versions []ModuleInfo
}

// Change records one edit to the registry, so that a mirror can bring its copy
// up to date by asking only for what changed since it last looked.
pub struct Change {
	// module and version name the entry that changed.
	module  string
	version string
	// kind is `publish` for a new or replaced version, `yank` and `unyank`
	// for a change of resection rather than of content.
	kind string
	// occurred_at is the RFC3339 time the change was recorded.
	occurred_at string
}

// Registry is the in-memory representation of a registry's contents.
pub struct Registry {
pub mut:
	modules map[string]RegistryEntry
	changes []Change
}

// new_registry creates an empty registry.
fn new_registry() Registry {
	return Registry{
		modules: map[string]RegistryEntry{}
		changes: []Change{}
	}
}

// record_change appends one entry to the change log. The log is append-only:
// a mirror relies on `since` only ever returning entries at or after it.
fn (mut r Registry) record_change(kind string, module string, version string) {
	r.changes << Change{
		module:      module
		version:     version
		kind:        kind
		occurred_at: time.utc().format_rfc3339()
	}
}

// add_module adds or updates a module in the registry.
pub fn (mut r Registry) add_module(info ModuleInfo) {
	mut entry := r.modules[info.name]
	entry.name = info.name
	entry.versions << info
	r.modules[info.name] = entry
	r.record_change('publish', info.name, info.version)
}

// list_versions returns all versions of a module, sorted by semver descending.
pub fn (r &Registry) list_versions(name string) []string {
	entry := r.modules[name] or { return [] }
	mut versions := entry.versions.clone()
	versions.sort_with_compare(fn (a &ModuleInfo, b &ModuleInfo) int {
		va := semver.from(a.version) or { semver.Version{} }
		vb := semver.from(b.version) or { semver.Version{} }
		if va > vb {
			return -1
		}
		if va < vb {
			return 1
		}
		return 0
	})
	return versions.map(it.version)
}

// get_info returns the metadata for a specific version of a module.
pub fn (r &Registry) get_info(name string, version string) ?ModuleInfo {
	entry := r.modules[name] or { return none }
	for v in entry.versions {
		if v.version == version {
			return v
		}
	}
	return none
}

// get_latest returns the highest non-yanked version of a module.
pub fn (r &Registry) get_latest(name string) ?ModuleInfo {
	entry := r.modules[name] or { return none }
	mut candidates := entry.versions.filter(!it.yanked)
	if candidates.len == 0 {
		return none
	}
	candidates.sort_with_compare(fn (a &ModuleInfo, b &ModuleInfo) int {
		va := semver.from(a.version) or { semver.Version{} }
		vb := semver.from(b.version) or { semver.Version{} }
		if va > vb {
			return -1
		}
		if va < vb {
			return 1
		}
		return 0
	})
	return candidates[0]
}

// yank marks a version as yanked.
pub fn (mut r Registry) yank(name string, version string) bool {
	mut entry := r.modules[name] or { return false }
	for mut v in entry.versions {
		if v.version == version {
			v.yanked = true
			r.modules[name] = entry
			r.record_change('yank', name, version)
			return true
		}
	}
	return false
}

// unyank unmarks a version as yanked.
pub fn (mut r Registry) unyank(name string, version string) bool {
	mut entry := r.modules[name] or { return false }
	for mut v in entry.versions {
		if v.version == version {
			v.yanked = false
			r.modules[name] = entry
			r.record_change('unyank', name, version)
			return true
		}
	}
	return false
}

// changes_since returns the changes recorded at or after `unix_ts`, so a mirror
// holding a copy from that moment can bring it up to date without reading the
// whole index. An entry whose time cannot be parsed is skipped rather than
// reported: a mirror asking for a bad `since` wants nothing, not a crash.
pub fn (r &Registry) changes_since(unix_ts i64) []Change {
	mut result := []Change{}
	for c in r.changes {
		recorded := time.parse_rfc3339(c.occurred_at) or { continue }
		if recorded.unix() >= unix_ts {
			result << c
		}
	}
	return result
}

// search returns modules whose name or description matches the query.
pub fn (r &Registry) search(query string) []RegistryEntry {
	mut results := []RegistryEntry{}
	for _, entry in r.modules {
		if entry.name.contains(query) {
			results << entry
			continue
		}
		if entry.versions.any(it.description.contains(query)) {
			results << entry
		}
	}
	return results
}

// export_json exports the registry as JSON.
pub fn (r &Registry) export_json() string {
	return json2.encode(r, prettify: true)
}

// import_json imports a registry from JSON.
pub fn import_json(data string) !Registry {
	r := json2.decode[Registry](data) or {
		return error('failed to parse registry JSON: ${err.msg()}')
	}
	return r
}

// registry_dir returns the directory where registry data is stored.
fn registry_dir() string {
	return os.join_path(os.getwd(), '.vpm-registry')
}

// artifacts_dir returns where published module archives are kept. Each is named
// by its own version, so the index and the archive cannot drift apart on a
// rename.
fn artifacts_dir() string {
	return os.join_path(registry_dir(), 'artifacts')
}

// artifact_path returns the archive holding `name` at `version`.
// A version may hold characters that are legal in a URL but not in a file name,
// so they are percent-encoded before it becomes a path component.
fn artifact_path(name string, version string) string {
	safe := version.replace('/', '%2F').replace('\\', '%5C').replace(':', '%3A')
	return os.join_path(artifacts_dir(), name, '${safe}.zip')
}

// registry_artifact_component accepts one nonempty path component for an artifact.
fn registry_artifact_component(value string) bool {
	return value != '' && value !in ['.', '..'] && value.trim_right(' .') == value
		&& !value.contains_any('/\\:\0\r\n')
}

// registry_index_path returns the path to the registry index file.
fn registry_index_path() string {
	return os.join_path(registry_dir(), 'index.json')
}

// registry_advisories_path returns the advisory feed file of this registry. It
// sits beside the index and is served as-is, so an operator can update it
// without republishing the registry.
fn registry_advisories_path() string {
	return os.join_path(registry_dir(), registry_advisories_file_name)
}

// registry_key_path returns the path to the registry's signing key, kept
// beside the index and never served. The environment variable takes
// precedence so a registry can be signed without writing a key to disk.
fn registry_key_path() string {
	return os.join_path(registry_dir(), registry_key_file_name)
}

// publish records `info` and stores its archive, refusing anything whose bytes
// do not match the checksum it claims. A registry that accepted a mismatched
// archive would hand out sources that nobody vouched for.
pub fn (mut r Registry) publish(info ModuleInfo, archive_path string) ! {
	if !registry_artifact_component(info.name) || !registry_artifact_component(info.version) {
		return error('module name and version must be nonempty artifact path components')
	}
	content := os.read_file(archive_path) or {
		return error('failed to read the archive for `${info.name}`: ${err.msg()}')
	}
	claimed := info.checksum.trim_string_left('sha256:').trim_string_left('SHA256:')
	actual := sha256_hex(content.bytes())
	if claimed != '' && claimed != actual {
		return error('the archive for `${info.name}@${info.version}` hashes to `${actual}`, but the metadata claims `${claimed}`')
	}
	// An already-published version is immutable: replacing it would change what
	// an existing lockfile points at, so it is refused rather than overwritten.
	if existing := r.get_info(info.name, info.version) {
		if existing.checksum.trim_string_left('sha256:').trim_string_left('SHA256:') == actual {
			return
		}
		return error('`${info.name}@${info.version}` is already published; a version cannot be replaced')
	}
	dest := artifact_path(info.name, info.version)
	os.mkdir_all(os.dir(dest)) or {}
	os.write_file(dest, content) or {
		return error('failed to store the archive for `${info.name}@${info.version}`: ${err.msg()}')
	}
	// Record verified bytes with the spelling used by downloads and SPDX consumers.
	r.add_module(ModuleInfo{
		...info
		checksum: 'sha256:${actual}'
	})
}

// save persists the registry to disk.
pub fn (r &Registry) save() ! {
	dir := registry_dir()
	os.mkdir_all(dir) or {
		return error('failed to create registry directory: ${err.msg()}')
	}
	os.write_file(registry_index_path(), r.export_json()) or {
		return error('failed to write registry index: ${err.msg()}')
	}
}

// Check the directory entry itself so a dangling link is not mistaken for a missing file.
fn registry_path_missing(path string) bool {
	os.lstat(path) or { return os.is_not_exist(err) }
	return false
}

// load_registry loads the registry from disk. A missing index is an empty
// registry, which is what a fresh installation has; an index that exists but
// cannot be read or parsed is an error, because serving it as empty would hide
// a damaged registry from its operator.
pub fn load_registry() !Registry {
	index_path := registry_index_path()
	data := os.read_file(index_path) or {
		if os.is_not_exist(err) {
			dir := os.dir(index_path)
			if registry_path_missing(dir) || (os.is_dir(dir) && registry_path_missing(index_path)) {
				return new_registry()
			}
		}
		return error('failed to read registry index `${index_path}`: ${err.msg()}')
	}
	return import_json(data) or {
		return error('failed to parse registry index `${index_path}`: ${err.msg()}')
	}
}

// RegistryResponse is one registry answer as it goes over the wire: a status,
// the body, and the entity tag that lets a client revalidate the body without
// transferring it again.
pub struct RegistryResponse {
pub mut:
	status_code int = 200
	body        string
	etag        string
	// artifact_path names a file the transport should stream instead of sending
	// `body`. An archive is not text, so it cannot be carried by the string
	// every other endpoint returns.
	artifact_path string
}

// serve routes a request through `handle_request` and applies HTTP caching.
// It computes the entity tag of the answer and replies `304 Not Modified`
// when the client's cached copy is still current, so an unchanged index costs
// a header exchange rather than a full retransmission.
pub fn serve(registry Registry, method string, path string, query map[string]string, headers map[string]string, opts RequestOptions) RegistryResponse {
	// An archive is streamed, so it never has a body to hash for an entity tag
	// and never answers a conditional request.
	if method == 'GET' {
		if artifact := artifact_request(registry, path) {
			return artifact
		}
	}
	mut resp := route(registry, method, path, query, opts)
	etag := etag_of(resp.body)
	if method == 'GET' && resp.status_code == 200
		&& etag_matches(headers['If-None-Match'] or { '' }, etag) {
		return RegistryResponse{
			status_code: 304
			body:        ''
			etag:        etag
		}
	}
	resp.etag = etag
	return resp
}

// etag_of returns the entity tag for `body`: the sha256 of its bytes inside the
// double quotes the HTTP grammar requires. The same body always yields the
// same tag and a different body never does, which is what makes a client's
// comparison meaningful.
fn etag_of(body string) string {
	return '"${sha256_hex(body.bytes())}"'
}

// sha256_hex is the hex digest of `data`, shared by the entity tag and by the
// content hashes recorded for downloaded modules.
fn sha256_hex(data []u8) string {
	sum := sha256.sum(data)
	mut hex := ''
	for b in sum {
		hex += b.hex()
	}
	return hex
}

// etag_matches reports whether `if_none_match` names the same entity as `etag`.
// A client may send several tags separated by commas, may mark one with the
// weak validator prefix `W/`, and may send `*` to ask for whatever is current.
fn etag_matches(if_none_match string, etag string) bool {
	candidate := if_none_match.trim_space()
	if candidate == '' {
		return false
	}
	if candidate == '*' {
		return true
	}
	for raw in candidate.split(',') {
		mut tag := raw.trim_space()
		if tag.starts_with('W/') {
			tag = tag.all_after('W/').trim_space()
		}
		if tag == etag {
			return true
		}
	}
	return false
}

// RequestOptions carries what a mutating request sends that a plain GET does
// not. It is a params struct so a caller that has no body can omit it.
@[params]
pub struct RequestOptions {
pub:
	// body is the JSON payload of a PUT, empty for reads.
	body string
	// base_url is the HTTP transport's origin, used by configuration and SPDX links.
	base_url string
}

// artifact_request answers `GET /<module>/@v/<version>.zip`, the route that
// delivers a module's sources. It is separate from `handle_request` because an
// archive is not text: the response names a file for the transport to stream
// rather than carrying it in the string every other endpoint returns.
pub fn artifact_request(registry Registry, path string) ?RegistryResponse {
	parts := path.trim_left('/').split('/')
	if parts.len != 3 || parts[1] != '@v' || !parts[2].ends_with('.zip') {
		return none
	}
	version := parts[2].trim_string_right('.zip')
	if !registry_artifact_component(parts[0]) || !registry_artifact_component(version) {
		return none
	}
	archive := artifact_path(parts[0], version)
	if !os.exists(archive) {
		return none
	}
	read_registry_artifact(registry, parts[0], version, archive) or { return none }
	return RegistryResponse{
		artifact_path: archive
	}
}

// read_registry_artifact verifies the exact bytes returned to an archive transport.
fn read_registry_artifact(registry Registry, name string, version string, archive string) ?string {
	info := registry.get_info(name, version) or { return none }
	content := os.read_file(archive) or { return none }
	actual := sha256_hex(content.bytes())
	claimed := info.checksum.trim_string_left('sha256:').trim_string_left('SHA256:')
	if claimed == '' || claimed != actual {
		return none
	}
	return content
}

// not_found_body is what the router answers for anything it does not serve.
// `route` maps exactly this body to 404, so the two halves share one contract:
// a client tells "not found" from success by the status line rather than by
// parsing the body. Any other error the router can produce still needs a status
// of its own, and adding one means giving `route` the case to map it.
const not_found_body = '{"error": "not found"}'

// registry_error_body is what a route answers when the registry's own data is
// unusable. `route` maps it to 500, so a broken document is never handed to a
// client as a successful answer.
const registry_error_body = '{"error": "internal server error"}'

// route answers one request through the router and gives it a status. The
// router itself returns text; this is where that text becomes an HTTP response.
pub fn route(registry Registry, method string, path string, query map[string]string, opts RequestOptions) RegistryResponse {
	body := handle_request(registry, method, path, query, opts)
	status_code := match body {
		not_found_body { 404 }
		registry_error_body { 500 }
		else { 200 }
	}
	return RegistryResponse{
		status_code: status_code
		body:        body
	}
}

// handle_request routes a registry API request to the appropriate handler.
// This is the entry point for the registry HTTP server.
pub fn handle_request(registry Registry, method string, path string, query map[string]string, opts RequestOptions) string {
	parts := path.trim_left('/').split('/')
	if parts.len == 0 {
		return not_found_body
	}

	// GET /config.json
	if path == '/config.json' && method == 'GET' {
		return json2.encode(RegistryConfig{
			dl:            if opts.base_url == '' { '/' } else { opts.base_url.trim_right('/') }
			api:           '${opts.base_url.trim_right('/')}/api'
			auth_required: false
			public_key:    registry.public_key_hex()
		})
	}

	// GET /<module>/@v/list
	if parts.len == 3 && parts[1] == '@v' && parts[2] == 'list' && method == 'GET' {
		versions := registry.list_versions(parts[0])
		return json2.encode(versions)
	}

	// GET /<module>/@v/<version>.info
	if parts.len == 3 && parts[1] == '@v' && parts[2].ends_with('.info') && method == 'GET' {
		version := parts[2].trim_string_right('.info')
		info := registry.get_info(parts[0], version) or {
			return not_found_body
		}
		return json2.encode(info)
	}

	// GET /<module>/@latest
	if parts.len == 2 && parts[1] == '@latest' && method == 'GET' {
		info := registry.get_latest(parts[0]) or {
			return not_found_body
		}
		return json2.encode(info)
	}
	// GET /api/search?q=<query>
	if path == '/api/search' && method == 'GET' {
		q := query['q'] or { '' }
		results := registry.search(q)
		return json2.encode(results)
	}

	// GET /api/modules/<module>
	if parts.len == 3 && parts[0] == 'api' && parts[1] == 'modules' && method == 'GET' {
		entry := registry.modules[parts[2]] or {
			return not_found_body
		}
		return json2.encode(entry)
	}

	// GET /sbom.spdx.json renders the software bill of materials for the
	// registry, so a consumer can audit what it is about to install without
	// resolving the graph itself.
	if path == '/sbom.spdx.json' && method == 'GET' {
		namespace := query['namespace'] or { 'https://vpm.local/spdx/vpm-registry' }
		download_base := query['dl'] or { opts.base_url }
		return registry.spdx_json(namespace, download_base)
	}

	// GET /api/changes?since=<unix timestamp> returns only the changes a mirror
	// needs, so bringing a copy up to date does not mean reading the index.
	if path == '/api/changes' && method == 'GET' {
		since := (query['since'] or { '0' }).i64()
		return json2.encode(registry.changes_since(since))
	}

	// GET /advisories.json serves the security advisories this registry
	// publishes for the modules it hosts. GET /advisories.json.sig serves the
	// ed25519 signature over the exact bytes of that feed, so a client that
	// pinned the registry key can tell a real feed from one injected into a
	// mirror.
	if path == '/advisories.json' && method == 'GET' {
		return registry.advisories_json()
	}
	if path == '/advisories.json.sig' && method == 'GET' {
		return json2.encode(registry.advisories_signature())
	}

	// GET /<module>/@v/<version>.zip streams the published archive. The bytes
	// are verified against the checksum the index recorded before being served,
	// so a corrupted or tampered store is caught here rather than at the client.
	// GET /index.json serves the exact bytes the registry signs, so a client
	// can verify the signature without re-encoding the index into a different
	// document. GET /signature.sig serves the ed25519 signature over it. A
	// client that knows the public key can tell a mirror apart from the
	// origin, because a mirror has no key to sign with.
	if path == '/index.json' && method == 'GET' {
		return registry.canonical_json()
	}
	if path == '/${registry_signature_file_name}' && method == 'GET' {
		return json2.encode(registry.signature())
	}

	return not_found_body
}

// registry_key_is_private reports whether the key file may be loaded. On Unix
// a key readable by group or others lets any local user forge signatures, so
// it is refused. Windows has no equivalent mode check, so the file is
// accepted there.
fn registry_key_is_private(path string) bool {
	$if windows {
		return true
	}
	st := os.stat(path) or { return false }
	mode := st.get_mode()
	return !mode.group.read && !mode.others.read
}

// signing_key loads the registry's private key seed, from `VPM_REGISTRY_KEY`
// when set and from the key file beside the index otherwise. Both hold hex.
fn (r &Registry) signing_key() ?ed25519.PrivateKey {
	raw := os.getenv_opt(registry_key_env) or {
		path := registry_key_path()
		if !registry_key_is_private(path) {
			return none
		}
		os.read_file(path) or { return none }
	}
	hex := raw.trim_space()
	if hex == '' {
		return none
	}
	seed := hexcode.decode(hex) or { return none }
	if seed.len != ed25519.seed_size {
		return none
	}
	return ed25519.new_key_from_seed(seed)
}

// public_key_hex returns the hex-encoded public key that vouches for this
// registry, or '' when it holds no signing key.
pub fn (r &Registry) public_key_hex() string {
	key := r.signing_key() or { return '' }
	return key.public_key().hex()
}

// SignedIndex is the part of a registry that its signature vouches for. The
// change log is deliberately outside it: it records wall-clock times, so
// including it would make an unchanged registry produce a different signature
// on every run, even though the module metadata being signed has not moved.
struct SignedIndex {
	modules map[string]RegistryEntry
}

// canonical_json is the byte sequence the signature covers. It must be a pure
// function of the registry's contents — sorted keys, and no wall-clock time —
// or the same registry would produce a different signature on each run.
fn (r &Registry) canonical_json() string {
	mut names := r.modules.keys()
	names.sort()
	mut modules := map[string]RegistryEntry{}
	for name in names {
		entry := r.modules[name] or { continue }
		mut versions := []ModuleInfo{}
		for info in entry.versions {
			mut dependency_names := info.dependencies.keys()
			dependency_names.sort()
			mut dependencies := map[string]string{}
			for dependency in dependency_names {
				dependencies[dependency] = info.dependencies[dependency]
			}
			mut feature_names := info.features.keys()
			feature_names.sort()
			mut features := map[string][]string{}
			for feature in feature_names {
				features[feature] = info.features[feature]
			}
			versions << ModuleInfo{
				...info
				dependencies: dependencies
				features:     features
			}
		}
		modules[name] = RegistryEntry{
			name:     entry.name
			versions: versions
		}
	}
	return json2.encode(SignedIndex{
		modules: modules
	})
}

// advisories_json returns the advisory feed this registry serves. A registry
// that publishes none serves an empty array; a feed that cannot be parsed is
// reported as a server error rather than as an empty feed, since an empty feed
// would claim there is nothing to fix.
pub fn (r &Registry) advisories_json() string {
	path := registry_advisories_path()
	if !os.exists(path) && !os.is_link(path) {
		return '[]'
	}
	if !os.is_file(path) {
		return registry_error_body
	}
	data := os.read_file(path) or { return registry_error_body }
	advisories := parse_advisories(data) or { return registry_error_body }
	return json2.encode(advisories)
}

// advisories_signature signs the advisory feed exactly as it is served. An
// unsigned registry, or one whose feed cannot be read, returns '', which a
// client reads as "this registry does not vouch for the feed".
pub fn (r &Registry) advisories_signature() string {
	key := r.signing_key() or { return '' }
	body := r.advisories_json()
	if body == registry_error_body {
		return ''
	}
	sig := ed25519.sign(key, body.bytes()) or { return '' }
	return sig.hex()
}

// signature signs the canonical form of the index and returns a hex-encoded
// ed25519 signature. An unsigned registry returns '', which a client reads as
// "this registry does not vouch for itself".
pub fn (r &Registry) signature() string {
	key := r.signing_key() or { return '' }
	sig := ed25519.sign(key, r.canonical_json().bytes()) or { return '' }
	return sig.hex()
}

// verify_signature reports whether `sig_hex` over this registry's canonical
// form was produced by the holder of `public_key_hex`. A registry whose
// contents were edited after signing fails, because the canonical form no
// longer matches what was signed.
pub fn (r &Registry) verify_signature(public_key_hex string, sig_hex string) bool {
	public_bytes := hexcode.decode(public_key_hex) or { return false }
	sig := hexcode.decode(sig_hex) or { return false }
	return ed25519.verify(public_bytes, r.canonical_json().bytes(), sig) or { false }
}
