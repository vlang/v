module main

import crypto.ed25519
import crypto.sha256
import encoding.hex as hexcode
import json2
import net.urllib
import os

// RegistryModule is one version of a module as the registry protocol describes
// it: what `registry.v` encodes as `ModuleInfo` and serves from the `@latest` and
// `@v/<version>.info` routes.
//
// It is deliberately a type of its own rather than an alias of `ModuleInfo`, so
// that a field the server gains does not silently widen the client's API, and a
// field it renames or drops fails registry_client_test.v instead of decoding to
// a zero value that no caller can tell from a real module.
//
// The names below are the ones `json2.encode` writes for `ModuleInfo`. The tests
// encode both structs and compare the bytes, so the two halves of the protocol
// cannot drift apart while the suite is green.
pub struct RegistryModule {
pub:
	name         string
	version      string
	description  string
	license      string
	dependencies map[string]string
	checksum     string
	published_at string
	features     map[string][]string
	yanked       bool
}

// registry_answer_is_absent reports whether a registry's answer describes
// nothing. `registry.v` maps exactly `not_found_body` to 404 and has no other
// error body, so the status is the contract; the body is compared as well,
// because a registry reached through something that rewrites status lines
// answers the same body with a 200, and that must not be read as a module.
//
// Whether an answer is absent is a decision of its own rather than a branch in
// each fetch, because it is the one rule every caller depends on: an absent
// module has to reach the caller as an error, since "try the next registry" is
// what `get_mod_vpm_info` does on a 404 and a zero-valued struct is not that.
fn registry_answer_is_absent(status_code int, body string) bool {
	return status_code == 404 || body.trim_space() == not_found_body
}

// registry_get requests `path` from the registry at `url` and returns the body of
// the 200 answer. The request goes through `registry_http_get`, which attaches the
// bearer token `registry_token` finds for the host, so a private registry is
// authenticated without attaching its token to public metadata requests.
fn registry_get(url string, path string) !string {
	resp := registry_http_get(url + path) or {
		return error('the registry at `${url}` did not answer a request for `${path}`: ${err.msg()}')
	}
	if registry_answer_is_absent(resp.status_code, resp.body) {
		return error('the registry at `${url}` does not serve `${path}`.')
	}
	if resp.status_code != 200 {
		return error('the registry at `${url}` answered ${resp.status_code} for `${path}`.')
	}
	return resp.body
}

// decode_registry_module reads one module body and checks it against the
// requested route. A body that is valid JSON but names no module is refused,
// because a registry that reports not-found in the body rather than in the
// status line produces exactly that, and decoding it would hand back a module
// with an empty name. A body naming another module or, when a version was
// requested, another version is refused for the same reason: the caller must
// be able to trust that the response belongs to the requested route.
fn decode_registry_module(url string, name string, version string, body string) !RegistryModule {
	info := json2.decode[RegistryModule](body) or {
		return error('the registry at `${url}` did not describe `${name}` as JSON: ${err.msg()}')
	}
	if info.name == '' {
		return error('the registry at `${url}` holds no metadata for `${name}`.')
	}
	if info.name != name {
		return error('the registry at `${url}` answered for `${name}` with metadata for `${info.name}`.')
	}
	if version != '' && info.version != version {
		return error('the registry at `${url}` answered `${info.name}@${info.version}` for `${name}@${version}`.')
	}
	return info
}

// decode_registry_versions reads the version list body. It is a private function
// of its own so the empty-list rule can be exercised without a registry.
fn decode_registry_versions(url string, name string, body string) ![]string {
	return json2.decode[[]string](body) or {
		return error('the registry at `${url}` did not list the versions of `${name}` as JSON: ${err.msg()}')
	}
}

// fetch_registry_versions returns the versions of `name` that the registry at
// `url` serves, in the order it lists them: semver, highest first.
//
// A module the registry has never heard of is not an error. Its route answers
// 200 with an empty array, so an unknown module comes back as an empty list
// rather than as a failure. A 404 means the registry does not serve this route
// at all, which is returned as an error, so a caller can tell a registry that
// holds no such module from one that speaks a different protocol.
pub fn fetch_registry_versions(url string, name string) ![]string {
	return decode_registry_versions(url, name, registry_get(url, '/${name}/@v/list')!)
}

// fetch_registry_latest returns the metadata for the highest version of `name`
// that the registry at `url` has not yanked.
//
// A 404, meaning either that the registry does not hold `name` or that it does
// not serve this route, is returned as an error naming the module. It is never
// returned as a zero-valued RegistryModule, because a caller resolving a module
// has to be able to go on to the next candidate registry.
pub fn fetch_registry_latest(url string, name string) !RegistryModule {
	return decode_registry_module(url, name, '', registry_get(url, '/${name}/@latest')!)
}

// fetch_registry_info returns the metadata for `name` at `version`, as served by
// `/<module>/@v/<version>.info`.
//
// A 404, meaning either that no such version is published or that the registry
// does not serve this route, is returned as an error naming the module and the
// version. It is never returned as a zero-valued RegistryModule, so a caller can
// tell a version that was never published from one whose metadata is empty.
pub fn fetch_registry_info(url string, name string, version string) !RegistryModule {
	return decode_registry_module(url, name, version, registry_get(url, '/${name}/@v/${version}.info')!)
}

// fetch_registry_config returns the configuration document the registry at `url`
// serves at its root, which is where it publishes the base its archives are
// served from. A registry that does not serve the document is an error: without
// it nothing says where the sources of a module are.
pub fn fetch_registry_config(url string) !RegistryConfig {
	return json2.decode[RegistryConfig](registry_get(url, '/config.json')!) or {
		return error('the registry at `${url}` did not describe its configuration as JSON: ${err.msg()}')
	}
}

// registry_archive_base returns the base url the registry at `url` serves its
// module archives from.
//
// A base on an RFC 2606 documentation domain is refused, because it names no
// registry that served a module. The HTTP server advertises its own origin.
pub fn registry_archive_base(url string) !string {
	return resolve_registry_archive_base(url, fetch_registry_config(url)!.dl)
}

// resolve_registry_archive_base resolves configuration URLs against the registry URL.
fn resolve_registry_archive_base(url string, value string) !string {
	base := value.trim_space()
	if base == '' {
		return error('the registry at `${url}` names no archive base in its configuration.')
	}
	reference := urllib.parse(base) or {
		return error('the registry at `${url}` names the archive base `${base}`, which is not a url.')
	}
	origin := urllib.parse(url.trim_right('/') + '/')!
	parsed := origin.resolve_reference(reference)!
	if parsed.scheme !in ['http', 'https'] || parsed.host == '' {
		return error('the registry at `${url}` names the archive base `${base}`, which is not an HTTP url.')
	}
	host := parsed.hostname().to_lower()
	if registry_placeholder_host(host) {
		return error('the registry at `${url}` names the placeholder archive base `${base}`.')
	}
	return parsed.str().trim_right('/')
}

// registry_placeholder_host reports whether `host` is one of the RFC 2606
// documentation domains, or a subdomain of one. Those hosts exist so that an
// example can name a url without naming a server, which is the opposite of what
// a registry naming its archive base needs.
fn registry_placeholder_host(host string) bool {
	return host == '' || ['example.com', 'example.net', 'example.org'].any(host == it
		|| host.ends_with('.' + it))
}

// RegistryIndexEntry is one module in the signed registry index, in the shape
// `registry.v` signs as its canonical JSON.
pub struct RegistryIndexEntry {
pub:
	name     string
	versions []RegistryModule
}

// RegistryIndex is the registry catalogue a signature vouches for. It is a
// client-side type on purpose, like RegistryModule: a field the server gains
// does not silently widen what the client trusts.
pub struct RegistryIndex {
pub:
	modules map[string]RegistryIndexEntry
}

// registry_identity keeps the scheme, non-default port and path prefix.
// Host names are case insensitive, but paths on a shared host are not.
fn registry_identity(url string) string {
	mut parsed := urllib.parse(normalize_server_url(url)) or { return '' }
	parsed.scheme = parsed.scheme.to_lower()
	parsed.host = parsed.host.to_lower()
	if parsed.host == '' || parsed.scheme !in ['http', 'https'] {
		return ''
	}
	if (parsed.scheme == 'https' && parsed.port() == '443')
		|| (parsed.scheme == 'http' && parsed.port() == '80') {
		parsed.host = parsed.host.all_before_last(':')
	}
	return parsed.str().trim_right('/')
}

// Default registries cannot fall back to unverified metadata.
fn registry_is_default(url string) bool {
	normalized := registry_identity(url)
	return normalized != '' && default_vpm_server_urls.any(registry_identity(it) == normalized)
}

// Hash the normalized URL so prefixes and ports are part of the pin while
// keeping the filename portable.
fn registry_index_pin_path(url string) string {
	identity := registry_identity(url)
	if identity == '' {
		return ''
	}
	return os.join_path(os.vmodules_dir(), '.vpm', 'registry-keys', '${sha256.hexhash(identity)}.pub')
}

// registry_key_decision returns the key to trust, given the pin this client
// already has ('' on first use) and the key the registry serves. A pin the
// server can replace is not a pin, so a changed or dropped key is an error.
fn registry_key_decision(pinned string, served string, is_default bool) !string {
	if served == '' {
		if pinned != '' {
			return error('it no longer serves the public key this client pinned (${pinned}).')
		}
		if is_default {
			return error('it serves no public key, and a default registry must be signed.')
		}
		return ''
	}
	if pinned != '' && pinned != served {
		return error('it is signed by `${served}`, but this client pinned `${pinned}`. If the key was rotated, verify the rotation notice and update the pin.')
	}
	return served
}

// Reading the advertised key must not make it trusted on disk.
fn trusted_registry_key(url string, served string) !string {
	path := registry_index_pin_path(url)
	if path == '' {
		return error('the registry url `${url}` names no host.')
	}
	mut pinned := ''
	if os.exists(path) {
		pinned = os.read_file(path)!.trim_space()
		if pinned == '' {
			return error('the registry key pin at `${path}` is empty.')
		}
	}
	return registry_key_decision(pinned, served, registry_is_default(url))
}

// Remember a key only after verifying the signed document. Exclusive
// creation prevents concurrent first requests from replacing each other's pin.
fn remember_registry_key(url string, key string) ! {
	path := registry_index_pin_path(url)
	if path == '' || key == '' {
		return error('cannot record an empty registry identity or key')
	}
	if os.exists(path) {
		trusted_registry_key(url, key)!
		return
	}
	os.mkdir_all(os.dir(path))!
	mut pin := os.open_file(path, 'wx', 0o600) or {
		if os.exists(path) {
			trusted_registry_key(url, key)!
			return
		}
		return err
	}
	defer { pin.close() }
	pin.set_unbuffered()
	pin.write_string(key + '\n')!
}

// verify_signed_bytes checks `signature` over the exact bytes of `body`
// against `public_key`. `what` names the document in the error, so a failed
// advisory check does not read like a failed index check. The body is never
// re-encoded: the signature covers what was served.
fn verify_signed_bytes(url string, what string, public_key string, body string, signature string) ! {
	key := hexcode.decode(public_key) or {
		return error('the registry at `${url}` serves a public key that is not hex.')
	}
	sig := hexcode.decode(signature) or {
		return error('the registry at `${url}` serves ${what} signature that is not hex.')
	}
	if !(ed25519.verify(key, body.bytes(), sig) or { false }) {
		return error('the registry at `${url}` served ${what} that does not match its signature.')
	}
}

fn verify_registry_index(url string, public_key string, body string, signature string) ! {
	verify_signed_bytes(url, 'an index', public_key, body, signature)!
}

// fetch_registry_index checks the exact bytes served by the registry.
pub fn fetch_registry_index(url string) !RegistryIndex {
	checked := read_registry_index(url, registry_get(url, '/index.json')!)!
	return checked.index
}

struct RegistryIndexCheck {
	index    RegistryIndex
	verified bool
}

fn read_registry_index(url string, body string) !RegistryIndexCheck {
	config := fetch_registry_config(url)!
	key := trusted_registry_key(url, config.public_key)!
	if key == '' {
		eprintln('vpm: warning: the registry at `${url}` is not signed; its index is used unverified.')
	} else {
		signature := json2.decode[string](registry_get(url, '/${registry_signature_file_name}')!)!
		verify_registry_index(url, key, body, signature)!
	}
	index := json2.decode[RegistryIndex](body) or {
		return error('the registry at `${url}` served an index that is not JSON: ${err.msg()}')
	}
	if key != '' {
		remember_registry_key(url, key)!
	}
	return RegistryIndexCheck{
		index:    index
		verified: key != ''
	}
}

// Only an unavailable index may take the legacy path. Once a registry
// supplies an index, a failed signature must fail even on the first request.
fn registry_index_check(url string) !RegistryIndexCheck {
	body := registry_get(url, '/index.json') or {
		if registry_is_default(url) || os.exists(registry_index_pin_path(url)) {
			return err
		}
		eprintln('vpm: warning: the registry at `${url}` serves no index; its metadata is used unverified.')
		return RegistryIndexCheck{}
	}
	return read_registry_index(url, body)
}

// A matching checksum alone says nothing about withdrawals or dependency
// changes. Resolve from the signed entry and reject conflicting metadata.
fn (check RegistryIndexCheck) module_info(info RegistryModule) !RegistryModule {
	if !check.verified {
		return info
	}
	entry := check.index.modules[info.name] or {
		return error('no signed metadata for `${info.name}`')
	}
	for signed in entry.versions {
		if signed.version != info.version {
			continue
		}
		if entry.name != info.name || signed.name != info.name || signed.checksum != info.checksum
			|| signed.yanked != info.yanked || signed.dependencies != info.dependencies {
			return error('metadata for `${info.name}@${info.version}` conflicts with the signed index')
		}
		return signed
	}
	return error('no signed metadata for `${info.name}@${info.version}`')
}
