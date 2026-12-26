// Module httpreplay provides deterministic, on-disk HTTP response cassettes
// for testing and replaying AI runtime requests without live network access.
//
// Each exchange is stored as a JSON file in a directory, keyed by the SHA256
// hash of the uppercased method, URL, and canonical request body. Canonical
// body normalization converts CRLF to LF and trims outer whitespace; JSON key
// order is not normalized.
//
// Request bodies are never written to disk (only their hash is stored).
// Sensitive response headers are redacted when cassettes are written, but
// response bodies are not: they may contain prompt-derived content and should
// be reviewed before sharing cassettes.
//
// Inspired by Kujo's secure AI scripting primitives.
module httpreplay

import crypto.sha256
import json2
import net.urllib
import os

// redacted_marker replaces sensitive headers when cassettes are written to disk.
pub const redacted_marker = '[REDACTED]'

// err_no_cassette is the prefix of errors returned on a cassette miss.
pub const err_no_cassette = 'httpreplay: no cassette for request'

// max_cassette_bytes is the upper bound on one serialized cassette.
pub const max_cassette_bytes = 1024 * 1024

// Mode controls how a cassette miss is reported to the caller.
pub enum Mode {
	// strict fails closed: a miss is an error and no live network call is made.
	strict
	// record signals a miss so the caller can fetch the response and call store().
	record
	// fallthrough signals a miss so the caller may fall through to live HTTP.
	fallthrough
}

// Response is a recorded HTTP response.
pub struct Response {
pub:
	status  int
	headers map[string]string
	body    string
}

// Cassette is the on-disk JSON representation of one recorded exchange.
// The request body is intentionally absent so secrets in requests are not persisted.
struct Cassette {
	key      string
	method   string
	url      string
	response Response
}

// Replay is a directory-backed cassette store with an optional endpoint allowlist.
pub struct Replay {
pub:
	dir string
pub mut:
	mode Mode
	// max_entry_bytes can lower the write limit below max_cassette_bytes.
	max_entry_bytes int
mut:
	entries           map[string]Cassette
	allowed_endpoints []string
}

// new opens the cassette directory in `mode`, loading any existing cassettes.
// The directory is created if it does not exist.
pub fn new(dir string, mode Mode) !Replay {
	if dir.trim_space() == '' {
		return error('httpreplay: cassette directory must not be empty')
	}
	os.mkdir_all(dir)!
	mut replay := load(dir)!
	replay.mode = mode
	return replay
}

// load opens an existing cassette directory in strict mode.
// With no configured allowlist, all endpoints are unrestricted by default.
// Cassettes larger than max_cassette_bytes are rejected before their contents
// are read, and sensitive headers are redacted on load.
pub fn load(dir string) !Replay {
	if !os.is_dir(dir) {
		return error('httpreplay: cassette directory does not exist: ${dir}')
	}
	mut entries := map[string]Cassette{}
	for name in os.ls(dir)! {
		if !name.ends_with('.json') {
			continue
		}
		path := os.join_path(dir, name)
		if !os.is_file(path) {
			continue
		}
		size := os.file_size(path)
		if size > max_cassette_bytes {
			return error('httpreplay: cassette exceeds size limit: ${path} (${size} > ${max_cassette_bytes} bytes)')
		}
		data := os.read_file(path)!
		if data.len > max_cassette_bytes {
			return error('httpreplay: cassette exceeds size limit: ${path} (${data.len} > ${max_cassette_bytes} bytes)')
		}
		cassette := json2.decode[Cassette](data)!
		if !valid_cassette_key(cassette.key) || name != '${cassette.key}.json' {
			return error('httpreplay: invalid cassette key: ${path}')
		}
		entries[cassette.key] = Cassette{
			key:      cassette.key
			method:   cassette.method
			url:      cassette.url
			response: redact_response(cassette.response)
		}
	}
	return Replay{
		dir:             dir
		mode:            .strict
		max_entry_bytes: max_cassette_bytes
		entries:         entries
	}
}

// lookup returns the recorded response for `method`, `url`, and `body`.
// On a miss it returns an error whose message starts with `err_no_cassette`;
// use `is_miss(err)` to detect it. In strict mode this error is terminal and
// callers must not fall through to the network.
pub fn (r Replay) lookup(method string, url string, body string) !Response {
	r.check_endpoint(url)!
	key := request_key(method, url, body)
	if entry := r.entries[key] {
		return entry.response
	}
	short_key := key[..12]
	return error('${err_no_cassette} (${r.mode} mode, ${method.trim_space().to_upper()} ${url}, key ${short_key})')
}

// store records `resp` in memory and writes its cassette to disk.
// Recording is only permitted in `.record` mode and only for allowlisted URLs;
// strict mode must never persist synthetic or fabricated responses.
// Sensitive response headers are redacted on disk. Response bodies are not
// redacted and may contain prompt-derived content; review before sharing.
pub fn (mut r Replay) store(method string, url string, body string, resp Response) ! {
	r.check_endpoint(url)!
	if r.mode == .strict {
		return error('httpreplay: cannot store cassettes in strict mode')
	}
	if r.mode != .record {
		return error('httpreplay: recording requires .record mode')
	}
	entry := Cassette{
		key:      request_key(method, url, body)
		method:   method.trim_space().to_upper()
		url:      url
		response: resp
	}
	r.write_cassette(entry)!
	r.entries[entry.key] = entry
}

// save writes all in-memory cassettes to disk, redacting sensitive headers.
// Response bodies are not redacted and should be reviewed before sharing.
pub fn (r Replay) save() ! {
	os.mkdir_all(r.dir)!
	for entry in r.entries.values() {
		r.write_cassette(entry)!
	}
}

// set_allowed_endpoints restricts requests to URLs matching at least one of
// `prefixes`. An empty list (the default) allows all endpoints.
pub fn (mut r Replay) set_allowed_endpoints(prefixes []string) {
	r.allowed_endpoints = prefixes
}

// is_miss reports whether `err` was returned by lookup for a missing cassette.
pub fn is_miss(err IError) bool {
	return err.msg().starts_with(err_no_cassette)
}

// check_endpoint validates `url` against the allowlist when one is configured.
// An empty allowlist permits all endpoints.
pub fn (r Replay) check_endpoint(url string) ! {
	if r.allowed_endpoints.len == 0 {
		return
	}
	target := urllib.parse(url) or {
		return error('httpreplay: invalid URL: ${url}')
	}
	if target.scheme == '' || target.host == '' {
		return error('httpreplay: URL must include scheme and host: ${url}')
	}
	for prefix in r.allowed_endpoints {
		if endpoint_matches(prefix, target) {
			return
		}
	}
	return error('httpreplay: endpoint not in allowlist: ${url}')
}

// request_key hashes framed method, URL, and canonical body fields.
fn request_key(method string, url string, body string) string {
	canonical_method := method.trim_space().to_upper()
	canonical_body := body.replace('\r\n', '\n').trim_space()
	canonical := '${canonical_method.len}:${canonical_method}\n' + '${url.len}:${url}\n' + '${canonical_body.len}:${canonical_body}'
	return sha256.hexhash(canonical)
}

// The filename and embedded key use the same lowercase hexadecimal format.
fn valid_cassette_key(key string) bool {
	if key.len != 64 {
		return false
	}
	for c in key {
		if !(c >= `0` && c <= `9`) && !(c >= `a` && c <= `f`) {
			return false
		}
	}
	return true
}

// size_limit returns the effective per-cassette byte ceiling.
fn (r Replay) size_limit() int {
	if r.max_entry_bytes > 0 && r.max_entry_bytes < max_cassette_bytes {
		return r.max_entry_bytes
	}
	return max_cassette_bytes
}

// encode_cassette serializes one cassette with sensitive headers redacted,
// rejecting it before any content is written if it exceeds the size ceiling.
fn (r Replay) encode_cassette(entry Cassette) !string {
	on_disk := Cassette{
		key:      entry.key
		method:   entry.method
		url:      entry.url
		response: redact_response(entry.response)
	}
	data := json2.encode(on_disk)
	limit := r.size_limit()
	if data.len > limit {
		return error('httpreplay: cassette exceeds size limit (${data.len} > ${limit} bytes)')
	}
	return data
}

// write_cassette persists a single cassette with sensitive response headers redacted.
fn (r Replay) write_cassette(entry Cassette) ! {
	data := r.encode_cassette(entry)!
	os.write_file(os.join_path(r.dir, '${entry.key}.json'), data)!
}

// redact_response returns a copy of `resp` with sensitive headers masked.
fn redact_response(resp Response) Response {
	mut headers := map[string]string{}
	for key, value in resp.headers {
		if is_sensitive_header(key) {
			headers[key] = redacted_marker
		} else {
			headers[key] = value
		}
	}
	return Response{
		status:  resp.status
		headers: headers
		body:    resp.body
	}
}

// is_sensitive_header reports whether a response header must be redacted on disk.
fn is_sensitive_header(name string) bool {
	return name.to_lower() in [
		'authorization',
		'proxy-authorization',
		'x-api-key',
		'cookie',
		'set-cookie',
	]
}
