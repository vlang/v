module veb

import compress.gzip
import net
import net.http
import os

fn context_helpers_new_ctx() Context {
	return Context{
		req: http.Request{
			header: http.new_header()
		}
		res: http.Response{
			header: http.new_header()
		}
	}
}

fn test_mark_and_drop_response_headers_with_repeated_and_explicit_values() {
	mut ctx := context_helpers_new_ctx()
	ctx.res.header.add(.vary, 'Origin')
	ctx.res.header.add(.vary, 'Accept-Encoding')
	ctx.res.header.set(.content_type, 'text/plain')
	ctx.mark_response_headers()
	assert ctx.middleware_header_snapshot.taken
	assert ctx.res.header.values(.vary) == ['Origin', 'Accept-Encoding']
	assert ctx.res.header.values(.content_type) == ['text/plain']
	// The after-middleware adds an explicit value beside the marked handler values.
	ctx.res.header.add(.vary, 'X-Explicit')
	ctx.res.header.set(.content_type, 'application/example')
	ctx.drop_marked_response_headers()
	assert ctx.res.header.values(.vary) == ['X-Explicit']
	assert ctx.res.header.values(.content_type) == ['application/example']
	assert !ctx.middleware_header_snapshot.taken
}

fn test_encoded_static_response_keeps_existing_vary_fields() {
	mut ctx := context_helpers_new_ctx()
	ctx.req.method = .get
	ctx.res.header.set(.vary, 'Origin, Access-Control-Request-Headers')
	ctx.send_fs_encoded('text/plain', [u8(1)], 'gzip')
	assert ctx.res.header.values(.vary) == ['Origin, Access-Control-Request-Headers', 'Accept-Encoding']

	mut star := context_helpers_new_ctx()
	star.req.method = .head
	star.res.header.set(.vary, '*')
	star.send_fs_encoded('text/plain', [u8(1)], 'gzip')
	assert star.res.header.values(.vary) == ['*']
}

fn test_context_file_matches_extensions_case_insensitively() ! {
	for ext in ['.CSS', '.CsS'] {
		path := os.join_path(os.vtmp_dir(), 'veb_style_${os.getpid()}${ext}')
		os.write_file(path, 'body { color: red; }')!
		defer {
			os.rm(path) or {}
		}
		mut ctx := context_helpers_new_ctx()
		ctx.file(path)
		assert ctx.res.header.get(.content_type) or { '' } == 'text/css'
		assert ctx.return_file == path

		mut empty_mimes := map[string]string{}
		mut referenced := context_helpers_new_ctx()
		referenced.custom_mime_types_ref = &empty_mimes
		referenced.file(path)
		assert referenced.res.header.get(.content_type) or { '' } == 'text/css'
	}
}

fn test_context_file_prefers_exact_then_lowercase_custom_mime_types() ! {
	path := os.join_path(os.vtmp_dir(), 'veb_custom_${os.getpid()}.CSS')
	os.write_file(path, 'body {}')!
	defer {
		os.rm(path) or {}
	}
	mut ctx := context_helpers_new_ctx()
	ctx.custom_mime_types['.css'] = 'text/x-custom'
	ctx.file(path)
	assert ctx.res.header.get(.content_type) or { '' } == 'text/x-custom'

	mut referenced_mimes := {
		'.css': 'text/x-referenced'
	}
	mut referenced := context_helpers_new_ctx()
	referenced.custom_mime_types_ref = &referenced_mimes
	referenced.file(path)
	assert referenced.res.header.get(.content_type) or { '' } == 'text/x-referenced'

	mut exact := context_helpers_new_ctx()
	exact.custom_mime_types['.css'] = 'text/x-custom'
	exact.custom_mime_types['.CSS'] = 'text/x-exact'
	exact.file(path)
	assert exact.res.header.get(.content_type) or { '' } == 'text/x-exact'
}

fn test_context_file_uses_referenced_custom_mime_types() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_context_mime_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	ref_path := os.join_path(root, 'ref.bar')
	os.write_file(ref_path, 'reference')!
	mut referenced_mimes := {
		'.bar': 'application/x-bar'
	}
	mut referenced := context_helpers_new_ctx()
	referenced.custom_mime_types_ref = &referenced_mimes
	referenced.file(ref_path)
	assert (referenced.res.header.get(.content_type) or { '' }) == 'application/x-bar'
	assert referenced.return_file == ref_path
}

fn test_send_file_reports_missing_file() {
	missing := os.join_path(os.vtmp_dir(), 'veb_context_missing_${os.getpid()}.txt')
	os.rm(missing) or {}
	mut ctx := context_helpers_new_ctx()
	ctx.req.method = .get
	ctx.send_file('text/plain', missing)
	assert ctx.res.status_code == int(http.Status.not_found)
	assert ctx.res.body == 'resource does not exist'
	assert (ctx.res.header.get(.content_type) or { '' }) == 'text/plain'
}

fn test_stale_precompressed_sidecar_falls_back_to_identity() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_context_stale_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'content.txt')
	body := 'stale sidecar body '.repeat(50)
	os.write_file(path, body)!
	sidecar := path + '.gz'
	os.write_file(sidecar, gzip.compress(body.bytes())!.bytestr())!
	os.utime(path, 1_700_000_100, 1_700_000_100)!
	os.utime(sidecar, 1_700_000_000, 1_700_000_000)!
	mut ctx := context_helpers_new_ctx()
	ctx.req.method = .get
	ctx.enable_static_compression = true
	ctx.static_compression_max_size = 0
	ctx.req.header.set(.accept_encoding, 'gzip')
	ctx.send_file('text/plain', path)
	assert !ctx.res.header.contains(.content_encoding)
	assert ctx.return_type == .file
	assert ctx.return_file == path
	assert !ctx.already_compressed
}

fn test_static_compression_mime_filter_and_cache_path_sanitizing() {
	mut ctx := context_helpers_new_ctx()
	ctx.static_compression_mime_types = ['text/plain', 'application/json']
	assert ctx.should_use_static_compression_for_mime('Text/Plain; charset=utf-8')
	assert ctx.should_use_static_compression_for_mime('application/json')
	assert !ctx.should_use_static_compression_for_mime('image/png')
	assert !ctx.should_use_static_compression_for_mime(' ; charset=utf-8')
	assert sanitize_cache_path_component('   ') == 'unknown'
	assert sanitize_cache_path_component(' a/b:c ') == 'a_b_c'
	missing := os.join_path(os.vtmp_dir(), 'veb_context_missing_source_${os.getpid()}')
	os.rm(missing) or {}
	assert static_compression_cache_path(missing, '') == ''
}

fn test_compressed_static_write_failure_falls_back_to_memory() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_context_cache_dir_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	previous_cache_home := os.getenv_opt('XDG_CACHE_HOME')
	os.setenv('XDG_CACHE_HOME', os.join_path(root, 'cache'), true)
	defer {
		if value := previous_cache_home {
			os.setenv('XDG_CACHE_HOME', value, true)
		} else {
			os.unsetenv('XDG_CACHE_HOME')
		}
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'content.txt')
	body := 'cache directory fallback '.repeat(50)
	os.write_file(path, body)!
	cache_base := static_compression_cache_path(path, '')
	assert cache_base != ''
	os.mkdir_all(cache_base + '.gz')!
	mut ctx := context_helpers_new_ctx()
	ctx.req.method = .get
	ctx.serve_compressed_static('text/plain', cache_base, body, .gzip) or {
		panic('compression failed')
	}
	assert ctx.res.status_code == int(http.Status.ok)
	assert (ctx.res.header.get(.content_encoding) or { '' }) == 'gzip'
	assert (ctx.res.header.get(.vary) or { '' }) == 'Accept-Encoding'
	assert ctx.already_compressed
	assert ctx.return_type == .normal
	assert (ctx.res.header.get(.content_length) or { '' }) == ctx.res.body.len.str()
	decoded := gzip.decompress(ctx.res.body.bytes())!
	assert decoded.bytestr() == body
}

fn test_client_fd_ip_supports_ipv6_loopback() ! {
	// Only a host without IPv6 may skip this test.
	mut listener := net.listen_tcp(.ip6, '[::1]:0') or { return }
	defer {
		listener.close() or {}
	}
	address := listener.addr()!
	mut client := net.dial_tcp(address.str())!
	defer {
		client.close() or {}
	}
	mut accepted := listener.accept()!
	defer {
		accepted.close() or {}
	}
	assert peer_ip_from_socket_handle(accepted.handle) == '::1'
	mut ctx := context_helpers_new_ctx()
	ctx.client_fd = accepted.handle
	assert ctx.ip() == '::1'
}
