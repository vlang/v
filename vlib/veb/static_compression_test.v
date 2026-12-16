module veb

import compress.gzip
import compress.zstd
import net.http
import os

fn test_static_compression_with_unavailable_cache_directory() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_cache_unavailable_${os.getpid()}')
	os.mkdir_all(root)!
	previous_cache_home := os.getenv_opt('XDG_CACHE_HOME')
	defer {
		if value := previous_cache_home {
			os.setenv('XDG_CACHE_HOME', value, true)
		} else {
			os.unsetenv('XDG_CACHE_HOME')
		}
		os.rmdir_all(root) or {}
	}
	// A regular file blocks directory creation, including when tests run as root.
	blocked := os.join_path(root, 'blocked')
	os.write_file(blocked, 'not a directory')!
	os.setenv('XDG_CACHE_HOME', os.join_path(blocked, 'cache'), true)
	path := os.join_path(root, 'content.txt')
	body := 'serve this response without a disk cache '.repeat(100)
	os.write_file(path, body)!
	for encoding in ['gzip', 'zstd'] {
		for method in [http.Method.get, .head] {
			mut ctx := Context{
				enable_static_compression:   true
				static_compression_max_size: body.len + 1
			}
			ctx.req.method = method
			ctx.req.header.set(.accept_encoding, encoding)
			ctx.send_file('text/plain', path)
			assert ctx.res.status_code == 200
			assert (ctx.res.header.get(.content_encoding) or { '' }) == encoding
			assert (ctx.res.header.get(.vary) or { '' }) == 'Accept-Encoding'
			assert ctx.already_compressed
			assert ctx.return_type == .normal
			assert (ctx.res.header.get(.content_length) or { '' }).int() > 0
			if method == .head {
				assert ctx.res.body == ''
			} else {
				decoded := if encoding == 'gzip' {
					gzip.decompress(ctx.res.body.bytes())!
				} else {
					zstd.decompress(ctx.res.body.bytes())!
				}
				assert decoded.bytestr() == body
				assert (ctx.res.header.get(.content_length) or { '' }) == ctx.res.body.len.str()
			}
		}
	}
	assert !os.exists(os.join_path(blocked, 'cache'))
}

fn test_static_sidecars_obey_encoding_offers_and_refusals() {
	root := os.join_path(os.vtmp_dir(), 'veb_encoding_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'content.txt')
	body := 'static content '.repeat(100)
	os.write_file(path, body)!
	os.write_file('${path}.gz', gzip.compress(body.bytes())!.bytestr())!
	os.write_file('${path}.zst', zstd.compress(body.bytes())!.bytestr())!
	offers := {
		'':                          ''
		'gzip;q=0':                  ''
		'gzip;\tq=0':                ''
		'gzip;q=0, zstd;q=0':        ''
		'*;q=0':                     ''
		'GZIP':                      'gzip'
		'ZSTD':                      'zstd'
		'*':                         'zstd'
		'gzip;q=0, *;q=1':           'zstd'
		'zstd;q=0, gzip;q=1':        'gzip'
		'*;q=1, zstd;q=0, gzip;q=0': ''
	}
	for offer, expected in offers {
		mut ctx := Context{
			enable_static_compression:   true
			static_compression_max_size: 0
		}
		ctx.req.header.set(.accept_encoding, offer)
		ctx.send_file('text/plain', path)
		assert (ctx.res.header.get(.content_encoding) or { '' }) == expected, offer
		ext := match expected {
			'gzip' { '.gz' }
			'zstd' { '.zst' }
			else { '' }
		}
		assert ctx.return_type == .file
		assert ctx.return_file == '${path}${ext}', offer
		assert ctx.already_compressed == (expected != '')
	}
	for refusal in ['gzip;q=0, zstd;q=0', 'gzip;\tq=0, zstd;q=0'] {
		mut ctx := Context{
			enable_static_compression:   true
			static_compression_max_size: 0
		}
		ctx.req.header.add(.accept_encoding, '*')
		ctx.req.header.add(.accept_encoding, refusal)
		ctx.send_file('text/plain', path)
		assert !ctx.res.header.contains(.content_encoding)
		assert ctx.return_type == .file
		assert ctx.return_file == path
		assert !ctx.already_compressed
	}
}

fn test_static_cache_replacement_preserves_open_readers() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_cache_atomic_${os.getpid()}')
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
	original := 'first response '.repeat(100)
	replacement := 'replacement response '.repeat(100)
	os.write_file(path, original)!
	for encoding in [ContentEncoding.gzip, .zstd] {
		mut first := Context{}
		first.serve_compressed_static('text/plain', path, original, encoding) or {
			panic('compression failed')
		}
		assert first.return_type == .file
		original_bytes := os.read_bytes(first.return_file)!
		mut reader := os.open(first.return_file)!
		defer { reader.close() }
		mut next := Context{}
		next.serve_compressed_static('text/plain', path, replacement, encoding) or {
			panic('compression failed')
		}
		// An in-flight response must retain the complete representation it opened.
		assert reader.read_bytes(original_bytes.len) == original_bytes
		compressed := if next.return_type == .file {
			os.read_bytes(next.return_file)!
		} else {
			next.res.body.bytes()
		}
		body := match encoding {
			.gzip { gzip.decompress(compressed)! }
			.zstd { zstd.decompress(compressed)! }
		}
		assert body.bytestr() == replacement
		assert (next.res.header.get(.content_length) or { '' }) == compressed.len.str()
		// Temporary files must be removed after either publication or fallback.
		assert os.ls(os.dir(first.return_file))!.all(!it.ends_with('.tmp'))
	}
}

fn test_static_cache_publishes_binary_bytes_verbatim() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_cache_binary_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'content.gz')
	data := [u8(0x00), 0x0a, 0x0d, 0x0a, 0xff]
	write_static_compression_cache(path, data)!
	assert os.read_bytes(path)! == data
}

fn source_version_response(path string, encoding string) !&Context {
	mut ctx := &Context{
		enable_static_compression:   true
		static_compression_max_size: 100_000
	}
	ctx.req.header.set(.accept_encoding, encoding)
	ctx.send_file('text/plain', path)
	assert ctx.return_type == .file
	assert (ctx.res.header.get(.content_encoding) or { '' }) == encoding
	return ctx
}

fn source_version_body(ctx &Context, encoding string) !string {
	compressed := os.read_bytes(ctx.return_file)!
	decoded := if encoding == 'gzip' {
		gzip.decompress(compressed)!
	} else {
		zstd.decompress(compressed)!
	}
	assert (ctx.res.header.get(.content_length) or { '' }) == compressed.len.str()
	return decoded.bytestr()
}

fn test_static_cache_tracks_source_mtime_and_size() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_cache_version_${os.getpid()}')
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
	for encoding in ['gzip', 'zstd'] {
		path := os.join_path(root, '${encoding}.txt')
		original := 'original '.repeat(100)
		restored := 'restored '.repeat(100)
		mtime := i64(1_700_000_000)
		os.write_file(path, original)!
		os.utime(path, mtime, mtime)!
		first := source_version_response(path, encoding)!
		assert source_version_body(first, encoding)! == original
		warm := source_version_response(path, encoding)!
		assert warm.return_file == first.return_file

		cache_base := static_compression_cache_path(path, '')
		// Restoring an older version must invalidate the newer compressed cache.
		os.write_file(path, restored)!
		os.utime(path, mtime - 100, mtime - 100)!
		// A request that read the original bytes finishes after the restore.
		mut delayed := Context{}
		coding := if encoding == 'gzip' { ContentEncoding.gzip } else { ContentEncoding.zstd }
		delayed.serve_compressed_static('text/plain', cache_base, original, coding) or {
			panic('compression failed')
		}
		assert delayed.return_type != .file || delayed.return_file == first.return_file
		rollback := source_version_response(path, encoding)!
		assert source_version_body(rollback, encoding)! == restored
		assert rollback.return_file != first.return_file

		// Size changes also invalidate the cache when the timestamp is preserved.
		resized := restored + 'additional content'
		os.write_file(path, resized)!
		os.utime(path, mtime - 100, mtime - 100)!
		larger := source_version_response(path, encoding)!
		assert source_version_body(larger, encoding)! == resized
		assert larger.return_file != rollback.return_file
	}
}
