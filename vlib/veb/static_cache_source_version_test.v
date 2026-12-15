module veb

import compress.gzip
import compress.zstd
import os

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
