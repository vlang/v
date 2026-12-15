module veb

import compress.gzip
import compress.zstd
import os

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
