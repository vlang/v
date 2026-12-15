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
