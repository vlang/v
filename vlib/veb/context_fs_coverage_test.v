module veb

import io.fs
import net.http

struct ReadErrorFile {}

fn (mut f ReadErrorFile) read(mut _buf []u8) !int {
	return error('read failed')
}

fn (f ReadErrorFile) stat() !fs.FileInfo {
	return error('stat failed')
}

fn (mut f ReadErrorFile) close() {}

struct ReadErrorFS {}

fn (fsys ReadErrorFS) open(_name string) !fs.File {
	return fs.File(ReadErrorFile{})
}

fn fs_coverage_request(headers map[string]string, method http.Method) http.Request {
	mut all := {
		'Host': '127.0.0.1'
	}
	for key, value in headers {
		all[key] = value
	}
	return http.Request{
		method: method
		url:    '/file.txt'
		header: http.new_custom_header_from_map(all) or { panic(err) }
	}
}

fn test_send_fs_file_reports_missing_resource() {
	mem := fs.memfs()
	mut ctx := &Context{
		req: fs_coverage_request({}, .get)
	}
	ctx.send_fs_file('text/plain', mem, 'missing.txt')
	assert ctx.res.status_code == 404
	assert ctx.res.body == 'resource does not exist'
}

fn test_send_fs_file_reports_read_error() {
	mut ctx := &Context{
		req: fs_coverage_request({}, .get)
	}
	ctx.send_fs_file('text/plain', ReadErrorFS{}, 'broken.txt')
	assert ctx.res.status_code == 500
	assert ctx.res.body == 'could not read resource'
	if _ := read_fs_file_opt(ReadErrorFS{}, 'optional.zst') {
		assert false, 'read errors in optional sibling files must return none'
	}
}

fn test_send_fs_file_covers_encoded_and_precondition_branches() ! {
	mut mem := fs.memfs()
	mem.write_file('file.txt', 'hello'.bytes())!
	mem.write_file('file.txt.zst', 'fake-zstd'.bytes())!

	mut compressed := &Context{
		req:                fs_coverage_request({
			'Accept-Encoding': 'zstd'
		}, .get)
		enable_static_zstd: true
	}
	compressed.send_fs_file('text/plain', mem, 'file.txt')
	assert compressed.res.status_code == 200
	assert compressed.res.header.get(.content_encoding) or { '' } == 'zstd'
	assert compressed.res.body == 'fake-zstd'

	mut head := &Context{
		req:                fs_coverage_request({
			'Accept-Encoding': 'zstd'
		}, .head)
		enable_static_zstd: true
	}
	head.send_fs_file('text/plain', mem, 'file.txt')
	assert head.res.status_code == 200
	assert head.res.body == ''
	assert head.res.header.get(.content_length) or { '' } == 'fake-zstd'.len.str()

	mut encoded_not_modified := &Context{
		req:                fs_coverage_request({
			'Accept-Encoding': 'zstd'
			'If-None-Match':   '*'
		}, .get)
		enable_static_zstd: true
	}
	encoded_not_modified.send_fs_file('text/plain', mem, 'file.txt')
	assert encoded_not_modified.res.status_code == 304
	assert encoded_not_modified.res.body == ''

	mut identity_not_modified := &Context{
		req: fs_coverage_request({
			'If-None-Match': '*'
		}, .get)
	}
	identity_not_modified.send_fs_file('text/plain', mem, 'file.txt')
	assert identity_not_modified.res.status_code == 304
	assert identity_not_modified.res.body == ''
}
