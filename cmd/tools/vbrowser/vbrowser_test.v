// vtest retry: 2
module main

import net.http
import os
import time

fn new_test_root(name string) !string {
	root := os.join_path(os.temp_dir(), 'vbrowser_tool_${name}_${os.getpid()}_${time.now().unix()}')
	os.mkdir_all(root)!
	return root
}

fn serve_args_error(args []string) string {
	parse_serve_args(args) or { return err.msg() }
	return ''
}

fn test_mime_type_for() {
	assert mime_type_for('index.html') == 'text/html; charset=utf-8'
	assert mime_type_for('app.js') == 'text/javascript; charset=utf-8'
	assert mime_type_for('module.mjs') == 'text/javascript; charset=utf-8'
	assert mime_type_for('app.wasm') == 'application/wasm'
	assert mime_type_for('style.css') == 'text/css; charset=utf-8'
	assert mime_type_for('data.json') == 'application/json'
	assert mime_type_for('manifest.webmanifest') == 'application/manifest+json'
	assert mime_type_for('logo.svg') == 'image/svg+xml'
	assert mime_type_for('pixel.png') == 'image/png'
	assert mime_type_for('photo.jpg') == 'image/jpeg'
	assert mime_type_for('font.woff2') == 'font/woff2'
	assert mime_type_for('assets.data') == 'application/octet-stream'
	assert mime_type_for('APP.WASM') == 'application/wasm'
	assert mime_type_for('no_extension') == 'application/octet-stream'
	assert mime_type_for('unknown.xyz') == 'application/octet-stream'
}

fn test_percent_decode() {
	assert percent_decode('/a%20b.js') == '/a b.js'
	assert percent_decode('/%2e%2e/secret') == '/../secret'
	assert percent_decode('100%25') == '100%'
	assert percent_decode('plus+stays') == 'plus+stays'
	assert percent_decode('%zz') == '%zz'
	assert percent_decode('trailing%2') == 'trailing%2'
}

fn test_resolve_request_path() {
	root := new_test_root('resolve')!
	outside := root + '_outside'
	defer {
		os.rmdir_all(root) or {}
		os.rmdir_all(outside) or {}
	}
	os.write_file(os.join_path(root, 'index.html'), '<h1>hi</h1>')!
	os.write_file(os.join_path(root, 'app.js'), 'console.log(1)')!
	os.mkdir_all(os.join_path(root, 'sub'))!
	os.write_file(os.join_path(root, 'sub', 'index.html'), 'sub')!
	os.mkdir_all(outside)!
	os.write_file(os.join_path(outside, 'secret.txt'), 'secret')!

	assert resolve_request_path(root, '/') or { panic(err) } == os.real_path(os.join_path(root,
		'index.html'))
	assert resolve_request_path(root, '/app.js') or { panic(err) } == os.real_path(os.join_path(root,
		'app.js'))
	assert resolve_request_path(root, '/sub') or { panic(err) } == os.real_path(os.join_path(root,
		'sub', 'index.html'))
	assert resolve_request_path(root, '/sub/../app.js') or { panic(err) } == os.real_path(os.join_path(root,
		'app.js'))
	assert resolve_request_path(root, '/app.js?v=1') or { panic(err) } == os.real_path(os.join_path(root,
		'app.js'))
	assert resolve_request_path(root, '/app.js#fragment') or { panic(err) } == os.real_path(os.join_path(root,
		'app.js'))

	traversals := ['/../secret.txt', '/%2e%2e/secret.txt', '/sub/../../secret.txt', '/\\..\\secret.txt',
		'/sub/%2e%2e/%2e%2e/secret.txt']
	for traversal in traversals {
		msg := resolve_request_path(root, traversal) or { err.msg() }
		assert msg.contains('escapes the web root'), 'expected `${traversal}` to be rejected, got `${msg}`'
	}

	missing := resolve_request_path(root, '/missing.txt') or { err.msg() }
	assert missing.contains('not found')
}

fn test_parse_serve_args() {
	opts := parse_serve_args(['public']) or { panic(err) }
	assert opts.dir == 'public'
	assert opts.host == '127.0.0.1'
	assert opts.port == 3000

	opts2 := parse_serve_args(['--port', '8080', 'public', '--host=0.0.0.0']) or { panic(err) }
	assert opts2.dir == 'public'
	assert opts2.host == '0.0.0.0'
	assert opts2.port == 8080

	opts3 := parse_serve_args(['public', '--port=0']) or { panic(err) }
	assert opts3.port == 0

	assert serve_args_error([]).contains('missing <dir>')
	assert serve_args_error(['public', '--port', 'nope']).contains('invalid port')
	assert serve_args_error(['public', '--port', '70000']).contains('between 0 and 65535')
	assert serve_args_error(['public', '--bogus']).contains('unknown option')
	assert serve_args_error(['a', 'b']).contains('unexpected argument')
}

fn test_serves_files_with_coop_and_coep() {
	root := new_test_root('http')!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'index.html'), '<h1>hello</h1>')!
	os.write_file(os.join_path(root, 'app.wasm'), '\x00asm\x01\x00\x00\x00')!
	mut server := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              StaticFileHandler{
			root: root
		}
		worker_num:           1
		accept_timeout:       125 * time.millisecond
		show_startup_message: false
	}
	t := spawn server.listen_and_serve()
	defer {
		server.stop()
		t.wait()
	}
	server.wait_till_running(max_retries: 1000, retry_period_ms: 1)!
	base_url := 'http://${server.addr}'

	index := http.get('${base_url}/')!
	assert index.status_code == 200
	assert index.body == '<h1>hello</h1>'
	assert (index.header.get(.content_type) or { '' }) == 'text/html; charset=utf-8'
	assert (index.header.get(.cross_origin_opener_policy) or { '' }) == 'same-origin'
	assert (index.header.get(.cross_origin_embedder_policy) or { '' }) == 'require-corp'

	wasm := http.get('${base_url}/app.wasm')!
	assert wasm.status_code == 200
	assert (wasm.header.get(.content_type) or { '' }) == 'application/wasm'

	missing := http.get('${base_url}/missing.txt')!
	assert missing.status_code == 404
	assert (missing.header.get(.cross_origin_opener_policy) or { '' }) == 'same-origin'
	assert (missing.header.get(.cross_origin_embedder_policy) or { '' }) == 'require-corp'

	head := http.head('${base_url}/index.html')!
	assert head.status_code == 200
	assert head.body == ''
}

struct ServedPage {
	url    string
	status int
	body   string
}

// fetch_from_serve_command builds the tool, runs `serve <dir> --port 0`, and fetches the URL that
// the tool prints. It returns errors instead of asserting, because a test function that fails with
// `!` does not run its `defer` blocks, and the child process would be left running.
fn fetch_from_serve_command() !ServedPage {
	root := new_test_root('serve')!
	defer {
		os.rmdir_all(root) or {}
	}
	site := os.join_path(root, 'site')
	os.mkdir(site)!
	os.write_file(os.join_path(site, 'index.html'), 'served')!
	exe := os.join_path(root, 'vbrowser.exe')
	build := os.exec([@VEXE, '-o', exe, @DIR])
	if build.exit_code != 0 {
		return error('could not build the tool: ${build.output}')
	}
	mut p := os.new_process(exe)
	p.set_args(['serve', site, '--port', '0'])
	p.set_redirect_stdio_merged()
	p.run()
	defer {
		p.signal_kill()
		p.wait()
		p.close()
	}
	mut output := ''
	sw := time.new_stopwatch()
	// The last banner line contains `SharedArrayBuffer`.
	for !output.contains('SharedArrayBuffer') {
		if sw.elapsed() > 20 * time.second {
			return error('no banner after ${sw.elapsed()}, output: `${output}`')
		}
		is_alive := p.is_alive()
		if chunk := p.pipe_read(.stdout) {
			output += chunk
		} else if !is_alive {
			return error('the tool exited with code ${p.code}, output: `${output}`')
		} else {
			time.sleep(5 * time.millisecond)
		}
	}
	url := output.find_between(' at ', '\n').trim_space()
	response := http.get(url) or { return error('could not fetch `${url}`: ${err.msg()}') }
	return ServedPage{url, response.status_code, response.body}
}

fn test_serve_prints_the_bound_address() {
	page := fetch_from_serve_command() or {
		assert false, err.msg()
		return
	}
	assert page.url.starts_with('http://127.0.0.1:')
	assert page.url.all_after_last(':').int() > 0
	assert page.status == 200
	assert page.body == 'served'
}
