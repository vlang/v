module veb

import net.http
import os

struct TableDispatchContext {
	Context
mut:
	events []string
}

fn (mut ctx TableDispatchContext) before_request() {
	ctx.events << 'before'
}

struct TableDispatchApp {
	Controller
}

fn (app &TableDispatchApp) index(mut ctx TableDispatchContext) Result {
	return ctx.text('root:${ctx.events.join(',')}')
}

@[heap]
struct TableDispatchFirst {
	Middleware[TableDispatchContext]
mut:
	calls int
}

@['/item/:id/:enabled'; get]
fn (mut app TableDispatchFirst) item(mut ctx TableDispatchContext, id int, enabled bool) Result {
	app.calls += id
	return ctx.text('first:${id}:${enabled}:${ctx.events.join(',')}')
}

@['/install-after'; get]
fn (mut app TableDispatchFirst) install_after(mut ctx TableDispatchContext) Result {
	app.use(
		after:   true
		handler: fn (mut ctx TableDispatchContext) bool {
			ctx.res.body += ':installed-after'
			return true
		}
	)
	return ctx.text('installed')
}

@[heap]
struct TableDispatchSecond {
mut:
	calls int
}

@['/item/:name'; get]
fn (mut app TableDispatchSecond) item(mut ctx TableDispatchContext, name string) !Result {
	app.calls++
	if name == 'fail' {
		return error('second failed')
	}
	return ctx.text('second:${name}:${ctx.events.join(',')}')
}

fn table_dispatch_request(mut app TableDispatchApp, url string) &Context {
	return render_request[TableDispatchApp, TableDispatchContext](mut app, http.Request{
		method: .get
		url:    url
	}) or { panic(err) }
}

fn test_table_dispatch_keeps_receiver_context_and_parameter_types() {
	mut app := TableDispatchApp{}
	mut first := &TableDispatchFirst{}
	first.use(
		handler: fn (mut ctx TableDispatchContext) bool {
			ctx.events << 'global'
			return true
		}
	)
	first.route_use('/item/:id/:enabled',
		handler: fn (mut ctx TableDispatchContext) bool {
			ctx.events << 'route'
			return true
		}
	)
	mut second := &TableDispatchSecond{}
	app.register_controller[TableDispatchFirst, TableDispatchContext]('/first', mut first) or {
		panic(err)
	}
	app.register_controller[TableDispatchSecond, TableDispatchContext]('/second', mut second) or {
		panic(err)
	}
	assert table_dispatch_request(mut app, '/').res.body == 'root:before'
	assert table_dispatch_request(mut app, '/first/item/7/true').res.body == 'first:7:true:before,global,route'
	assert table_dispatch_request(mut app, '/second/item/hello').res.body == 'second:hello:before'
	failed := table_dispatch_request(mut app, '/second/item/fail')
	assert failed.res.status_code == 500
	assert failed.res.body.contains('second failed')
	assert table_dispatch_request(mut app, '/first/item/3/false').res.body == 'first:3:false:before,global,route'
	assert first.calls == 10
	assert second.calls == 2
}

fn test_table_dispatch_reads_after_middleware_after_the_handler() {
	mut app := TableDispatchFirst{}
	ctx := render_request[TableDispatchFirst, TableDispatchContext](mut app, http.Request{
		method: .get
		url:    '/install-after'
	}) or { panic(err) }
	assert ctx.res.body == 'installed:installed-after'
}

fn test_table_dispatch_emits_one_dispatcher_for_a_shared_context() {
	dir := os.join_path(os.vtmp_dir(), 'veb_table_dispatch_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	output := os.join_path(dir, 'dispatch.c')
	result := os.exec([@VEXE, '-nocache', '-o', output, @FILE])
	assert result.exit_code == 0, result.output
	generated := os.read_file(output) or { panic(err) }
	definitions := generated.split_into_lines().filter(it.starts_with('void veb__dispatch_route_T_')
		&& it.ends_with(' {'))
	assert definitions.len == 1, definitions.join('\n')
	static_definitions := generated.split_into_lines().filter(it.starts_with('bool veb__serve_if_static_T_')
		&& it.ends_with(' {'))
	assert static_definitions.len == 0, static_definitions.join('\n')
}

// cov_static_tree builds a throwaway directory holding files with known
// extensions plus one with none, so the MIME-type guard in host_serve_static
// can be exercised without a fixture inside the repo.
fn cov_static_tree() string {
	root := os.join_path(os.vtmp_dir(), 'vcov_veb_static_host_${os.getpid()}')
	os.rmdir_all(root) or {}
	for sub in ['', 'sub', 'assets'] {
		os.mkdir_all(os.join_path(root, sub)) or { panic(err) }
	}
	os.write_file(os.join_path(root, 'main.css'), 'body{}') or { panic(err) }
	os.write_file(os.join_path(root, 'sub', 'deep.css'), 'deep{}') or { panic(err) }
	os.write_file(os.join_path(root, 'assets', 'app.css'), 'app{}') or { panic(err) }
	os.write_file(os.join_path(root, 'plain'), 'plain') or { panic(err) }
	return root
}

fn test_host_serve_static_records_the_host_for_the_url() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	mut sh := StaticHandler{}
	sh.host_serve_static('cov.example', '/x/main.css', os.join_path(root, 'main.css')) or {
		assert false, err.msg()
		return
	}
	assert sh.static_files['/x/main.css'] == os.join_path(root, 'main.css')
	assert sh.static_hosts['/x/main.css'] == 'cov.example'
	assert sh.static_prefixes == ['/x/']
}

fn test_host_serve_static_rejects_an_extension_less_file() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	mut sh := StaticHandler{}
	mut rejected := false
	sh.host_serve_static('cov.example', '/x/plain', os.join_path(root, 'plain')) or {
		rejected = true
		assert err.msg() == 'unknown MIME type for file extension "". You can register your MIME type in `app.static_mime_types`'
	}
	assert rejected, 'an extension-less file must be rejected'
	assert sh.static_files.len == 0
	assert sh.static_hosts.len == 0
}

fn test_host_serve_static_accepts_a_registered_custom_mime_type() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	custom := os.join_path(root, 'sub', 'thing.custom')
	os.write_file(custom, 'x') or { panic(err) }
	mut sh := StaticHandler{}
	sh.static_mime_types['.custom'] = mime_types['.txt']
	sh.host_serve_static('', '/t/thing.custom', custom) or { assert false, err.msg() }
	assert sh.static_files['/t/thing.custom'] == custom
	assert sh.static_hosts['/t/thing.custom'] == ''
}

fn test_serve_static_registers_an_empty_host() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	mut sh := StaticHandler{}
	sh.serve_static('/plain.css', os.join_path(root, 'main.css')) or { assert false, err.msg() }
	assert sh.static_files['/plain.css'] == os.join_path(root, 'main.css')
	assert sh.static_hosts['/plain.css'] == ''
	assert sh.static_prefixes == ['/plain.css']
}

fn test_static_prefixes_are_deduplicated() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	mut sh := StaticHandler{}
	sh.host_serve_static('', '/x/main.css', os.join_path(root, 'main.css')) or { assert false, err.msg() }
	sh.host_serve_static('', '/x/deep.css', os.join_path(root, 'sub', 'deep.css')) or {
		assert false, err.msg()
	}
	assert sh.static_prefixes == ['/x/']
	assert sh.static_files.len == 2
}

fn test_host_mount_static_folder_at_mounts_every_file_under_the_given_path() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	mut sh := StaticHandler{}
	sh.host_mount_static_folder_at('cov.example', root, '/assets') or { assert false, err.msg() }
	assert sh.static_files.len == 3
	assert sh.static_files['/assets/main.css'] == os.join_path(root, 'main.css')
	assert sh.static_files['/assets/sub/deep.css'] == os.join_path(root, 'sub', 'deep.css')
	assert sh.static_files['/assets/assets/app.css'] == os.join_path(root, 'assets', 'app.css')
	assert sh.static_hosts['/assets/main.css'] == 'cov.example'
	assert sh.static_prefixes == ['/assets/']
}

fn test_host_mount_static_folder_at_trims_a_trailing_slash_from_the_mount_path() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	mut sh := StaticHandler{}
	sh.host_mount_static_folder_at('', root, '/assets/') or { assert false, err.msg() }
	assert sh.static_files['/assets/main.css'] == os.join_path(root, 'main.css')
	assert sh.static_prefixes == ['/assets/']
}

fn test_host_mount_static_folder_at_rejects_a_mount_path_without_a_leading_slash() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	mut sh := StaticHandler{}
	sh.host_mount_static_folder_at('', root, 'assets') or {
		assert err.msg() == 'invalid mount path! The path should start with `/`'
		return
	}
	assert false, 'a mount path without a leading slash must be rejected'
}

fn test_host_mount_static_folder_at_reports_a_missing_directory() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	missing := os.join_path(root, 'nope')
	mut sh := StaticHandler{}
	sh.host_mount_static_folder_at('', missing, '/assets') or {
		assert err.msg().starts_with('directory `${missing}` does not exist')
		return
	}
	assert false, 'a missing directory must be reported'
}

// NOTE: the extension-less `plain` file is dropped by the `file.contains('.')`
// guard in scan_static_directory before any MIME type is looked up, so a root
// mount registers three of the four files it walks.
fn test_host_handle_static_mounts_at_the_root_when_root_is_requested() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	mut sh := StaticHandler{}
	sh.host_handle_static('cov.example', root, true) or { assert false, err.msg() }
	assert sh.static_files.len == 3
	assert sh.static_files['/main.css'] == os.join_path(root, 'main.css')
	assert sh.static_files['/sub/deep.css'] == os.join_path(root, 'sub', 'deep.css')
	assert sh.static_files['/assets/app.css'] == os.join_path(root, 'assets', 'app.css')
	assert sh.static_hosts['/main.css'] == 'cov.example'
	assert sh.static_hosts['/sub/deep.css'] == 'cov.example'
	assert sh.static_prefixes.len == 3
	assert '/main.css' in sh.static_prefixes
	assert '/sub/' in sh.static_prefixes
	assert '/assets/' in sh.static_prefixes
}

// The stored path is kept exactly as it was walked, so a directory given as a
// relative name registers relative file paths under it.
fn test_host_handle_static_derives_the_mount_path_from_the_directory_name() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	want_wd := os.getwd()
	os.chdir(root) or { panic(err) }
	defer {
		os.chdir(want_wd) or {}
	}
	mut sh := StaticHandler{}
	sh.host_handle_static('cov.example', 'assets', false) or { assert false, err.msg() }
	assert sh.static_files.len == 1
	assert sh.static_files['/assets/app.css'] == os.join_path('assets', 'app.css')
	assert sh.static_hosts['/assets/app.css'] == 'cov.example'
	assert sh.static_prefixes == ['/assets/']
}

fn test_host_handle_static_reports_a_missing_directory() {
	root := cov_static_tree()
	defer {
		os.rmdir_all(root) or {}
	}
	missing := os.join_path(root, 'nope')
	mut sh := StaticHandler{}
	sh.host_handle_static('', missing, true) or {
		assert err.msg().starts_with('directory `${missing}` does not exist')
		return
	}
	assert false, 'a missing directory must be reported'
}

fn test_load_files_translations() {
	os.chdir(os.dir(@FILE))!

	translations := load_tr_map()

	assert 'pt-br' in translations
	assert 'en' in translations

	assert 'msg_hello' in translations['pt-br']
	assert 'msg_hello' in translations['en']

	assert translations['pt-br']['msg_hello'] == 'Olá'
	assert translations['en']['msg_hello'] == 'Hello'
}
