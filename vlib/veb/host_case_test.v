module veb

import net.http
import os

struct HostCaseContext {
	Context
}

struct HostCaseApp {}

@['/'; get; host: 'example.com']
fn (app &HostCaseApp) home(mut ctx HostCaseContext) Result {
	return ctx.text('home')
}

@['/path/:segment'; get; host: 'Example.COM']
fn (app &HostCaseApp) cased_route(mut ctx HostCaseContext, segment string) Result {
	return ctx.text('segment:${segment}')
}

fn host_case_request(host_header string, url string) &Context {
	mut app := HostCaseApp{}
	return render_request[HostCaseApp, HostCaseContext](mut app, http.Request{
		method: .get
		url:    url
		header: http.new_header(key: .host, value: host_header)
	}) or { panic(err) }
}

fn test_host_route_matches_mixed_case_host_header() {
	ctx := host_case_request('Example.com', '/')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'home'
}

fn test_host_route_matches_host_header_with_port() {
	ctx := host_case_request('EXAMPLE.COM:8080', '/')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'home'
}

fn test_host_route_matches_when_registered_host_differs_in_case() {
	ctx := host_case_request('example.com', '/path/foo')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'segment:foo'
}

struct HostCaseControllerContext {
	Context
}

struct HostCaseControllerApp {
	Controller
}

struct HostCaseController {
	label string
}

@['/']
fn (app &HostCaseController) index(mut ctx HostCaseControllerContext) Result {
	return ctx.text(app.label)
}

fn test_host_controller_matches_mixed_case_registered_and_request_hosts() {
	mut app := &HostCaseControllerApp{}
	mut ctrl := &HostCaseController{ label: 'mounted' }
	app.register_host_controller[HostCaseController, HostCaseControllerContext]('Example.COM', '/', mut ctrl)!
	for host_header in ['example.com', 'EXAMPLE.com', 'Example.Com'] {
		ctx := render_request[HostCaseControllerApp, HostCaseControllerContext](mut app, http.Request{
			method: .get
			url:    '/'
			header: http.new_header(key: .host, value: host_header)
		}) or { panic(err) }
		assert ctx.res.body == 'mounted', host_header
	}
}

struct HostCaseStaticContext {
	Context
}

@[heap]
struct HostCaseStaticApp {
	StaticHandler
}

fn test_host_static_file_matches_mixed_case_registered_and_request_hosts() ! {
	root := os.join_path(os.vtmp_dir(), 'veb_host_case_${os.getpid()}')
	os.mkdir_all(root) or { return error(err.msg()) }
	file_path := os.join_path(root, 'app.txt')
	os.write_file(file_path, 'static')!
	defer {
		os.rm(file_path) or {}
		os.rmdir(root) or {}
	}
	mut app := &HostCaseStaticApp{}
	app.host_serve_static('Example.COM', '/app.txt', file_path)!
	for host_header in ['example.com', 'EXAMPLE.COM:443'] {
		ctx := render_request[HostCaseStaticApp, HostCaseStaticContext](mut app, http.Request{
			method: .get
			url:    '/app.txt'
			header: http.new_header(key: .host, value: host_header)
		}) or { return error(err.msg()) }
		assert ctx.return_type == .file, host_header
	}
}
