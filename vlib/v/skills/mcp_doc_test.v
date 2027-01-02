import json2 as json
import os
import rand

fn call_skill_tool(tool string, arguments string, dir string) !map[string]json.Any {
	mut process := os.new_process(@VEXE)
	process.set_args(['-no-prod-options', 'mcp', 'call', '--tool', tool, '--json', arguments, '--stdio',
		'--', @VEXE, '-no-prod-options', 'mcp', 'serve', '--read-only'])
	process.set_work_folder(dir)
	process.set_redirect_stdio()
	process.run()
	output := process.stdout_slurp()
	errors := process.stderr_slurp()
	process.wait()
	process.close()
	assert process.code == 0, errors
	payload := json.decode[string](output.trim_space())!
	return json.decode[map[string]json.Any](payload)!
}

fn test_mcp_doc_search_and_open() {
	page := call_skill_tool('v_doc', '{"query":"defer"}', os.getwd())!
	hit := page['matches']!.as_array()[0].as_map()
	assert hit['excerpt']!.str() != ''
	line := hit['line']!.int()
	section := call_skill_tool('v_doc', '{"line":${line}}', os.getwd())!
	assert section['text']!.str().starts_with('### Defer\n')
}

fn test_mcp_veb_route_method_order() ! {
	dir := os.join_path(os.vtmp_dir(), 'mcp_routes_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'main.v'), 'module main\nimport veb\nstruct App {}\nstruct Context {}\n' +
		"@['/login'; get; post]\nfn (app &App) login(mut ctx Context) veb.Result { return ctx.text('login') }\n")!
	response := call_skill_tool('v_veb_routes', '{"path":"main.v"}', dir)!
	routes := response['routes']!.as_array()
	assert routes.len == 2
	assert routes[0].as_map()['method']!.str() == 'get'
	assert routes[1].as_map()['method']!.str() == 'post'
	for route in routes {
		assert route.as_map()['path']!.str() == '/login'
	}
}

fn test_mcp_veb_routes_default_to_get_for_handler_methods() ! {
	dir := os.join_path(os.vtmp_dir(), 'mcp_routes_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'main.v'), "module main
import veb as web { Result }

struct App {}

struct Context { web.Context }

fn (mut ctx Context) not_found() web.Result { return ctx.text('404') }

fn (app &App) index(mut ctx Context) web.Result { return ctx.text('home') }

@['/foo']
fn (app &App) custom(mut ctx Context) !Result { return ctx.text('foo') }

@[get]
fn helper(mut ctx Context) web.Result { return ctx.text('helper') }

@[post]
fn (app &App) label() string { return 'helper' }

fn (app &App) optional() ?Result { return none }
")!
	response := call_skill_tool('v_veb_routes', '{"path":"main.v"}', dir)!
	routes := response['routes']!.as_array()
	assert routes.len == 2, routes.str()
	index := routes[0].as_map()
	assert index['method']!.str() == 'get'
	assert index['path']!.str() == '/index'
	assert index['handler']!.str() == 'App.index'
	custom := routes[1].as_map()
	assert custom['method']!.str() == 'get'
	assert custom['path']!.str() == '/foo'
	assert custom['handler']!.str() == 'App.custom'
}

fn test_mcp_verify_agent_selection() ! {
	if os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) == none { return }
	dir := os.join_path(os.vtmp_dir(), 'mcp_verify_' + rand.uuid_v4())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	input := 'sample.v'
	os.write_file(os.join_path(dir, input), 'module main\nfn successor(x int) int {return x + 1}\nfn unused_fn() {}')!
	response := call_skill_tool('v_verify', '{"path":"${input}","agent":true,"only":"successor"}', dir)!
	report := response['report']!.as_map()
	assert report['only']!.str() == 'successor'
	assert report['functions_checked']!.int() == 1
	assert report['goals']!.as_array().len > 0
}
