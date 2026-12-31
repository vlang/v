module veb

import net.http

struct HostPriorityContext {
	Context
}

struct HostPriorityApp {
	Controller
}

struct HostPriorityController {
	label string
}

fn (app &HostPriorityController) index(mut ctx HostPriorityContext) Result {
	return ctx.text(app.label)
}

@['/api']
fn (app &HostPriorityController) api(mut ctx HostPriorityContext) Result {
	return ctx.text(app.label)
}

fn test_matching_host_controller_precedes_longer_general_mount() {
	mut app := &HostPriorityApp{}
	mut general := &HostPriorityController{ label: 'general' }
	mut root := &HostPriorityController{ label: 'host root' }
	mut nested := &HostPriorityController{ label: 'host nested' }
	app.register_controller[HostPriorityController, HostPriorityContext]('/api', mut general)!
	app.register_host_controller[HostPriorityController, HostPriorityContext]('example.com', '/', mut root)!
	app.register_host_controller[HostPriorityController, HostPriorityContext]('example.com', '/api/sub', mut nested)!
	for target, expected in {
		'example.com/api':     'host root'
		'example.com/api/sub': 'host nested'
		'other.test/api':      'general'
	} {
		ctx := render_request[HostPriorityApp, HostPriorityContext](mut app, http.Request{
			url:    '/' + target.all_after('/')
			method: .get
			header: http.new_header(key: .host, value: target.all_before('/'))
		})!
		assert ctx.res.body == expected, target
	}
}
