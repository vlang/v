module veb

import metrics
import net.http

struct HttpMetricsExtra {
pub mut:
	extra string
}

struct HttpMetricsContext {
	Context
	HttpMetricsExtra
}

struct HttpMetricsApp {
	Middleware[HttpMetricsContext]
	registry &metrics.Registry
}

@['/items/:id'; get]
fn (app &HttpMetricsApp) item(mut ctx HttpMetricsContext, id string) Result {
	return ctx.text('item ${id}')
}

@['/only-get'; get]
fn (app &HttpMetricsApp) only_get(mut ctx HttpMetricsContext) Result {
	return ctx.text('only get')
}

@['/metrics'; get]
fn (app &HttpMetricsApp) metrics_page(mut ctx HttpMetricsContext) Result {
	return ctx.prometheus(app.registry)
}

fn test_http_metrics_records_counter_and_duration_with_route_pattern() {
	mut registry := metrics.new_registry()
	m := http_metrics[HttpMetricsContext](mut registry)
	mut app := &HttpMetricsApp{
		registry: registry
	}
	app.use(m.start())
	app.use(m.finish())

	ctx := render_request[HttpMetricsApp, HttpMetricsContext](mut app, http.Request{
		method: .get
		url:    '/items/42'
	}) or { panic(err) }
	assert ctx.res.status_code == 200

	labels := {
		'method': 'GET'
		'route':  '/items/:id'
		'status': '200'
	}
	assert m.counter.get(labels) == 1.0
	assert m.duration.count(labels) == 1
	assert m.duration.sum(labels) >= 0.0
	exposition := registry.to_prometheus()
	assert exposition.contains('# TYPE veb_http_requests_total counter')
	assert exposition.contains('veb_http_requests_total{method="GET",route="/items/:id",status="200"} 1')
	assert exposition.contains('# TYPE veb_http_request_duration_seconds histogram')
	assert exposition.contains('veb_http_request_duration_seconds_bucket{method="GET",route="/items/:id",status="200",le="0.005"}')
}

fn test_http_metrics_options_customize_namespace_and_buckets() {
	mut registry := metrics.new_registry()
	m := http_metrics[HttpMetricsContext](mut registry, namespace: 'demo_http', duration_buckets: [
		0.01,
		0.5,
	])
	mut app := &HttpMetricsApp{
		registry: registry
	}
	app.use(m.start())
	app.use(m.finish())

	render_request[HttpMetricsApp, HttpMetricsContext](mut app, http.Request{
		method: .get
		url:    '/items/7'
	}) or { panic(err) }

	ctx := render_request[HttpMetricsApp, HttpMetricsContext](mut app, http.Request{
		method: .get
		url:    '/metrics'
	}) or { panic(err) }
	assert ctx.res.status_code == 200
	assert ctx.res.header.get(.content_type) or { '' } == 'text/plain; version=0.0.4; charset=utf-8'
	assert ctx.res.body.contains('# TYPE demo_http_requests_total counter')
	assert ctx.res.body.contains('demo_http_requests_total{method="GET",route="/items/:id",status="200"} 1')
	assert ctx.res.body.contains('demo_http_request_duration_seconds_bucket{method="GET",route="/items/:id",status="200",le="0.01"}')
	assert ctx.res.body.contains('demo_http_request_duration_seconds_bucket{method="GET",route="/items/:id",status="200",le="0.5"}')
	assert ctx.res.body.contains('demo_http_request_duration_seconds_bucket{method="GET",route="/items/:id",status="200",le="+Inf"}')
	assert ctx.res.body.contains('demo_http_request_duration_seconds_count{method="GET",route="/items/:id",status="200"} 1')
}

fn test_http_metrics_without_start_counts_requests_but_skips_latency() {
	mut registry := metrics.new_registry()
	m := http_metrics[HttpMetricsContext](mut registry)
	mut app := &HttpMetricsApp{
		registry: registry
	}
	app.use(m.finish())

	ctx := render_request[HttpMetricsApp, HttpMetricsContext](mut app, http.Request{
		method: .get
		url:    '/items/42'
	}) or { panic(err) }
	assert ctx.res.status_code == 200

	labels := {
		'method': 'GET'
		'route':  '/items/:id'
		'status': '200'
	}
	assert m.counter.get(labels) == 1.0
	assert m.duration.count(labels) == 0
	assert m.duration.sum(labels) == 0.0
}

fn test_http_metrics_method_not_allowed_uses_matching_route_pattern() {
	mut registry := metrics.new_registry()
	m := http_metrics[HttpMetricsContext](mut registry)
	mut app := &HttpMetricsApp{
		registry: registry
	}
	app.use(m.start())
	app.use(m.finish())

	ctx := render_request[HttpMetricsApp, HttpMetricsContext](mut app, http.Request{
		method: .post
		url:    '/only-get'
	}) or { panic(err) }
	assert ctx.res.status_code == 405

	labels := {
		'method': 'POST'
		'route':  '/only-get'
		'status': '405'
	}
	assert m.counter.get(labels) == 1.0
	assert m.duration.count(labels) == 1
}

fn test_http_metrics_and_access_log_work_with_extra_embedded_context() {
	mut registry := metrics.new_registry()
	m := http_metrics[HttpMetricsContext](mut registry)
	log := AccessLog[HttpMetricsContext]{
		write: fn (line string) {
			assert line.contains('"method":"GET","path":"/items/42","status":200')
		}
	}
	mut app := &HttpMetricsApp{
		registry: registry
	}
	app.use(m.start())
	app.use(log.stamp())
	app.use(m.finish())
	app.use(log.finish())

	ctx := render_request[HttpMetricsApp, HttpMetricsContext](mut app, http.Request{
		method: .get
		url:    '/items/42'
	}) or { panic(err) }
	assert ctx.res.status_code == 200

	labels := {
		'method': 'GET'
		'route':  '/items/:id'
		'status': '200'
	}
	assert m.counter.get(labels) == 1.0
	assert m.duration.count(labels) == 1
}

fn test_http_metrics_unmatched_response_uses_unmatched_route() {
	mut registry := metrics.new_registry()
	m := http_metrics[HttpMetricsContext](mut registry)
	finish := m.finish()
	mut ctx := HttpMetricsContext{}
	ctx.req.method = .get
	ctx.res.status_code = 404

	assert finish.handler(mut ctx)

	labels := {
		'method': 'GET'
		'route':  'unmatched'
		'status': '404'
	}
	assert m.counter.get(labels) == 1.0
	assert m.duration.count(labels) == 0
}

// Every name the middleware reads from the embedded veb context, declared again
// by the application with another type.
struct HttpMetricsShadowContext {
	Context
mut:
	middleware_start_ns   string
	matched_route_path    int
	controller_mount_path int
	takeover_mode         int
pub mut:
	req string
	res string
}

fn (ctx &HttpMetricsShadowContext) access_log_line(x int) int {
	return x
}

struct HttpMetricsTiming {
mut:
	middleware_start_ns i64
}

struct HttpMetricsTimingContext {
	Context
	HttpMetricsTiming
}

struct HttpMetricsShadowApp {
	Middleware[HttpMetricsShadowContext]
}

@['/items/:id'; get]
fn (app &HttpMetricsShadowApp) item(mut ctx HttpMetricsShadowContext, id string) Result {
	return ctx.text('${id}:${ctx.middleware_start_ns}')
}

struct HttpMetricsTimingApp {
	Middleware[HttpMetricsTimingContext]
}

@['/items/:id'; get]
fn (app &HttpMetricsTimingApp) item(mut ctx HttpMetricsTimingContext, id string) Result {
	return ctx.text('${id}:${ctx.HttpMetricsTiming.middleware_start_ns}')
}

fn check_http_metrics_with_shadowing_context[A, X](mut app A, expected_body string) {
	mut registry := metrics.new_registry()
	m := http_metrics[X](mut registry)
	lines := chan string{cap: 1}
	log := AccessLog[X]{
		write: fn [lines] (line string) {
			lines <- line
		}
	}
	app.use(m.start())
	app.use(log.stamp())
	app.use(m.finish())
	app.use(log.finish())
	ctx := render_request[A, X](mut app, http.Request{
		method: .get
		url:    '/items/42'
	}) or { panic(err) }
	assert ctx.res.status_code == 200
	// The application's own field is left alone.
	assert ctx.res.body == expected_body
	labels := {
		'method': 'GET'
		'route':  '/items/:id'
		'status': '200'
	}
	assert m.counter.get(labels) == 1.0
	assert m.duration.count(labels) == 1
	line := <-lines
	assert line.contains('"method":"GET","path":"/items/42","status":200'), line
	assert !line.contains('"latency_ms":-1'), line
}

fn test_http_metrics_and_access_log_with_a_context_that_shadows_their_names() {
	mut shadow_app := &HttpMetricsShadowApp{}
	check_http_metrics_with_shadowing_context[HttpMetricsShadowApp, HttpMetricsShadowContext](mut shadow_app,
		'42:')
	mut timing_app := &HttpMetricsTimingApp{}
	check_http_metrics_with_shadowing_context[HttpMetricsTimingApp, HttpMetricsTimingContext](mut timing_app,
		'42:0')
}

struct HttpMetricsRootApp {
	Controller
	Middleware[HttpMetricsContext]
}

@['/:id'; get]
fn (app &HttpMetricsRootApp) show(mut ctx HttpMetricsContext, id string) Result {
	return ctx.text('root ${id}')
}

struct HttpMetricsController {
	Controller
	Middleware[HttpMetricsContext]
}

@['/']
fn (app &HttpMetricsController) index(mut ctx HttpMetricsContext) Result {
	return ctx.text('index')
}

@['/:id'; get]
fn (app &HttpMetricsController) show(mut ctx HttpMetricsContext, id string) Result {
	return ctx.text('show ${id}')
}

fn test_http_metrics_route_includes_controller_mount_paths() {
	mut registry := metrics.new_registry()
	m := http_metrics[HttpMetricsContext](mut registry)
	mut app := &HttpMetricsRootApp{}
	mut admin := &HttpMetricsController{}
	mut api := &HttpMetricsController{}
	mut users := &HttpMetricsController{}
	mut host_api := &HttpMetricsController{}
	app.use(m.start())
	app.use(m.finish())
	mut controllers := [admin, api, users, host_api]
	for mut c in controllers {
		c.use(m.start())
		c.use(m.finish())
	}
	api.register_controller[HttpMetricsController, HttpMetricsContext]('/v1/users', mut users)!
	app.register_controller[HttpMetricsController, HttpMetricsContext]('/admin', mut admin)!
	app.register_controller[HttpMetricsController, HttpMetricsContext]('/api/', mut api)!
	app.register_host_controller[HttpMetricsController, HttpMetricsContext]('a.test',
		'/admin', mut host_api)!

	for request in ['GET /1', 'GET /admin/1', 'GET /admin/2', 'GET /admin', 'GET /api/1',
		'GET /api/v1/users/1', 'GET /api/v1/users', 'POST /1', 'POST /admin/1', 'POST /api/1',
		'POST /api/v1/users/1'] {
		verb, url := request.split_once(' ') or { panic('bad request') }
		method := if verb == 'POST' { http.Method.post } else { http.Method.get }
		ctx := render_request[HttpMetricsRootApp, HttpMetricsContext](mut app, http.Request{
			method: method
			url:    url
		})!
		assert ctx.res.status_code == if method == .post { 405 } else { 200 }, request
	}
	mut host_req := http.Request{
		method: .get
		url:    '/admin/3'
	}
	host_req.header.add(.host, 'a.test')
	host_ctx := render_request[HttpMetricsRootApp, HttpMetricsContext](mut app, host_req)!
	assert host_ctx.res.status_code == 200

	samples := registry.to_prometheus().split_into_lines().filter(it.starts_with('veb_http_requests_total{'))
	mut expected := [
		'veb_http_requests_total{method="GET",route="/:id",status="200"} 1.0',
		// two requests to /admin and one to the host controller
		'veb_http_requests_total{method="GET",route="/admin/:id",status="200"} 3.0',
		'veb_http_requests_total{method="GET",route="/admin",status="200"} 1.0',
		'veb_http_requests_total{method="GET",route="/api/:id",status="200"} 1.0',
		'veb_http_requests_total{method="GET",route="/api/v1/users/:id",status="200"} 1.0',
		'veb_http_requests_total{method="GET",route="/api/v1/users",status="200"} 1.0',
		'veb_http_requests_total{method="POST",route="/:id",status="405"} 1.0',
		'veb_http_requests_total{method="POST",route="/admin/:id",status="405"} 1.0',
		'veb_http_requests_total{method="POST",route="/api/:id",status="405"} 1.0',
		'veb_http_requests_total{method="POST",route="/api/v1/users/:id",status="405"} 1.0',
	]
	expected.sort()
	assert samples.sorted() == expected
}

struct HttpMetricsUnrecordedApp {
	Middleware[HttpMetricsContext]
}

@['/manual'; get]
fn (app &HttpMetricsUnrecordedApp) manual(mut ctx HttpMetricsContext) Result {
	ctx.takeover_conn()
	return Result{}
}

@['/reusable'; get]
fn (app &HttpMetricsUnrecordedApp) reusable(mut ctx HttpMetricsContext) Result {
	ctx.takeover_conn_reusable()
	return ctx.text('written by the handler')
}

@['/silent'; get]
fn (app &HttpMetricsUnrecordedApp) silent(mut _ctx HttpMetricsContext) Result {
	return Result{}
}

@['/panics'; get]
fn (app &HttpMetricsUnrecordedApp) panics(mut _ctx HttpMetricsContext) Result {
	panic('handler failed')
}

fn test_http_metrics_skips_responses_without_a_known_status() {
	mut registry := metrics.new_registry()
	m := http_metrics[HttpMetricsContext](mut registry)
	mut app := &HttpMetricsUnrecordedApp{}
	app.use(m.start())
	app.use(m.finish())
	for url in ['/manual', '/reusable', '/silent', '/panics'] {
		render_request[HttpMetricsUnrecordedApp, HttpMetricsContext](mut app, http.Request{
			method: .get
			url:    url
		})!
	}
	assert !registry.to_prometheus().contains('route='), registry.to_prometheus()
}
