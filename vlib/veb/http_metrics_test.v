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
