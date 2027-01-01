module veb

import metrics
import time

const default_http_duration_buckets = [0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1.0, 2.5, 5.0,
	10.0]

// HttpMetricsOptions configures the `http_metrics` middleware. `namespace` must
// be a valid metrics name prefix; invalid names panic at construction, like
// `metrics.Registry.counter`.
@[params]
pub struct HttpMetricsOptions {
pub:
	// namespace prefixes both metric names (`veb_http` by default).
	namespace string = 'veb_http'
	// duration_buckets sets the upper bounds of the latency histogram in seconds.
	// Leave it empty for Prometheus's default buckets.
	duration_buckets []f64
}

// HttpMetrics records one request count and one latency observation per
// response in a `metrics.Registry`: `${namespace}_requests_total` and
// `${namespace}_request_duration_seconds`, both labeled with `method`, `route`
// and `status`. `route` is the matched route pattern such as `/users/:id`, or
// `unmatched` for a response that did not match a route (for example a static
// file).
//
// Like `access_log`, it has a before and an after half: register `start` before
// the handler and `finish` after it. `finish` runs only for responses that reach
// after-middleware, so 404s, early responses sent by before-middleware and
// deferred responses are not recorded.
pub struct HttpMetrics[T] {
	counter  &metrics.Counter
	duration &metrics.Histogram
}

// http_metrics creates the middleware pair backed by `registry`. Register both
// halves in order:
// ```v
// m := veb.http_metrics[Context](mut registry)
// app.use(m.start())
// app.use(m.finish())
// ```
pub fn http_metrics[T](mut registry metrics.Registry, options HttpMetricsOptions) HttpMetrics[T] {
	buckets := if options.duration_buckets.len == 0 {
		default_http_duration_buckets.clone()
	} else {
		options.duration_buckets.clone()
	}
	return HttpMetrics[T]{
		counter:  registry.counter('${options.namespace}_requests_total')
		duration: registry.histogram('${options.namespace}_request_duration_seconds', buckets)
	}
}

// start returns the before-middleware half. It stamps the request arrival time
// on the context so finish can record the latency.
pub fn (m &HttpMetrics[T]) start() MiddlewareOptions[T] {
	return MiddlewareOptions[T]{
		handler: fn [T](mut ctx T) bool {
			ctx.request_start_ns = i64(time.sys_mono_now())
			return true
		}
	}
}

// finish returns the after-middleware half. It increments the request counter
// and, when start stamped the request, records the elapsed time in seconds.
pub fn (m &HttpMetrics[T]) finish() MiddlewareOptions[T] {
	counter := m.counter
	duration := m.duration
	return MiddlewareOptions[T]{
		after:   true
		handler: fn [counter, duration] [T](mut ctx T) bool {
			mut labels := map[string]string{}
			labels['method'] = ctx.req.method.str()
			labels['route'] = http_metrics_route(ctx.matched_route_path)
			labels['status'] = ctx.res.status_code.str()
			counter.add(1.0, labels)
			start := ctx.request_start_ns
			if start > 0 {
				seconds := f64(time.sys_mono_now() - start) / 1_000_000_000.0
				duration.record(seconds, labels)
			}
			return true
		}
	}
}

fn http_metrics_route(matched_route_path string) string {
	return if matched_route_path == '' { 'unmatched' } else { matched_route_path }
}

// prometheus sends the registry's samples in Prometheus text exposition format
// with the matching content type.
pub fn (mut ctx Context) prometheus(registry &metrics.Registry) Result {
	return ctx.send_response_to_client('text/plain; version=0.0.4; charset=utf-8', registry.to_prometheus())
}
