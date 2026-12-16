// throttle_test.v - the throttle caps concurrent handlers and queues the rest.
//
// A rate limiter caps how often clients may arrive; a throttle caps how many
// may be inside at once. Without one, slow handlers park every worker thread
// on a single batch of requests. The store tests below drive explicit
// timestamps and thread rendezvous instead of sleeping through timeouts,
// except where a timeout is the behaviour under test.
module veb

import compress.gzip
import net.http
import time

struct ThrottleApp {
	Middleware[ThrottleContext]
}

struct ThrottleContext {
	Context
}

@['/work']
fn (app &ThrottleApp) work(mut ctx ThrottleContext) Result {
	return ctx.text('done')
}

@['/compressed']
fn (app &ThrottleApp) compressed(mut ctx ThrottleContext) Result {
	return ctx.text('compressible content '.repeat(100))
}

fn blocking_acquire(mut store ThrottleStore) u64 {
	return store.acquire(throttle_now_ms(), 5000)
}

fn throttle_waiter_is_queued(mut store ThrottleStore) bool {
	wait := time.new_stopwatch()
	for wait.elapsed() < 2 * time.second {
		store.mu.lock()
		waiting := store.wait
		store.mu.unlock()
		if waiting == 1 {
			return true
		}
		time.sleep(time.millisecond)
	}
	return false
}

fn throttle_render(mut app ThrottleApp, method http.Method, url string, header http.Header) &Context {
	return render_request[ThrottleApp, ThrottleContext](mut app, http.Request{
		method: method
		url:    url
		header: header
	}) or { panic(err) }
}

fn throttle_get(mut app ThrottleApp, url string) &Context {
	return throttle_render(mut app, .get, url, http.Header{})
}

// refuse_unauthorized stands in for an auth middleware: it answers 401 and
// stops the chain, so neither the handler nor any after-middleware runs.
fn refuse_unauthorized(mut ctx ThrottleContext) bool {
	if (ctx.req.header.get(.authorization) or { '' }) == '' {
		ctx.res.set_status(.unauthorized)
		ctx.text('unauthorized')
		return false
	}
	return true
}

// register_throttle builds and registers a throttle the way an app's setup
// function does: the `Throttle` is a local that is gone before the first
// request arrives, so the middleware must not point at it.
fn register_throttle(mut app ThrottleApp) {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	app.use(th.acquire())
}

// overwrite_stack reuses the stack that `register_throttle` left behind.
fn overwrite_stack() u64 {
	mut words := [64]u64{}
	for i in 0 .. words.len {
		words[i] = u64(0xdeadbeefdeadbeef)
	}
	return words[7]
}

fn test_throttle_passes_below_capacity() {
	mut store := new_throttle_store(2, 2, time.minute)
	assert store.acquire(0, 0) != 0
	assert store.acquire(0, 0) != 0
}

fn test_throttle_refuses_past_capacity_without_waiting() {
	mut store := new_throttle_store(1, 5, time.minute)
	assert store.acquire(0, 0) != 0
	// A zero wait never polls: full means refused, immediately.
	assert store.acquire(0, 0) == 0
}

fn test_a_cap_below_one_still_admits_one_request() {
	mut store := new_throttle_store(0, 0, time.minute)
	assert store.acquire(0, 0) != 0
	assert store.acquire(0, 0) == 0
}

fn test_release_frees_a_slot() {
	mut store := new_throttle_store(1, 5, time.minute)
	slot := store.acquire(0, 0)
	assert slot != 0
	assert store.acquire(0, 0) == 0
	store.release(slot)
	assert store.acquire(0, 0) != 0
}

fn test_release_of_an_unknown_slot_is_a_noop() {
	// Releasing twice, or releasing garbage, must never free another
	// request's slot: the table only deletes the exact id.
	mut store := new_throttle_store(1, 5, time.minute)
	slot := store.acquire(0, 0)
	store.release(999999)
	assert store.acquire(0, 0) == 0
	store.release(slot)
	store.release(slot)
	assert store.acquire(0, 0) != 0
}

fn test_expired_slots_are_swept() {
	mut store := new_throttle_store(1, 5, 50 * time.millisecond)
	assert store.acquire(0, 0) != 0
	assert store.acquire(0, 0) == 0
	// Past the 50ms lease the slot is gone whether or not anyone released it.
	assert store.acquire(200, 0) != 0
}

fn test_a_zero_lease_never_expires() {
	// No backlog, so the second acquire is refused at once rather than
	// waiting out a deadline on the explicit clock.
	mut store := new_throttle_store(1, 0, 0)
	assert store.acquire(0, 0) != 0
	assert store.acquire(1_000_000, 0) == 0
}

fn test_a_waiting_request_gets_a_released_slot() {
	mut store := new_throttle_store(1, 5, time.minute)
	slot := store.acquire(throttle_now_ms(), 0)
	assert slot != 0
	mut waiter_store := store
	waiter := spawn blocking_acquire(mut waiter_store)
	queued := throttle_waiter_is_queued(mut store)
	store.release(slot)
	acquired := waiter.wait()
	assert queued, 'the request never queued'
	assert acquired != 0, 'the waiting request did not get the released slot'
}

fn test_waiting_past_the_backlog_is_refused() {
	mut store := new_throttle_store(1, 1, time.minute)
	slot := store.acquire(throttle_now_ms(), 0)
	assert slot != 0
	mut waiter_store := store
	waiter := spawn blocking_acquire(mut waiter_store)
	queued := throttle_waiter_is_queued(mut store)
	// Give the second request time to queue so this exercises the backlog cap.
	wait := time.new_stopwatch()
	rejected := store.acquire(throttle_now_ms(), 2000) == 0
	elapsed := wait.elapsed()
	store.release(slot)
	acquired := waiter.wait()
	assert queued, 'the first request never filled the backlog'
	assert rejected, 'the second request was admitted over capacity'
	assert elapsed < time.second, 'the second request waited with a full backlog'
	assert acquired != 0, 'the first request did not get the released slot'
}

fn test_retry_after_is_whole_seconds() {
	assert retry_after_seconds(30_000) == 30
	assert retry_after_seconds(1500) == 2
	assert retry_after_seconds(300) == 1
	assert retry_after_seconds(0) == 1
}

fn test_throttle_middleware_passes_and_releases() {
	th := throttle[ThrottleContext](max_concurrent: 2, max_waiting: 2)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	ctx := throttle_get(mut app, '/work')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'done'
	// veb freed the slot when the request finished.
	assert th.store.slots.len == 0
}

fn test_throttle_middleware_refuses_a_full_server() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	// Occupy the only slot directly, so the render below meets a full server
	// without any threads.
	slot := th.store.acquire(throttle_now_ms(), 0)
	assert slot != 0
	ctx := throttle_get(mut app, '/work')
	assert ctx.res.status_code == int(http.Status.service_unavailable)
	assert ctx.res.body == '503 Service Unavailable'
	// Retry-After counts seconds: the default 30s wait, not 30000.
	assert (ctx.res.header.get(.retry_after) or { '' }) == '30'
	th.store.release(slot)
}

fn test_retry_after_rounds_a_short_wait_up_to_one_second() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	slot := th.store.acquire(throttle_now_ms(), 0)
	ctx := throttle_get(mut app, '/work')
	assert ctx.res.status_code == int(http.Status.service_unavailable)
	assert (ctx.res.header.get(.retry_after) or { '' }) == '1'
	th.store.release(slot)
}

fn test_a_404_frees_its_slot() {
	// No after-middleware runs for a path nothing claims, so a slot freed only
	// there would leak: one per scanner request for /wp-admin or /.env.
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	for path in ['/wp-admin', '/.env'] {
		ctx := throttle_get(mut app, path)
		assert ctx.res.status_code == int(http.Status.not_found)
		assert th.store.slots.len == 0
	}
	assert throttle_get(mut app, '/work').res.status_code == int(http.Status.ok)
}

fn test_a_request_a_later_middleware_refuses_frees_its_slot() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	app.use(handler: refuse_unauthorized)
	for _ in 0 .. 2 {
		ctx := throttle_get(mut app, '/work')
		assert ctx.res.status_code == int(http.Status.unauthorized)
		assert th.store.slots.len == 0
	}
	ctx := throttle_render(mut app, .get, '/work', http.new_header(
		key:   .authorization
		value: 'Bearer x'
	))
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'done'
}

fn test_a_request_a_route_middleware_refuses_frees_its_slot() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	app.route_use('/work', handler: refuse_unauthorized)
	for _ in 0 .. 2 {
		ctx := throttle_get(mut app, '/work')
		assert ctx.res.status_code == int(http.Status.unauthorized)
		assert th.store.slots.len == 0
	}
}

fn test_a_cors_preflight_frees_its_slot() {
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(th.acquire())
	app.use(cors[ThrottleContext](origins: ['*'], allowed_methods: [.get, .options]))
	for _ in 0 .. 2 {
		ctx := throttle_render(mut app, .options, '/work', http.new_header(
			key:   .origin
			value: 'http://example.com'
		))
		assert ctx.res.status_code == int(http.Status.ok)
		assert th.store.slots.len == 0
	}
	assert throttle_get(mut app, '/work').res.status_code == int(http.Status.ok)
}

fn test_a_compressed_response_frees_its_slot() {
	// encode_gzip returns false once it compresses, which stops the
	// after-middleware chain behind it.
	th := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(encode_gzip[ThrottleContext]())
	app.use(th.acquire())
	for _ in 0 .. 3 {
		ctx := throttle_render(mut app, .get, '/compressed', http.new_header(
			key:   .accept_encoding
			value: 'gzip'
		))
		assert ctx.res.status_code == int(http.Status.ok)
		assert (ctx.res.header.get(.content_encoding) or { '' }) == 'gzip'
		body := gzip.decompress(ctx.res.body.bytes()) or { panic(err) }
		assert body.bytestr() == 'compressible content '.repeat(100)
		assert th.store.slots.len == 0
	}
}

fn test_two_throttles_on_one_request_each_free_their_own_slot() {
	global := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	route := throttle[ThrottleContext](max_concurrent: 1, max_waiting: 0, wait_timeout: 0)
	mut app := ThrottleApp{}
	app.use(global.acquire())
	app.route_use('/work', route.acquire())
	for _ in 0 .. 3 {
		ctx := throttle_get(mut app, '/work')
		assert ctx.res.status_code == int(http.Status.ok)
		assert global.store.slots.len == 0
		assert route.store.slots.len == 0
	}
}

fn test_a_throttle_registered_in_a_helper_keeps_working() {
	mut app := ThrottleApp{}
	register_throttle(mut app)
	assert overwrite_stack() != 0
	for _ in 0 .. 3 {
		ctx := throttle_get(mut app, '/work')
		assert ctx.res.status_code == int(http.Status.ok)
		assert ctx.res.body == 'done'
	}
}

// the rate limiter passes bursts and refuses floods.
//
// A token bucket per client key refills at the configured rate up to the
// burst size. The bucket math is pure (explicit millisecond timestamps, no
// threads), and the middleware is driven through `render_request`, where every
// request shares one store on the app. Without a limit, one client can spend
// the whole server; the first test below is that client.

struct LimitApp {
	Middleware[LimitContext]
}

struct LimitContext {
	Context
}

@['/api']
fn (app &LimitApp) api(mut ctx LimitContext) Result {
	return ctx.text('data')
}

// limit_request renders one GET through an app whose limiter was registered
// once, so all renders share the same buckets.
fn limit_request(mut app LimitApp, url string) &Context {
	return render_request[LimitApp, LimitContext](mut app, http.Request{
		method: .get
		url:    url
	}) or { panic(err) }
}

fn test_a_burst_of_requests_passes() {
	mut app := LimitApp{}
	app.use(rate_limit[LimitContext](requests_per_second: 1, burst: 3))
	for _ in 0 .. 3 {
		ctx := limit_request(mut app, '/api')
		assert ctx.res.status_code == int(http.Status.ok)
		assert ctx.res.body == 'data'
	}
}

fn test_the_request_past_the_burst_is_refused_with_retry_after() {
	mut app := LimitApp{}
	app.use(rate_limit[LimitContext](requests_per_second: 1, burst: 2))
	limit_request(mut app, '/api')
	limit_request(mut app, '/api')
	// All renders here share the test second, far below one token of refill.
	ctx := limit_request(mut app, '/api')
	assert ctx.res.status_code == int(http.Status.too_many_requests)
	assert ctx.res.body == '429 Too Many Requests'
	retry_after := ctx.res.header.get_custom('Retry-After') or {
		assert false, 'a refused request must carry Retry-After'
		return
	}
	assert retry_after.int() >= 1
}

fn test_a_custom_message_reaches_the_refused_client() {
	mut app := LimitApp{}
	app.use(rate_limit[LimitContext](
		requests_per_second: 1
		burst:               1
		message:             'slow down'
	))
	limit_request(mut app, '/api')
	ctx := limit_request(mut app, '/api')
	assert ctx.res.status_code == int(http.Status.too_many_requests)
	assert ctx.res.body == 'slow down'
}

fn test_closed_capacity_uses_the_configured_response_and_retry_header() {
	mut app := LimitApp{}
	app.use(rate_limit[LimitContext](max_keys: 0, message: 'no client slots'))
	ctx := limit_request(mut app, '/api')
	assert ctx.res.status_code == int(http.Status.too_many_requests)
	assert ctx.res.body == 'no client slots'
	retry_after := ctx.res.header.get_custom('Retry-After') or {
		assert false, 'a full store must carry Retry-After'
		return
	}
	assert retry_after == '60'
}

fn test_buckets_refill_with_time() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
	}
	allowed, _ := store.allow('client', 0, options)
	assert allowed
	allowed_again, retry_after := store.allow('client', 100, options)
	assert !allowed_again
	assert retry_after >= 1
	// A second later the bucket holds a whole token again.
	allowed_later, _ := store.allow('client', 1100, options)
	assert allowed_later
}

fn test_buckets_are_per_key() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
	}
	allowed, _ := store.allow('first', 0, options)
	assert allowed
	_, _ = store.allow('first', 0, options)
	// `second` has its own full bucket: one's flood is not the other's.
	allowed_second, _ := store.allow('second', 0, options)
	assert allowed_second
	denied_first, _ := store.allow('first', 0, options)
	assert !denied_first
}

fn test_idle_keys_are_swept_past_the_cap() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
		max_keys:            2
		idle_timeout:        time.minute
	}
	_, _ = store.allow('old', 0, options)
	_, _ = store.allow('recent', 59000, options)
	// Three keys with a cap of two sweeps the idle one; `recent` was touched
	// a second before `now` and survives, while `old` has been idle longer
	// than the minute timeout.
	_, _ = store.allow('new', 60001, options)
	assert 'old' !in store.buckets
	assert 'recent' in store.buckets
	assert 'new' in store.buckets
}

fn test_active_clients_cannot_grow_the_table_past_the_cap() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
		max_keys:            2
		idle_timeout:        time.minute
	}
	for i in 0 .. 20 {
		allowed, retry_after := store.allow('client-${i}', 0, options)
		assert allowed == (i < options.max_keys)
		if i >= options.max_keys {
			assert retry_after == 61
		}
		assert store.buckets.len <= options.max_keys
	}
	// Refusing new clients must not evict a depleted bucket or reset its burst.
	allowed, retry_after := store.allow('client-0', 0, options)
	assert !allowed
	assert retry_after >= 1
	assert store.buckets['client-0'].tokens == 0
	assert store.buckets.len == options.max_keys
	refilled, _ := store.allow('client-0', 1000, options)
	assert refilled
	assert store.buckets.len == options.max_keys
}

fn test_full_table_retries_when_the_earliest_bucket_can_expire() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 1
		burst:               1
		max_keys:            2
		idle_timeout:        1500 * time.millisecond
	}
	_, _ = store.allow('first', 1000, options)
	_, _ = store.allow('second', 1500, options)
	allowed_earlier, retry_earlier := store.allow('new', 1500, options)
	assert !allowed_earlier
	assert retry_earlier == 2
	allowed, retry_after := store.allow('new', 2000, options)
	assert !allowed
	assert retry_after == 1
	assert 'new' !in store.buckets
	// Exactly the timeout is still occupied; expiry requires longer idle time.
	allowed_at_timeout, retry_at_timeout := store.allow('new', 2500, options)
	assert !allowed_at_timeout
	assert retry_at_timeout == 1
	allowed_after_timeout, _ := store.allow('new', 2501, options)
	assert allowed_after_timeout
	assert 'first' !in store.buckets
	assert 'second' in store.buckets
	assert store.buckets.len == options.max_keys
}

fn test_nonpositive_max_keys_reject_without_allocating_buckets() {
	for max_keys in [0, -1] {
		mut store := new_rate_limit_store()
		options := RateLimitOptions{
			max_keys: max_keys
		}
		for i in 0 .. 20 {
			allowed, retry_after := store.allow('client-${i}', 0, options)
			assert !allowed
			assert retry_after == 60
		}
		assert store.buckets.len == 0
	}
}

fn test_requests_without_refill_keep_their_bucket_active() {
	mut store := new_rate_limit_store()
	options := RateLimitOptions{
		requests_per_second: 0
		burst:               1
		max_keys:            1
		idle_timeout:        time.second
	}
	allowed, _ := store.allow('active', 0, options)
	assert allowed
	allowed_again, _ := store.allow('active', 1000, options)
	assert !allowed_again
	allowed_new, retry_after := store.allow('new', 1001, options)
	assert !allowed_new
	assert retry_after == 1
	assert 'active' in store.buckets
	assert store.buckets['active'].tokens == 0
}
