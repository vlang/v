// vtest build: !windows // fasthttp.Server.run is not implemented on windows yet
//
// teardown_deferred_test.v - teardown_request runs before a deferred callback.
//
// `Context.after` hands the response to a timer thread, so the request worker
// returns first: the teardown must already have run when the timer fires.
import net.http
import os
import sync
import time
import veb

const teardown_deferred_port = 13360
const teardown_deferred_server = 'localhost:${teardown_deferred_port}'
const teardown_deferred_delay_ms = 40
const teardown_deferred_exit_after = time.second * 20

struct TeardownOrderEvent {
	kind      string
	thread_id u64
	time_ns   u64
}

struct TeardownOrderFixture {
	events chan TeardownOrderEvent = chan TeardownOrderEvent{cap: 4}
}

const teardown_order = &TeardownOrderFixture{}

fn record_teardown_order(kind string) {
	teardown_order.events <- TeardownOrderEvent{
		kind:      kind
		thread_id: sync.thread_id()
		time_ns:   time.sys_mono_now()
	}
}

pub struct Context {
	veb.Context
}

// teardown_request closes the bracket on the request worker.
pub fn (mut ctx Context) teardown_request() {
	// Only the ordering test reads these events.
	if ctx.req.url.starts_with('/delay') {
		record_teardown_order('teardown')
	}
	// The response is not on the wire yet, so this header still reaches the client.
	ctx.set_custom_header('X-Teardown', 'ran') or {}
}

pub struct App {
mut:
	started chan bool
}

fn late_answer(mut ctx veb.Context, arg u64) {
	record_teardown_order('callback')
	ctx.text('late:${arg}')
}

// before_accept_loop signals that the test server is ready to accept requests.
pub fn (mut app App) before_accept_loop() {
	app.started <- true
}

@['/delay']
pub fn (mut app App) delay(mut ctx Context) veb.Result {
	return ctx.after(teardown_deferred_delay_ms, late_answer, 7)
}

@['/header']
pub fn (mut app App) header(mut ctx Context) veb.Result {
	return ctx.text('with header')
}

fn testsuite_begin() {
	spawn fn () {
		time.sleep(teardown_deferred_exit_after)
		assert true == false, 'timeout reached!'
		exit(1)
	}()
	os.chdir(os.dir(@FILE))!
	mut app := &App{}
	spawn veb.run_at[App, Context](mut app,
		port:               teardown_deferred_port
		timeout_in_seconds: 5
	)
	_ := <-app.started
}

fn test_teardown_runs_before_a_deferred_callback() {
	response := http.get('http://${teardown_deferred_server}/delay')!
	assert response.body == 'late:7', 'unexpected deferred body: ${response.body}'

	first := <-teardown_order.events
	second := <-teardown_order.events
	assert first.kind == 'teardown', 'the deferred callback ran before the teardown'
	assert second.kind == 'callback'
	assert second.thread_id != first.thread_id, 'the deferred callback ran on the request worker'
	elapsed := time.Duration(second.time_ns - first.time_ns)
	assert elapsed >= teardown_deferred_delay_ms * time.millisecond, 'callback ran after only ${elapsed}'
}

fn test_teardown_header_reaches_the_client() {
	response := http.get('http://${teardown_deferred_server}/header')!
	assert response.body == 'with header'
	assert response.header.get_custom('X-Teardown') or { '' } == 'ran'
}
