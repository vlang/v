module executor

import time
import context
import sync

fn test_run_drains_accepted_jobs_then_wait_returns() {
	mut ex := new(queue_size: 4)!
	ran := chan int{cap: 3}
	third_started := chan bool{cap: 1}
	release_third := chan bool{cap: 1}
	result := chan string{cap: 1}

	for i in 0 .. 2 {
		ex.try_post(fn [ran, i] () ! {
			ran <- i
		})!
	}
	ex.try_post(fn [ran, third_started, release_third] () ! {
		third_started <- true
		_ := <-release_third
		ran <- 2
	})!

	runner := spawn fn [mut ex, result] () {
		ex.run() or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()

	assert wait_for_int(ran, 'first run job missing') == 0
	assert wait_for_int(ran, 'second run job missing') == 1
	assert wait_for_bool(third_started, 'third run job did not start')
	ex.stop()
	release_third <- true
	assert wait_for_int(ran, 'third run job missing') == 2
	assert wait_for_string(result, 'run did not return after stop') == 'ok'
	ex.wait()!
	runner.wait()
}

fn test_stop_from_owner_callback_does_not_deadlock() {
	mut ex := new(queue_size: 2)!
	ran := chan bool{cap: 1}
	result := chan string{cap: 1}

	ex.try_post(fn [mut ex, ran] () ! {
		ex.stop()
		ran <- true
	})!

	runner := spawn fn [mut ex, result] () {
		ex.run() or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()

	assert wait_for_bool(ran, 'owner callback did not run')
	assert wait_for_string(result, 'run did not return after owner stop') == 'ok'
	ex.wait()!
	runner.wait()
}

fn test_wait_from_owner_callback_after_stop_returns_error_without_consuming_wait() {
	mut ex := new(queue_size: 2)!
	wait_result := chan string{cap: 1}
	run_result := chan string{cap: 1}

	ex.try_post(fn [mut ex, wait_result] () ! {
		ex.stop()
		ex.wait() or {
			wait_result <- err.msg()
			return
		}
		wait_result <- 'ok'
	})!

	runner := spawn fn [mut ex, run_result] () {
		ex.run() or {
			run_result <- err.msg()
			return
		}
		run_result <- 'ok'
	}()

	assert wait_for_string(wait_result, 'owner wait did not return') == 'executor: wait cannot be called from executor owner thread'
	assert wait_for_string(run_result, 'run did not return after owner stop') == 'ok'
	ex.wait()!
	runner.wait()
}

fn test_wait_before_terminal_pump_returns_error() {
	mut ex := new(queue_size: 1)!
	ex.wait() or {
		assert err.msg() == 'executor: wait requires a running pump or stopped executor'
		ex.stop()
		return
	}
	assert false, 'wait returned successfully before a terminal owner pump'
}

fn test_wait_before_runner_run_does_not_consume_wait() {
	mut ex := new(queue_size: 2)!
	start_run := chan bool{cap: 1}
	started := chan bool{cap: 1}
	result := chan string{cap: 1}

	ex.try_post(fn [started] () ! {
		started <- true
	})!

	runner := spawn fn [mut ex, start_run, result] () {
		_ := <-start_run
		ex.run() or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()

	mut saw_precondition := false
	ex.wait() or {
		assert err.msg() == 'executor: wait requires a running pump or stopped executor'
		saw_precondition = true
	}
	assert saw_precondition

	start_run <- true
	assert wait_for_bool(started, 'runner did not start owner pump')
	ex.stop()
	assert wait_for_string(result, 'run did not return after stop') == 'ok'
	ex.wait()!
	mut saw_second_wait := false
	ex.wait() or {
		assert err.msg() == 'executor: wait was already called'
		saw_second_wait = true
	}
	assert saw_second_wait
	runner.wait()
}

fn test_run_after_stop_closes_admission_and_second_run_is_stopped() {
	mut ex := new(queue_size: 1)!
	ex.stop()

	mut rejected_after_stop := false
	ex.try_post(fn () ! {}) or {
		assert err.msg() == 'executor: executor is closed'
		rejected_after_stop = true
	}
	assert rejected_after_stop

	ex.run() or {
		assert err.msg() == 'executor: executor is stopped'
		return
	}
	assert false, 'run after stop returned successfully'
}

fn test_second_wait_returns_error() {
	mut ex := new(queue_size: 1)!
	started := chan bool{cap: 1}
	release := chan bool{cap: 1}
	result := chan string{cap: 1}

	ex.try_post(fn [started, release] () ! {
		started <- true
		_ := <-release
	})!

	runner := spawn fn [mut ex, result] () {
		ex.run() or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()

	assert wait_for_bool(started, 'run did not start before wait test')
	release <- true
	ex.stop()
	assert wait_for_string(result, 'run did not stop') == 'ok'
	ex.wait()!
	ex.wait() or {
		assert err.msg() == 'executor: wait was already called'
		runner.wait()
		return
	}
	assert false, 'second wait returned successfully'
}

fn test_second_concurrent_run_returns_error() {
	mut ex := new(queue_size: 2)!
	started := chan bool{cap: 1}
	release := chan bool{cap: 1}
	first_result := chan string{cap: 1}
	second_result := chan string{cap: 1}

	ex.try_post(fn [started, release] () ! {
		started <- true
		_ := <-release
	})!

	first := spawn fn [mut ex, first_result] () {
		ex.run() or {
			first_result <- err.msg()
			return
		}
		first_result <- 'ok'
	}()
	assert wait_for_bool(started, 'first run did not start owner job')

	second := spawn fn [mut ex, second_result] () {
		ex.run() or {
			second_result <- err.msg()
			return
		}
		second_result <- 'ok'
	}()

	msg := wait_for_string(second_result, 'second run did not return')
	assert msg == 'executor: owner pump is already running'

	release <- true
	ex.stop()
	assert wait_for_string(first_result, 'first run did not stop') == 'ok'
	ex.wait()!
	first.wait()
	second.wait()
}

fn wait_for_bool(signal chan bool, message string) bool {
	select {
		value := <-signal {
			return value
		}
		5 * time.second {
			assert false, message
		}
	}
	return false
}

fn wait_for_int(signal chan int, message string) int {
	select {
		value := <-signal {
			return value
		}
		5 * time.second {
			assert false, message
		}
	}
	return 0
}

fn wait_for_string(signal chan string, message string) string {
	select {
		value := <-signal {
			return value
		}
		5 * time.second {
			assert false, message
		}
	}
	return ''
}

fn test_run_one_executes_one_job_and_reports_true() {
	mut ex := new(queue_size: 4)!
	values := chan int{cap: 2}

	ex.try_post(fn [values] () ! {
		values <- 1
	})!
	ex.try_post(fn [values] () ! {
		values <- 2
	})!

	assert ex.run_one()!
	assert wait_for_pump_result(values, 'first job did not run') == 1
	assert ex.run_one()!
	assert wait_for_pump_result(values, 'second job did not run') == 2
	assert !ex.run_one()!

	ex.stop()
	assert !ex.run_one()!
	ex.wait()!
}

fn test_drain_pending_runs_at_most_limit() {
	mut ex := new(queue_size: 4)!
	values := chan int{cap: 4}
	for i in 0 .. 4 {
		ex.try_post(fn [values, i] () ! {
			values <- i
		})!
	}

	assert ex.drain_pending(2)! == 2
	assert wait_for_pump_result(values, 'first drained job missing') == 0
	assert wait_for_pump_result(values, 'second drained job missing') == 1

	assert ex.drain_pending(8)! == 2
	assert wait_for_pump_result(values, 'third drained job missing') == 2
	assert wait_for_pump_result(values, 'fourth drained job missing') == 3

	ex.stop()
	assert ex.drain_pending(1)! == 0
	ex.wait()!
}

fn test_drain_pending_rejects_non_positive_limit() {
	mut ex := new(queue_size: 1)!
	ex.drain_pending(0) or {
		assert err.msg() == 'executor: drain limit must be positive'
		ex.stop()
		return
	}
	assert false, 'drain_pending accepted a zero limit'
}

fn test_single_producer_fifo_order_is_preserved() {
	mut ex := new(queue_size: 8)!
	values := chan int{cap: 5}
	for i in 0 .. 5 {
		ex.try_post(fn [values, i] () ! {
			values <- i
		})!
	}

	assert ex.drain_pending(5)! == 5
	for expected in 0 .. 5 {
		assert wait_for_pump_result(values, 'FIFO job missing') == expected
	}

	ex.stop()
	assert !ex.run_one()!
	ex.wait()!
}

fn wait_for_pump_result(signal chan int, message string) int {
	select {
		value := <-signal {
			return value
		}
		1 * time.second {
			assert false, message
		}
	}
	return 0
}

fn test_owner_checks_are_true_only_while_pumping() {
	mut ex := new(queue_size: 2)!
	observed := chan bool{cap: 1}

	assert !ex.is_owner_thread()
	mut rejected_before_pump := false
	ex.assert_owner_thread() or {
		assert err.msg() == 'executor: current thread is not the executor owner'
		rejected_before_pump = true
	}
	assert rejected_before_pump

	ex.try_post(fn [mut ex, observed] () ! {
		observed <- ex.is_owner_thread()
		ex.assert_owner_thread()!
	})!

	assert ex.run_one()!
	assert wait_one_second_for_bool(observed, 'owner check was false inside owner callback')
	assert !ex.is_owner_thread()
	ex.assert_owner_thread() or {
		assert err.msg() == 'executor: current thread is not the executor owner'
		ex.stop()
		assert !ex.run_one()!
		ex.wait()!
		return
	}
	assert false, 'assert_owner_thread succeeded after owner pump returned'
}

fn test_owner_identity_is_cleared_after_job_error() {
	mut ex := new(queue_size: 1)!
	observed := chan bool{cap: 1}

	ex.try_post(fn [mut ex, observed] () ! {
		observed <- ex.is_owner_thread()
		return error('owner error')
	})!

	mut saw_job_error := false
	ex.run_one() or {
		assert err.msg() == 'owner error'
		saw_job_error = true
	}
	assert saw_job_error
	assert wait_one_second_for_bool(observed, 'owner identity was not set during erroring job')
	assert !ex.is_owner_thread()
}

fn wait_one_second_for_bool(signal chan bool, message string) bool {
	select {
		value := <-signal {
			return value
		}
		1 * time.second {
			assert false, message
		}
	}
	return false
}

fn test_new_rejects_zero_queue_size() {
	new(queue_size: 0) or {
		assert err.msg() == 'executor: queue size must be positive'
		return
	}
	assert false, 'new accepted a zero queue size'
}

fn test_new_rejects_negative_queue_size() {
	new(queue_size: -1) or {
		assert err.msg() == 'executor: queue size must be positive'
		return
	}
	assert false, 'new accepted a negative queue size'
}

fn test_try_post_rejects_nil_job() {
	mut ex := new(queue_size: 1)!
	nil_job := unsafe { JobFn(nil) }
	ex.try_post(nil_job) or {
		assert err.msg() == 'executor: job function is nil'
		ex.stop()
		return
	}
	assert false, 'try_post accepted a nil job'
}

fn test_first_job_error_is_returned_after_accepted_jobs_drain() {
	mut ex := new(queue_size: 4)!
	ran := chan int{cap: 2}
	result := chan string{cap: 1}

	ex.try_post(fn [ran] () ! {
		ran <- 1
		return error('first owner failure')
	})!
	ex.try_post(fn [ran] () ! {
		ran <- 2
	})!

	runner := spawn fn [mut ex, result] () {
		ex.run() or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	}()

	assert wait_one_second_for_int(ran, 'first job did not run') == 1
	assert wait_one_second_for_int(ran, 'accepted job after error did not drain') == 2
	assert wait_one_second_for_string(result, 'run did not return first job error') == 'first owner failure'
	ex.wait() or {
		assert err.msg() == 'first owner failure'
		runner.wait()
		return
	}
	assert false, 'wait did not return first job error'
}

fn test_admission_closes_after_first_job_error() {
	mut ex := new(queue_size: 1)!
	ex.try_post(fn () ! {
		return error('owner failure')
	})!
	mut saw_job_error := false
	ex.run_one() or {
		assert err.msg() == 'owner failure'
		saw_job_error = true
	}
	assert saw_job_error

	ex.try_post(fn () ! {}) or {
		assert err.msg() == 'executor: executor is closed'
		ex.wait() or { assert err.msg() == 'owner failure' }
		return
	}
	assert false, 'try_post accepted after first job error'
}

fn test_run_one_after_job_error_requires_continued_pumping_to_drain() {
	mut ex := new(queue_size: 3)!
	ran := chan int{cap: 2}

	ex.try_post(fn [ran] () ! {
		ran <- 1
		return error('owner failure')
	})!
	ex.try_post(fn [ran] () ! {
		ran <- 2
	})!

	ex.run_one() or { assert err.msg() == 'owner failure' }
	assert wait_one_second_for_int(ran, 'erroring job did not run') == 1

	ex.run_one() or { assert err.msg() == 'owner failure' }
	assert wait_one_second_for_int(ran, 'accepted job after error was not drained') == 2

	ex.wait() or {
		assert err.msg() == 'owner failure'
		return
	}
	assert false, 'wait did not return the stored owner failure'
}

fn test_drain_pending_after_job_error_requires_continued_pumping_when_limit_is_reached() {
	mut ex := new(queue_size: 4)!
	ran := chan int{cap: 3}

	ex.try_post(fn [ran] () ! {
		ran <- 1
		return error('owner failure')
	})!
	ex.try_post(fn [ran] () ! {
		ran <- 2
	})!
	ex.try_post(fn [ran] () ! {
		ran <- 3
	})!

	ex.drain_pending(1) or { assert err.msg() == 'owner failure' }
	assert wait_one_second_for_int(ran, 'erroring drain job did not run') == 1

	ex.drain_pending(8) or { assert err.msg() == 'owner failure' }
	assert wait_one_second_for_int(ran, 'second accepted job was not drained') == 2
	assert wait_one_second_for_int(ran, 'third accepted job was not drained') == 3

	ex.wait() or {
		assert err.msg() == 'owner failure'
		return
	}
	assert false, 'wait did not return the stored owner failure'
}

fn wait_one_second_for_int(signal chan int, message string) int {
	select {
		value := <-signal {
			return value
		}
		1 * time.second {
			assert false, message
		}
	}
	return 0
}

fn wait_one_second_for_string(signal chan string, message string) string {
	select {
		value := <-signal {
			return value
		}
		1 * time.second {
			assert false, message
		}
	}
	return ''
}

@[heap]
struct AdmissionProbeContext {
mut:
	done_ch                chan int
	entered_admission_wait chan bool
	mutex                  &sync.Mutex = sync.new_mutex()
	done_requested         bool
	signaled               bool
}

fn new_admission_probe_context(entered chan bool) &AdmissionProbeContext {
	return &AdmissionProbeContext{
		done_ch:                chan int{}
		entered_admission_wait: entered
		mutex:                  sync.new_mutex()
	}
}

fn (ctx &AdmissionProbeContext) deadline() ?time.Time {
	return none
}

fn (ctx &AdmissionProbeContext) value(key context.Key) ?context.Any {
	_ = key
	return none
}

fn (mut ctx AdmissionProbeContext) done() chan int {
	ctx.mutex.lock()
	ctx.done_requested = true
	done := ctx.done_ch
	ctx.mutex.unlock()
	return done
}

fn (mut ctx AdmissionProbeContext) err() IError {
	ctx.mutex.lock()
	if ctx.done_requested && !ctx.signaled {
		ctx.signaled = true
		ctx.entered_admission_wait <- true
	}
	ctx.mutex.unlock()
	return none
}

fn test_many_producers_submit_bounded_work() {
	queue_size := 4
	mut producer_count := 8
	$if windows && (gcc || msvc) {
		producer_count = queue_size + 1
	}
	mut ex := new(queue_size: queue_size)!
	attempting := chan bool{cap: producer_count}
	accepted := chan bool{cap: producer_count}
	ran := chan int{cap: producer_count}
	mut producers := []thread{cap: producer_count}

	for i in 0 .. producer_count {
		producers << spawn fn [mut ex, attempting, accepted, ran, i] () {
			probe := new_admission_probe_context(attempting)
			ex.post_with_context(context.Context(probe), fn [ran, i] () ! {
				ran <- i
			}) or {
				accepted <- false
				return
			}
			accepted <- true
		}()
	}

	// Wait for a small proof of concurrent admission pressure, not every producer
	// thread. The extra attempt should be blocked until the owner drains capacity.
	for _ in 0 .. queue_size + 1 {
		assert wait_for_stress_bool(attempting, 'producer did not reach admission')
	}
	for _ in 0 .. queue_size {
		assert wait_for_stress_bool(accepted, 'producer did not finish admission')
	}
	// The probe signals under the executor lock. Acquire it to let the extra
	// producer finish checking capacity before inspecting the queue.
	ex.mutex.lock()
	queued := ex.queue.len
	ex.mutex.unlock()
	assert queued == queue_size
	assert accepted.len == 0, 'producer was admitted before capacity opened'
	assert ex.drain_pending(queue_size)! == queue_size

	mut total := 0
	for _ in 0 .. queue_size {
		total += wait_for_stress_int(ran, 'producer job did not run')
	}

	for _ in 0 .. producer_count - queue_size {
		assert wait_for_stress_bool(accepted, 'producer did not finish admission after capacity opened')
	}
	assert ex.drain_pending(producer_count)! == producer_count - queue_size
	for _ in 0 .. producer_count - queue_size {
		total += wait_for_stress_int(ran, 'producer job did not run')
	}
	expected_total := ((producer_count - 1) * producer_count) / 2
	assert total == expected_total

	for producer in producers {
		producer.wait()
	}
	ex.stop()
	assert !ex.run_one()!
	ex.wait()!
}

fn test_stop_wakes_waiting_submitter_without_accepting_job() {
	mut ex := new(queue_size: 1)!
	probe := new_admission_probe_context(chan bool{cap: 1})
	result := chan string{cap: 1}
	ran := chan bool{cap: 1}

	ex.try_post(fn () ! {})!
	submitter := spawn fn [mut ex, probe, result, ran] () {
		mut submit_ctx := context.Context(probe)
		ex.post_with_context(submit_ctx, fn [ran] () ! {
			ran <- true
		}) or {
			result <- err.msg()
			return
		}
		result <- 'accepted'
	}()

	assert wait_for_stress_bool(probe.entered_admission_wait, 'submitter did not enter admission wait')
	ex.stop()
	msg := wait_for_stress_string(result, 'waiting submitter was not woken by stop')
	assert msg == 'executor: executor is closed'
	submitter.wait()
	assert ex.run_one()!
	ex.wait()!
	assert ran.len == 0, 'job was accepted after stop'
}

fn wait_for_stress_bool(signal chan bool, message string) bool {
	timeout := executor_stress_signal_timeout()
	select {
		value := <-signal {
			return value
		}
		timeout {
			assert false, message
		}
	}
	return false
}

fn wait_for_stress_int(signal chan int, message string) int {
	timeout := executor_stress_signal_timeout()
	select {
		value := <-signal {
			return value
		}
		timeout {
			assert false, message
		}
	}
	return 0
}

fn wait_for_stress_string(signal chan string, message string) string {
	timeout := executor_stress_signal_timeout()
	select {
		value := <-signal {
			return value
		}
		timeout {
			assert false, message
		}
	}
	return ''
}

fn executor_stress_signal_timeout() time.Duration {
	$if windows && gcc {
		return 15 * time.second
	}
	$if windows {
		return 5 * time.second
	}
	return 1 * time.second
}

fn test_try_post_returns_backpressure_when_queue_is_full() {
	mut ex := new(queue_size: 1)!
	ex.try_post(fn () ! {})!
	ex.try_post(fn () ! {}) or {
		assert err.msg() == 'executor: queue is full'
		ex.stop()
		return
	}
	assert false, 'try_post accepted a job beyond queue capacity'
}

fn test_post_with_timeout_returns_timeout_when_queue_stays_full() {
	mut ex := new(queue_size: 1)!
	ex.try_post(fn () ! {})!
	ex.post_with_timeout(20 * time.millisecond, fn () ! {}) or {
		assert err.msg() == 'executor: timeout'
		ex.stop()
		return
	}
	assert false, 'post_with_timeout accepted a job while the queue stayed full'
}

fn test_post_with_timeout_zero_timeout_rejects_available_capacity() {
	mut ex := new(queue_size: 1)!
	ran := chan bool{cap: 1}
	ex.post_with_timeout(time.Duration(0), fn [ran] () ! {
		ran <- true
		return
	}) or {
		assert err.msg() == 'executor: timeout'
		assert ex.drain_pending(1)! == 0
		ex.stop()
		ex.wait()!
		assert ran.len == 0, 'zero-timeout admission job ran'
		return
	}
	assert false, 'post_with_timeout accepted a job with zero timeout'
}

fn test_post_with_timeout_negative_timeout_rejects_available_capacity() {
	mut ex := new(queue_size: 1)!
	ran := chan bool{cap: 1}
	ex.post_with_timeout(-1 * time.nanosecond, fn [ran] () ! {
		ran <- true
		return
	}) or {
		assert err.msg() == 'executor: timeout'
		assert ex.drain_pending(1)! == 0
		ex.stop()
		ex.wait()!
		assert ran.len == 0, 'negative-timeout admission job ran'
		return
	}
	assert false, 'post_with_timeout accepted a job with negative timeout'
}

fn test_post_with_timeout_long_timeout_accepts_available_capacity() {
	jobs := 4
	mut ex := new(queue_size: jobs)!
	ran := chan int{cap: jobs}

	for i in 0 .. jobs {
		ex.post_with_timeout(1 * time.hour, fn [ran, i] () ! {
			value := i + 1
			ran <- value
			return
		})!
	}

	assert ex.drain_pending(jobs)! == jobs
	mut total := 0
	for _ in 0 .. jobs {
		total += <-ran
	}
	assert total == 10

	ex.stop()
	assert !ex.run_one()!
	ex.wait()!
}

fn test_post_with_context_returns_parent_cancellation_without_accepting_job() {
	mut ex := new(queue_size: 1)!
	ex.try_post(fn () ! {})!
	mut background := context.background()
	mut parent, cancel := context.with_cancel(mut background)
	cancel()
	ran := chan bool{cap: 1}

	ex.post_with_context(parent, fn [ran] () ! {
		ran <- true
	}) or {
		assert err.msg() == 'context canceled'
		ex.stop()
		assert ex.run_one()!
		ex.wait()!
		assert ran.len == 0, 'canceled admission job ran'
		return
	}
	assert false, 'post_with_context accepted after parent cancellation'
}

fn test_post_with_context_rejects_nil_job() {
	mut ex := new(queue_size: 1)!
	nil_job := unsafe { JobFn(nil) }
	ex.post_with_context(context.background(), nil_job) or {
		assert err.msg() == 'executor: job function is nil'
		ex.stop()
		return
	}
	assert false, 'post_with_context accepted a nil job'
}

fn test_post_with_timeout_rejects_nil_job() {
	mut ex := new(queue_size: 1)!
	nil_job := unsafe { JobFn(nil) }
	ex.post_with_timeout(1 * time.second, nil_job) or {
		assert err.msg() == 'executor: job function is nil'
		ex.stop()
		return
	}
	assert false, 'post_with_timeout accepted a nil job'
}

fn test_owner_post_with_context_full_queue_returns_owner_capacity_error() {
	mut ex := new(queue_size: 1)!
	owner_started := chan bool{cap: 1}
	filler_accepted := chan bool{cap: 1}
	owner_result := chan string{cap: 1}
	filler_ran := chan bool{cap: 1}
	nested_ran := chan bool{cap: 1}

	ex.try_post(fn [mut ex, owner_started, filler_accepted, owner_result, nested_ran] () ! {
		owner_started <- true
		assert wait_for_admission_bool(filler_accepted, 'filler job was not accepted')
		ex.post_with_context(context.background(), fn [nested_ran] () ! {
			nested_ran <- true
		}) or {
			owner_result <- err.msg()
			return
		}
		owner_result <- 'accepted'
	})!

	filler := spawn fn [mut ex, owner_started, filler_accepted, filler_ran] () {
		assert wait_for_admission_bool(owner_started, 'owner callback did not start')
		ex.try_post(fn [filler_ran] () ! {
			filler_ran <- true
		}) or {
			filler_accepted <- false
			return
		}
		filler_accepted <- true
	}()

	runner := spawn fn [mut ex, owner_result] () {
		ex.run_one() or {
			owner_result <- err.msg()
			return
		}
	}()

	msg := wait_for_admission_string(owner_result, 'owner post_with_context did not return')
	assert msg == 'executor: owner thread cannot wait for queue capacity'

	ex.stop()
	runner.wait()
	filler.wait()
	assert ex.run_one()!
	assert wait_for_admission_bool(filler_ran, 'filler job did not run after owner rejection')
	ex.wait()!
	assert nested_ran.len == 0, 'owner post_with_context job ran after rejection'
}

fn test_owner_post_with_timeout_full_queue_returns_owner_capacity_error() {
	mut ex := new(queue_size: 1)!
	owner_started := chan bool{cap: 1}
	filler_accepted := chan bool{cap: 1}
	owner_result := chan string{cap: 1}
	filler_ran := chan bool{cap: 1}
	nested_ran := chan bool{cap: 1}

	ex.try_post(fn [mut ex, owner_started, filler_accepted, owner_result, nested_ran] () ! {
		owner_started <- true
		assert wait_for_admission_bool(filler_accepted, 'filler job was not accepted')
		ex.post_with_timeout(1 * time.hour, fn [nested_ran] () ! {
			nested_ran <- true
		}) or {
			owner_result <- err.msg()
			return
		}
		owner_result <- 'accepted'
	})!

	filler := spawn fn [mut ex, owner_started, filler_accepted, filler_ran] () {
		assert wait_for_admission_bool(owner_started, 'owner callback did not start')
		ex.try_post(fn [filler_ran] () ! {
			filler_ran <- true
		}) or {
			filler_accepted <- false
			return
		}
		filler_accepted <- true
	}()

	runner := spawn fn [mut ex, owner_result] () {
		ex.run_one() or {
			owner_result <- err.msg()
			return
		}
	}()

	msg := wait_for_admission_string(owner_result, 'owner post_with_timeout did not return')
	assert msg == 'executor: owner thread cannot wait for queue capacity'

	ex.stop()
	runner.wait()
	filler.wait()
	assert ex.run_one()!
	assert wait_for_admission_bool(filler_ran, 'filler job did not run after owner rejection')
	ex.wait()!
	assert nested_ran.len == 0, 'owner post_with_timeout job ran after rejection'
}

fn test_owner_try_post_full_queue_returns_queue_full_and_pump_continues() {
	mut ex := new(queue_size: 1)!
	owner_started := chan bool{cap: 1}
	filler_accepted := chan bool{cap: 1}
	owner_result := chan string{cap: 1}
	filler_ran := chan bool{cap: 1}
	nested_ran := chan bool{cap: 1}

	ex.try_post(fn [mut ex, owner_started, filler_accepted, owner_result, nested_ran] () ! {
		owner_started <- true
		assert wait_for_admission_bool(filler_accepted, 'filler job was not accepted')
		ex.try_post(fn [nested_ran] () ! {
			nested_ran <- true
		}) or {
			owner_result <- err.msg()
			return
		}
		owner_result <- 'accepted'
	})!

	filler := spawn fn [mut ex, owner_started, filler_accepted, filler_ran] () {
		assert wait_for_admission_bool(owner_started, 'owner callback did not start')
		ex.try_post(fn [filler_ran] () ! {
			filler_ran <- true
		}) or {
			filler_accepted <- false
			return
		}
		filler_accepted <- true
	}()

	assert ex.run_one()!
	assert wait_for_admission_string(owner_result, 'owner try_post did not return') == 'executor: queue is full'
	filler.wait()
	assert ex.run_one()!
	assert wait_for_admission_bool(filler_ran, 'pump did not continue to filler job')

	ex.stop()
	assert !ex.run_one()!
	ex.wait()!
	assert nested_ran.len == 0, 'owner try_post job ran after queue-full rejection'
}

fn test_owner_bounded_posts_accept_when_capacity_is_available() {
	mut ex := new(queue_size: 2)!
	owner_result := chan string{cap: 1}
	context_ran := chan bool{cap: 1}
	timeout_ran := chan bool{cap: 1}

	ex.try_post(fn [mut ex, owner_result, context_ran, timeout_ran] () ! {
		ex.post_with_context(context.background(), fn [context_ran] () ! {
			context_ran <- true
		}) or {
			owner_result <- err.msg()
			return
		}
		ex.post_with_timeout(1 * time.hour, fn [timeout_ran] () ! {
			timeout_ran <- true
		}) or {
			owner_result <- err.msg()
			return
		}
		owner_result <- 'accepted'
	})!

	assert ex.run_one()!
	assert wait_for_admission_string(owner_result, 'owner bounded posts did not return') == 'accepted'
	assert ex.run_one()!
	assert ex.run_one()!
	assert wait_for_admission_bool(context_ran, 'owner post_with_context job did not run')
	assert wait_for_admission_bool(timeout_ran, 'owner post_with_timeout job did not run')

	ex.stop()
	assert !ex.run_one()!
	ex.wait()!
}

fn test_post_with_context_waits_until_capacity_opens() {
	mut ex := new(queue_size: 1)!
	release := chan bool{cap: 1}
	started := chan bool{cap: 1}
	attempting := chan bool{cap: 1}
	accepted := chan bool{cap: 1}
	ran := chan bool{cap: 1}
	owner_result := chan string{cap: 1}

	ex.try_post(fn [started, release] () ! {
		started <- true
		_ := <-release
	})!

	submitter := spawn fn [mut ex, attempting, accepted, ran] () {
		attempting <- true
		ex.post_with_context(context.background(), fn [ran] () ! {
			ran <- true
		}) or {
			accepted <- false
			return
		}
		accepted <- true
	}()
	assert wait_for_admission_bool(attempting, 'bounded submitter did not start')
	assert_no_bool(accepted, 'post_with_context returned before capacity opened')

	owner := spawn fn [mut ex, owner_result] () {
		ran_one := ex.run_one() or {
			owner_result <- err.msg()
			return
		}
		if ran_one {
			owner_result <- 'ran'
		} else {
			owner_result <- 'empty'
		}
	}()
	assert wait_for_admission_bool(started, 'blocking job did not start')
	assert wait_for_admission_bool(accepted, 'post_with_context did not accept after capacity opened')
	release <- true
	assert wait_for_admission_string(owner_result, 'owner run_one did not return') == 'ran'
	assert ex.run_one()!
	assert wait_for_admission_bool(ran, 'bounded admission job did not run')

	ex.stop()
	assert !ex.run_one()!
	ex.wait()!
	owner.wait()
	submitter.wait()
}

fn wait_for_admission_bool(signal chan bool, message string) bool {
	select {
		value := <-signal {
			return value
		}
		executor_admission_signal_timeout() {
			assert false, message
		}
	}
	return false
}

fn wait_for_admission_string(signal chan string, message string) string {
	select {
		value := <-signal {
			return value
		}
		executor_admission_signal_timeout() {
			assert false, message
		}
	}
	return ''
}

fn executor_admission_signal_timeout() time.Duration {
	$if windows {
		return 5 * time.second
	}
	return 1 * time.second
}

fn assert_no_bool(signal chan bool, message string) {
	select {
		_ := <-signal {
			assert false, message
		}
		50 * time.millisecond {
		}
	}
}

fn test_run_sync_from_foreign_thread_waits_until_owner_executes_job() {
	mut ex := new(queue_size: 4)!
	sync_started := chan bool{cap: 1}
	sync_ran := chan bool{cap: 1}
	sync_done := chan bool{cap: 1}
	barrier_started := chan bool{cap: 1}
	release_barrier := chan bool{cap: 1}
	run_result := chan string{cap: 1}

	runner := spawn fn [mut ex, run_result] () {
		ex.run() or {
			run_result <- err.msg()
			return
		}
		run_result <- 'ok'
	}()

	caller := spawn fn [mut ex, sync_started, sync_ran, sync_done] () {
		sync_started <- true
		ex.run_sync(fn [sync_ran] () ! {
			sync_ran <- true
		}) or {
			sync_done <- false
			return
		}
		sync_done <- true
	}()

	assert wait_for_call_bool(sync_started, 'run_sync caller did not start')
	assert wait_for_call_bool(sync_ran, 'run_sync job did not run on owner pump')
	assert wait_for_call_bool(sync_done, 'run_sync caller did not finish')
	ex.try_post(fn [barrier_started, release_barrier] () ! {
		barrier_started <- true
		_ := <-release_barrier
	})!
	assert wait_for_call_bool(barrier_started, 'owner barrier job did not start')
	ex.stop()
	release_barrier <- true
	assert wait_for_call_string(run_result, 'run did not stop') == 'ok'
	ex.wait()!
	caller.wait()
	runner.wait()
}

fn test_run_sync_returns_job_error_to_foreign_caller() {
	mut ex := new(queue_size: 2)!
	run_result := chan string{cap: 1}
	sync_result := chan string{cap: 1}

	runner := spawn fn [mut ex, run_result] () {
		ex.run() or {
			run_result <- err.msg()
			return
		}
		run_result <- 'ok'
	}()

	caller := spawn fn [mut ex, sync_result] () {
		ex.run_sync(fn () ! {
			return error('sync job failed')
		}) or {
			sync_result <- err.msg()
			return
		}
		sync_result <- 'ok'
	}()

	assert wait_for_call_string(sync_result, 'run_sync error was not returned') == 'sync job failed'
	assert wait_for_call_string(run_result, 'run did not return after sync error') == 'sync job failed'
	ex.wait() or { assert err.msg() == 'sync job failed' }
	caller.wait()
	runner.wait()
}

fn test_run_sync_from_owner_runs_inline_without_deadlock() {
	mut ex := new(queue_size: 4)!
	events := chan int{cap: 4}

	ex.try_post(fn [mut ex, events] () ! {
		events <- 1
		ex.run_sync(fn [events] () ! {
			events <- 100
		})!
		events <- 2
	})!
	ex.try_post(fn [events] () ! {
		events <- 3
	})!

	assert ex.drain_pending(2)! == 2
	assert wait_for_sync_call_int(events, 'outer job did not start') == 1
	assert wait_for_sync_call_int(events, 'inline run_sync job did not run') == 100
	assert wait_for_sync_call_int(events, 'outer job did not finish') == 2
	assert wait_for_sync_call_int(events, 'second queued job did not run') == 3

	ex.stop()
	assert !ex.run_one()!
	ex.wait()!
}

fn test_run_sync_owner_inline_error_caught_closes_admission_and_wait_returns_error() {
	mut ex := new(queue_size: 4)!
	events := chan int{cap: 3}
	post_result := chan string{cap: 1}
	run_result := chan string{cap: 1}

	ex.try_post(fn [mut ex, events, post_result] () ! {
		events <- 1
		ex.run_sync(fn () ! {
			return error('inline sync failed')
		}) or { events <- 2 }
		ex.try_post(fn () ! {}) or {
			post_result <- err.msg()
			return
		}
		post_result <- 'accepted'
		ex.stop()
	})!
	ex.try_post(fn [events] () ! {
		events <- 3
	})!

	runner := spawn fn [mut ex, run_result] () {
		ex.run() or {
			run_result <- err.msg()
			return
		}
		run_result <- 'ok'
	}()

	assert wait_for_sync_call_int(events, 'outer job did not start') == 1
	assert wait_for_sync_call_int(events, 'inline run_sync error was not caught') == 2
	assert wait_for_call_string(post_result, 'try_post after inline error did not return') == 'executor: executor is closed'
	assert wait_for_sync_call_int(events, 'accepted job after inline error was not drained') == 3
	assert wait_for_call_string(run_result, 'run did not return inline first error') == 'inline sync failed'
	ex.wait() or {
		assert err.msg() == 'inline sync failed'
		runner.wait()
		return
	}
	assert false, 'wait returned successfully after inline run_sync error'
}

fn test_run_one_returns_owner_inline_run_sync_error_caught_by_outer_job() {
	mut ex := new(queue_size: 4)!
	events := chan int{cap: 2}

	ex.try_post(fn [mut ex, events] () ! {
		ex.run_sync(fn () ! {
			return error('inline sync failed')
		}) or { events <- 1 }
	})!
	ex.try_post(fn [events] () ! {
		events <- 2
	})!

	mut saw_inline_error := false
	ex.run_one() or {
		assert err.msg() == 'inline sync failed'
		saw_inline_error = true
	}
	assert saw_inline_error
	assert wait_for_sync_call_int(events, 'outer job did not catch inline run_sync error') == 1

	mut saw_closed := false
	ex.try_post(fn () ! {}) or {
		assert err.msg() == 'executor: executor is closed'
		saw_closed = true
	}
	assert saw_closed

	ex.run_one() or { assert err.msg() == 'inline sync failed' }
	assert wait_for_sync_call_int(events, 'accepted job after inline error was not drained') == 2
	ex.wait() or {
		assert err.msg() == 'inline sync failed'
		return
	}
	assert false, 'wait returned successfully after inline run_sync error'
}

fn test_drain_pending_limit_returns_owner_inline_run_sync_error_caught_by_outer_job() {
	mut ex := new(queue_size: 4)!
	events := chan int{cap: 2}

	ex.try_post(fn [mut ex, events] () ! {
		ex.run_sync(fn () ! {
			return error('inline sync failed')
		}) or { events <- 1 }
	})!
	ex.try_post(fn [events] () ! {
		events <- 2
	})!

	ex.drain_pending(1) or { assert err.msg() == 'inline sync failed' }
	assert wait_for_sync_call_int(events, 'outer job did not catch inline run_sync error') == 1

	ex.drain_pending(8) or { assert err.msg() == 'inline sync failed' }
	assert wait_for_sync_call_int(events, 'accepted job after inline error was not drained') == 2
	ex.wait() or {
		assert err.msg() == 'inline sync failed'
		return
	}
	assert false, 'wait returned successfully after inline run_sync error'
}

fn test_run_sync_from_owner_after_stop_returns_closed_without_running_nested_job() {
	mut ex := new(queue_size: 2)!
	result := chan string{cap: 1}
	nested_ran := chan bool{cap: 1}

	ex.try_post(fn [mut ex, result, nested_ran] () ! {
		ex.stop()
		ex.run_sync(fn [nested_ran] () ! {
			nested_ran <- true
		}) or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	})!

	assert ex.run_one()!
	assert wait_for_call_string(result, 'owner run_sync after stop did not return') == 'executor: executor is closed'
	select {
		_ := <-nested_ran {
			assert false, 'nested run_sync job ran after stop'
		}
		else {
		}
	}
	ex.wait()!
}

fn test_run_sync_from_owner_after_prior_job_error_is_refused_without_nested_execution() {
	mut ex := new(queue_size: 3)!
	result := chan string{cap: 1}
	nested_ran := chan bool{cap: 1}

	ex.try_post(fn () ! {
		return error('first job failed')
	})!
	ex.try_post(fn [mut ex, result, nested_ran] () ! {
		ex.run_sync(fn [nested_ran] () ! {
			nested_ran <- true
		}) or {
			result <- err.msg()
			return
		}
		result <- 'ok'
	})!

	mut run_result := 'ok'
	ex.run() or { run_result = err.msg() }
	assert run_result == 'first job failed'
	assert wait_for_call_string(result, 'owner run_sync after first error did not return') == 'executor: executor is closed'
	select {
		_ := <-nested_ran {
			assert false, 'nested run_sync job ran after first error'
		}
		else {
		}
	}
	ex.wait() or {
		assert err.msg() == 'first job failed'
		return
	}
	assert false, 'wait returned successfully after first job error'
}

fn test_run_sync_after_stop_returns_error() {
	mut ex := new(queue_size: 1)!
	ex.stop()
	ex.run_sync(fn () ! {}) or {
		assert err.msg() == 'executor: executor is closed'
		return
	}
	assert false, 'run_sync accepted after stop'
}

fn test_run_sync_rejects_nil_job() {
	mut ex := new(queue_size: 1)!
	nil_job := unsafe { JobFn(nil) }
	ex.run_sync(nil_job) or {
		assert err.msg() == 'executor: job function is nil'
		ex.stop()
		return
	}
	assert false, 'run_sync accepted a nil job'
}

fn wait_for_call_bool(signal chan bool, message string) bool {
	select {
		value := <-signal {
			return value
		}
		executor_sync_call_signal_timeout() {
			assert false, message
		}
	}
	return false
}

fn wait_for_sync_call_int(signal chan int, message string) int {
	select {
		value := <-signal {
			return value
		}
		executor_sync_call_signal_timeout() {
			assert false, message
		}
	}
	return 0
}

fn wait_for_call_string(signal chan string, message string) string {
	select {
		value := <-signal {
			return value
		}
		executor_sync_call_signal_timeout() {
			assert false, message
		}
	}
	return ''
}

fn executor_sync_call_signal_timeout() time.Duration {
	$if windows {
		return 5 * time.second
	}
	return 1 * time.second
}
