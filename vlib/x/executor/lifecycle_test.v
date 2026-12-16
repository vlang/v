module executor

import time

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
