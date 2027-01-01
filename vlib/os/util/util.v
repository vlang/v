module util

import os

// execute_with_timeout runs `cmd` in a spawned worker and waits on a channel
// with a timeout of `timeout` milliseconds, returning none when it elapses.
// The wait in this function is bounded, but the child process is not terminated
// on timeout and the spawned worker may continue running until the child exits.
// TODO `select` doesn't work with time.Duration for some reason
@[deprecated: 'use os.util.exec_with_timeout with an argument array; command strings can allow shell injection']
pub fn execute_with_timeout(cmd string, timeout i64) ?os.Result {
	ch := chan os.Result{cap: 1}
	spawn fn [cmd] (c chan os.Result) {
		res := os.exec(if os.user_os() == 'windows' {
			['cmd.exe', '/d', '/s', '/c', cmd]
		} else {
			['sh', '-c', cmd]
		})
		c <- res
	}(ch)
	select {
		a := <-ch {
			return a
		}
		// timeout {
		// 1000 * time.millisecond {
		// timeout * time.millisecond {
		timeout * 1_000_000 {
			return none
		}
	}
	return os.Result{}
}

// exec_with_timeout runs literal arguments in a spawned worker and waits on a
// channel, returning none when the timeout elapses. The wait in this function
// is bounded, but the timeout is in milliseconds and does not terminate the
// child process or its spawned worker.
pub fn exec_with_timeout(args []string, timeout i64) ?os.Result {
	ch := chan os.Result{cap: 1}
	spawn fn [args] (c chan os.Result) {
		res := os.exec(args)
		c <- res
	}(ch)
	select {
		a := <-ch {
			return a
		}
		// timeout {
		// 1000 * time.millisecond {
		// timeout * time.millisecond {
		timeout * 1_000_000 {
			return none
		}
	}
	return os.Result{}
}
