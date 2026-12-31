module cmdexec

fn bounded_runs_exit(code int) {
	C._exit(i32(code))
}
