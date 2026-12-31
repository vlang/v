import os

// The C environment is process-wide: setenv/unsetenv can reallocate its
// strings and vector while another thread's getenv reads them (or while
// environ walks the vector), which is undefined behaviour and can segfault.

fn environment_thread_writer(key string, iterations int) {
	for i in 0 .. iterations {
		os.setenv(key, 'value_${i}_abcdefghijklmnopqrstuvwxyz', true)
		if i % 3 == 0 {
			os.unsetenv(key)
		}
	}
}

fn environment_thread_reader(key string, iterations int) {
	for _ in 0 .. iterations {
		_ := os.getenv(key)
		_ := os.getenv_opt(key) or { '' }
		_ := os.environ()
	}
}

fn test_concurrent_environment_access() {
	key := 'V_TEST_ENV_THREAD_${os.getpid()}'
	defer { os.unsetenv(key) }
	iterations := 2000
	mut writers := []thread{}
	mut readers := []thread{}
	for _ in 0 .. 2 {
		writers << spawn environment_thread_writer(key, iterations)
	}
	for _ in 0 .. 2 {
		readers << spawn environment_thread_reader(key, iterations)
	}
	writers.wait()
	readers.wait()
}
