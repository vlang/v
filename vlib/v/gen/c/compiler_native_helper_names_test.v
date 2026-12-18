module c

// The `v3_` -> `v_` rename put the compiler's shipped native helpers in the same
// namespace as ordinary vlib bindings; only the compiler's own helpers get the
// private facade declaration.
fn test_compiler_native_helper_c_name_lists_only_compiler_helpers() {
	for name in ['v_bench_peak_rss_kb', 'v_run_signals_begin', 'v_modulecache_file_metadata',
		'v_win_thread_create', 'v_linux_name_worker', 'v_pthread_create_with_stack',
		'v_pthread_is_current'] {
		assert compiler_native_helper_c_name(name), name
	}
	for name in ['v_filelock_lock', 'v_simd_add_f32', 'v_mbedtls_net_send', 'v_os_posix_spawn',
		'v_pthread_call', 'v_pthread_create', 'v_linux_stat', 'v_gettid'] {
		assert !compiler_native_helper_c_name(name), name
	}
}
