module fastc

fn test_fastc_compiler_native_helper_name_matches_only_compiler_helpers() {
	for name in ['v_bench_peak_rss_kb', 'v_run_signals_begin', 'v_modulecache_file_metadata',
		'v_win_thread_create', 'v_linux_name_worker', 'v_pthread_create_with_stack',
		'v_pthread_is_current'] {
		assert fastc_compiler_native_helper_name(name), name
	}
	for name in ['v_filelock_lock', 'v_simd_add_f32', 'v_mbedtls_net_send', 'v_os_posix_spawn',
		'v_pthread_call', 'v_pthread_create', 'v_linux_stat', 'v_gettid'] {
		assert !fastc_compiler_native_helper_name(name), name
	}
}
