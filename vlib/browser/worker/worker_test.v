module worker

fn test_worker_kind_to_js_type() {
	assert worker_js_type(.module) == 'module'
	assert worker_js_type(.classic) == 'classic'
}
