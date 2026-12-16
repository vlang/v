module vnativebench

fn test_parse_backend_c() {
	backend := parse_backend('c:gcc:o2')!
	assert backend.name == 'c-gcc-o2'
	assert backend.spec == 'c:gcc:o2'
	assert backend.vflags == ['-b', 'c', '-cc', 'gcc', '-cflags', '-O2']
}

fn test_parse_backend_default_c() {
	backend := parse_backend('c')!
	assert backend.name == 'c'
	assert backend.vflags == ['-b', 'c']
}

fn test_parse_backend_c_profile_without_compiler() {
	backend := parse_backend('c:prod')!
	assert backend.name == 'c-prod'
	assert backend.vflags == ['-b', 'c', '-prod']
}

fn test_parse_backend_native() {
	backend := parse_backend('amd64:prod')!
	assert backend.name == 'amd64-prod'
	assert backend.vflags == ['-b', 'amd64', '-prod']
}

fn test_parse_backend_rejects_unknown() {
	mut failed := false
	_ := parse_backend('nope') or {
		failed = true
		Backend{}
	}
	assert failed
}

fn test_parse_backend_rejects_unknown_profile() {
	mut failed := false
	_ := parse_backend('c:gcc:fast') or {
		failed = true
		Backend{}
	}
	assert failed
}

fn test_c_backend_is_always_supported() {
	supported, reason := backend_supported('c:gcc')
	assert supported
	assert reason == ''
}

fn test_workload_arg() {
	workload := Workload{
		name:  'demo'
		file:  'workloads/demo.v'
		small: '1'
		large: '9'
	}
	assert workload_arg(workload, 'small') == '1'
	assert workload_arg(workload, 'large') == '9'
	assert workload_arg(workload, '3') == '3'
}
