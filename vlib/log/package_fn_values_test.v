import log

struct Cfg {
	logf fn (string) = log.warn
}

fn call(f fn (string), s string) {
	f(s)
}

fn test_package_level_functions_are_plain_fn_string_values() {
	log.set_level(.disabled)
	defer {
		log.set_level(.info)
	}
	call(log.info, 'info')
	call(log.warn, 'warn')
	call(log.error, 'error')
	call(log.debug, 'debug')
	fns := [log.info, log.warn, log.error, log.debug]
	for f in fns {
		f('x')
	}
	cfg := Cfg{}
	cfg.logf('from struct field default')
	assert true
}
