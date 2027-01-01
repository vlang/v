module config

import os

struct VonDbConfig {
	host string
	port int = 5432
}

struct VonAppConfig {
	name   string @[default: 'app']
	port   int
	debug  bool
	tags   []string
	limits map[string]int
	db     VonDbConfig
	token  string @[required; secret]
}

fn test_config_loads_von_file() {
	dir := os.join_path(os.vtmp_dir(), '${@FN}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'app.von')
	os.write_file(path, "AppConfig {
		// server settings
		port: 8080
		debug: true
		tags: ['a', 'b']
		limits: { cpu: 4, mem: 512 }
		db: {
			host: 'db.local'
		}
		token: 's3cret'
	}")!
	cfg := load[VonAppConfig](files: [path], cli: ['--port=9090'])!
	assert cfg.name == 'app'
	assert cfg.port == 9090
	assert cfg.debug
	assert cfg.tags == ['a', 'b']
	assert cfg.limits['cpu'] == 4
	assert cfg.limits['mem'] == 512
	assert cfg.db.host == 'db.local'
	assert cfg.db.port == 5432
	assert cfg.token == 's3cret'
}

fn test_config_von_parse_error_redacts_details() {
	dir := os.join_path(os.vtmp_dir(), '${@FN}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'bad.von')
	os.write_file(path, 'AppConfig { port: [8080')!
	load[VonAppConfig](files: [path]) or {
		assert err.msg().contains('cannot read')
		assert err.msg().contains('redacted')
		assert !err.msg().contains('8080')
		return
	}
	assert false
}
