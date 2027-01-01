import os
import von

struct VonTestDb {
	host string
	port int = 5432
}

struct VonTestApp {
	name   string @[von.Von('app_name')]
	port   int
	debug  bool
	hosts  []string
	db     VonTestDb
	labels map[string]string
	token  ?string
	secret string @[skip]
}

fn (v &VonTestApp) clone() VonTestApp {
	return VonTestApp{
		name:   v.name.clone()
		port:   v.port
		debug:  v.debug
		hosts:  v.hosts.clone()
		db:     VonTestDb{ host: v.db.host.clone(), port: v.db.port }
		labels: v.labels.clone()
		token:  v.token
		secret: v.secret.clone()
	}
}

fn test_round_trip_file() {
	dir := os.join_path(os.vtmp_dir(), '${@FN}_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'app.von')
	original := VonTestApp{
		name:   'my-service'
		port:   8080
		debug:  true
		hosts:  ['localhost', '127.0.0.1']
		db:     VonTestDb{ host: 'db.local' }
		labels: {
			'env':  'prod'
			'tier': 'web'
		}
		secret: 'not written'
	}
	von.to_file(path.clone(), original.clone())!
	text := os.read_file(path)!
	assert text.starts_with('VonTestApp {')
	assert !text.contains('not written')
	loaded := von.from_file[VonTestApp](path)!
	assert loaded.name == original.name
	assert loaded.port == original.port
	assert loaded.debug == original.debug
	assert loaded.hosts == original.hosts
	assert loaded.db.host == original.db.host
	assert loaded.db.port == original.db.port
	assert loaded.labels['env'] == 'prod'
	assert loaded.labels['tier'] == 'web'
	assert loaded.token == none
	assert loaded.secret == ''
	assert von.encode(loaded) == text
}

fn test_custom_root_and_strict() {
	source := 'Settings {
		port: 9090
		debug: false
	}'
	cfg := von.decode[VonTestApp](source, root: 'Settings')!
	assert cfg.port == 9090
	assert !cfg.debug

	von.decode[VonTestApp](source, root: 'Other') or {
		assert err.msg().contains('Settings')
		return
	}
	assert false

	von.decode[VonTestApp]("Settings {
		port: 9090
		debug: false
		extra: 'x'
	}", root: 'Settings', strict: true) or {
		assert err.msg().contains('extra')
		return
	}
	assert false
}

fn test_comments_and_defaults() {
	source := '// application config
	VonTestApp {
		// renamed field
		app_name: \'demo\' // inline comment
		port: 3000
		debug: true
		hosts: [\'a\', \'b\',] // trailing comma
		db: {
			host: "it\'s db.local"
		}
		labels: { env: \'dev\' }
	}'
	cfg := von.decode[VonTestApp](source)!
	assert cfg.name == 'demo'
	assert cfg.db.host == "it's db.local"
	assert cfg.db.port == 5432
	assert cfg.token == none
	encoded := von.encode(cfg.clone())
	again := von.decode[VonTestApp](encoded)!
	assert again.name == cfg.name
	assert again.port == cfg.port
	assert again.debug == cfg.debug
	assert again.hosts == cfg.hosts
	assert again.db.host == cfg.db.host
	assert again.db.port == cfg.db.port
	assert again.labels['env'] == 'dev'
}
