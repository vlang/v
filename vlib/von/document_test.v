module von

fn test_document_dot_path_read_and_write() {
	source := "// config
	App {
		// server
		port: 8080 // listening port
		db: {
			host: 'localhost'
		}
	}"
	mut doc := parse(source)!
	port := doc.value('port') or { Value(i64(0)) }
	assert (port as i64) == 8080
	host := doc.value('db.host') or { Value('') }
	assert (host as string) == 'localhost'
	assert doc.value('db.missing') == none
	assert doc.value('') == none

	doc.set('port', Value(i64(9090)))!
	doc.set('db.host', Value('db.local'))!
	doc.set('db.options.timeout', Value(i64(30)))!
	doc.set('tags.enabled', Value(true))!
	assert (doc.value('port') or { Value(i64(0)) } as i64) == 9090
	assert (doc.value('db.host') or { Value('') } as string) == 'db.local'
	assert (doc.value('db.options.timeout') or { Value(i64(0)) } as i64) == 30
	assert (doc.value('tags.enabled') or { Value(false) } as bool) == true

	text := encode_document(&doc)
	assert text.contains('// config')
	assert text.contains('// server')
	assert text.contains('// listening port')
	again := parse(text)!
	assert (again.value('port') or { Value(i64(0)) } as i64) == 9090
	assert (again.value('db.options.timeout') or { Value(i64(0)) } as i64) == 30

	doc.set('', Value(i64(1))) or {
		assert err.msg().contains('empty path')
		return
	}
	assert false
}

fn test_document_array_index_paths() {
	source := "App {
		hosts: ['localhost', '127.0.0.1']
		nested: [{ port: 80 }, { port: 443 }]
	}"
	mut doc := parse(source)!
	first := doc.value('hosts[0]') or { Value('') }
	assert (first as string) == 'localhost'
	port := doc.value('nested[1].port') or { Value(i64(0)) }
	assert (port as i64) == 443
	assert doc.value('hosts[9]') == none
	assert doc.value('nested[0].missing') == none

	doc.set('hosts[0]', Value('example.com'))!
	doc.set('hosts[2]', Value('::1'))!
	doc.set('nested[1].port', Value(i64(8443)))!
	doc.set('nested[2].port', Value(i64(9000)))!
	assert (doc.value('hosts[0]') or { Value('') } as string) == 'example.com'
	assert (doc.value('hosts[2]') or { Value('') } as string) == '::1'
	assert (doc.value('nested[1].port') or { Value(i64(0)) } as i64) == 8443
	assert (doc.value('nested[2].port') or { Value(i64(0)) } as i64) == 9000

	text := encode_document(&doc)
	again := parse(text)!
	assert (again.value('hosts[2]') or { Value('') } as string) == '::1'
	assert (again.value('nested[2].port') or { Value(i64(0)) } as i64) == 9000

	for bad in ['', 'hosts[]', 'hosts[x]', 'hosts[0', 'hosts..0', '[0].a', 'hosts[99]'] {
		doc.set(bad.clone(), Value(i64(1))) or { continue }
		assert false, bad
	}
}

fn test_document_set_rejects_empty_segment_and_scalar_descent() {
	mut doc := parse('App { port: 8080 }')!
	doc.set('db..port', Value(i64(1))) or {
		assert err.msg().contains('empty path segment')
		return
	}
	assert false
	doc.set('port.sub', Value(i64(1))) or {
		assert err.msg().contains('cannot descend')
		return
	}
	assert false
}
