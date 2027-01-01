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
