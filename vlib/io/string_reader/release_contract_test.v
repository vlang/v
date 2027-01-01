module string_reader

fn test_string_reader_release() {
	mut r := StringReader.new(source: 'hello')
	assert r.get_string() == 'hello'
	r.release()
	assert r.get_string() == ''
	r.offset = 3
	r.release()
	assert r.offset == 0
	assert r.get_string() == ''
}
