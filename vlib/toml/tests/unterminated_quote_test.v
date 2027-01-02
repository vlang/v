import toml

// Unterminated trailing quotes must produce a clean error, never treating the
// NUL terminator / bytes past the input as a multiline string delimiter.
fn test_decode_rejects_unterminated_trailing_quote() {
	for src in ['"', "'", 'a = "', "a = '"] {
		_ := toml.decode[map[string]string](src) or {
			assert err.msg().contains('unfinished single-line string literal'), err.msg()
			continue
		}
		assert false, 'expected an error for `${src}`'
	}
}
