module token

// Every arm of the short-keyword table falls back to `.name` on a miss: a name
// that starts like a keyword but differs later must not be taken for one.
fn test_from_string_tinyv_rejects_near_misses_in_every_table_arm() {
	for name in ['fx', 'gx', 'ix', 'ox', 'qx', 'exxx', 'txxx', 'stzzzz', 'sxxxxx', 'zzzzzz', '_xxxxxxx',
		'ixxxxxxxx', '_xxxxxxxxx'] {
		assert Token.from_string_tinyv(name) == Token.name, '`${name}` should be a plain name'
	}
}
