// vtest vflags: -autofree -gc none

struct E {
	n int
}

fn (e E) add(k int) string {
	return '${e.n + k}'
}

fn joined(es []E, k int) string {
	return es.map(it.add(k)).join(', ')
}

fn test_map_method_chain_uses_param() {
	assert joined([E{1}, E{2}], 1) == '2, 3'
}
