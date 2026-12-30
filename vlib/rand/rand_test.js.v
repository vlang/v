// vtest build: present_node?
import rand

fn test_string() {
	res := rand.string(4)
	assert res.len == 4
	assert bool(JS.eval('/^[a-zA-Z]{4}$/.test(res)'))
	assert rand.string(0).len == 0
	sample := rand.string_from_set('x', 4)
	assert sample.len == 4
	assert bool(JS.eval('sample === "xxxx"'))
}
