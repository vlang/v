// vtest build: present_node?
import rand.sys

fn test_js_sys_rng_default_rand() {
	mut r := sys.SysRNG{}
	value := r.default_rand()
	assert bool(JS.eval('Number.isInteger(value)'))
	assert value >= 0
}

fn test_js_sys_rng_default_rand_repeats_after_seeding() {
	mut r := sys.SysRNG{}
	// Use a JavaScript array until the backend can lower array literals (#38136).
	r.seed(JS.eval('[42]'))
	first := r.default_rand()
	second := r.default_rand()
	assert first != second
	r.seed(JS.eval('[42]'))
	assert r.default_rand() == first
	assert r.default_rand() == second
}
