// The state directory documented in README.md must be configurable from a
// build script that imports x.imp, not only from inside the module's tests.
module main

import x.imp

fn test_cache_dir_is_publicly_writable() {
	literal := imp.Context{}
	assert literal.cache_dir == '.imp'
	mut ctx := imp.new()
	assert ctx.cache_dir == '.imp'
	ctx.cache_dir = 'build-state'
	assert ctx.cache_dir == 'build-state'
}
