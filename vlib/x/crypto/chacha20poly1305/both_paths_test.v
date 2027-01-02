import os
import time

// A program can use PSIV from this module and the other AEAD from `crypto.chacha20poly1305`. The two
// modules have the same last name, which the module cache must not mix up, whichever is built first.
const psiv_source = "import x.crypto.chacha20poly1305

fn main() {
	p := chacha20poly1305.new_psiv([]u8{len: 32, init: u8(index)})!
	println(p.encrypt('hi'.bytes(), []u8{len: 12}, [])!.hex())
}
"

const new_source = "import crypto.chacha20poly1305

fn main() {
	mut a := chacha20poly1305.new([]u8{len: 32, init: u8(index)}, 12)!
	if mut a is chacha20poly1305.Chacha20Poly1305 {
		a.wipe()
	}
	println(if _ := a.encrypt('hi'.bytes(), []u8{len: 12}, []) { 'still encrypts' } else { 'refused' })
}
"

const mixed_source = "import x.crypto.chacha20poly1305 as with_psiv
import crypto.chacha20poly1305

fn main() {
	key := []u8{len: 32, init: u8(index)}
	p := with_psiv.new_psiv(key)!
	println(p.encrypt('hi'.bytes(), []u8{len: 12}, [])!.hex())
	mut a := chacha20poly1305.new(key, 12)!
	if mut a is chacha20poly1305.Chacha20Poly1305 {
		a.wipe()
	}
	println(if _ := a.encrypt('hi'.bytes(), []u8{len: 12}, []) { 'still encrypts' } else { 'refused' })
}
"

const psiv_output = 'b6f82cec6080aea70269a3b3f5f593345b6c'

fn test_programs_with_both_paths_wipe_the_key_in_any_build_order() {
	$if windows {
		return
	}
	if time.now() >= time.new(year: 2027, month: 12, day: 27) {
		// the compiler refuses the deprecated names from that day on
		return
	}
	root := os.join_path(os.vtmp_dir(), 'chacha20poly1305_both_paths_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.unsetenv('VFLAGS')
	sources := {
		'psiv':  psiv_source
		'new':   new_source
		'mixed': mixed_source
	}
	expected := {
		'psiv':  psiv_output
		'new':   'refused'
		'mixed': '${psiv_output}\nrefused'
	}
	for name, source in sources {
		os.write_file(os.join_path(root, '${name}.v'), source)!
	}
	for order in [['psiv', 'mixed'], ['new', 'mixed']] {
		// Each order starts with an empty module cache.
		cache := os.join_path(root, 'cache_${order[0]}')
		os.mkdir_all(cache)!
		os.setenv('VTMP', cache, true)
		os.setenv('XDG_CACHE_HOME', cache, true)
		for name in order {
			// The module cache works with the system compiler only.
			res := os.exec([@VEXE, '-cc', 'cc', 'run', os.join_path(root, '${name}.v')])
			assert res.exit_code == 0, '${order}: ${res.output}'
			assert res.output.trim_space().ends_with(expected[name]), '${order}: ${res.output}'
		}
	}
}
