module driver

import os

// publish_emscripten_companions keeps the linker outputs beside their launcher.
// SINGLE_FILE and bare Wasm builds may have no companions.
fn publish_emscripten_companions(staged string, destination string, show bool) ! {
	name := os.file_name(staged)
	ext := os.file_ext(name)
	stem := name[..name.len - ext.len]
	// Check every destination before replacing any files from a previous build.
	mut companions := []string{}
	for suffix in ['.wasm', '.js', '.mjs', '.data', '.worker.js', '.fetch.js', '.js.mem', '.wasm.map',
		'.js.map', '.mjs.map', '.html.map', '.symbols', '.js.symbols', '.mjs.symbols', '.html.symbols',
		'.wasm.js', '.wasm.js.map', '.wasm.js.symbols', '.wasm.debug.wasm'] {
		companion := stem + suffix
		if companion == name {
			continue
		}
		source := os.join_path(os.dir(staged), companion)
		if !os.is_file(source) {
			continue
		}
		target := os.join_path(os.dir(destination), companion)
		if os.is_dir(target) {
			return error('Emscripten companion output is a directory: ${target}')
		}
		companions << companion
	}
	for companion in companions {
		source := os.join_path(os.dir(staged), companion)
		target := os.join_path(os.dir(destination), companion)
		print_post_link_step(show, post_link_move_step(source, target))
		os.mv(source, target)!
	}
}
