import os

const program = r"module main

import os
import v.parser
import v.pref
import v.workers

fn main() {
	mut paths := []string{}
	padding := '/*' + ' '.repeat(40 * 1024) + '*/\n'
	for i in 0 .. 4 {
		path := os.join_path(os.args[1], '${i}.v')
		os.write_file(path, 'module main\n${padding}fn kept_${i}() int { return ${i} }\n') or {
			panic(err)
		}
		paths << path
	}
	// release_source_storage frees the batch sources, and the kept texts have to
	// outlive that; without this call release_source_texts frees them.
	for name in ['unused', 'kept', 'texts_only'] {
		mut p := parser.Parser.new(pref.new_preferences())
		p.keep_source_texts = name == 'kept'
		p.a.worker_pool = workers.new(3)
		_, was_parallel := p.parse_files_dispatch(paths.clone(), true)
		assert was_parallel
		if name != 'texts_only' {
			p.release_source_storage()
		}
		if name == 'kept' {
			assert p.a.source_texts.len == paths.len
		}
		for id, text in p.a.source_texts {
			file := p.a.source_files[id] or { panic('missing source file') }
			assert text == os.read_file(file.name) or { panic(err) }
		}
		p.a.close_workers()
		p.release_source_texts()
		println(name)
	}
}
"

// The sources of a parallel parse batch belong to the C allocator. With -prealloc
// a clone is arena memory, so freeing a clone of one aborts (issue #39297).
fn test_ownership_build_frees_the_batch_sources_themselves() {
	$if windows {
		// read_batch_source returns '' there, so the batch has no C buffers to free.
		return
	}
	root := os.join_path(os.vtmp_dir(), 'ownership_source_release_${os.getpid()}')
	sources := os.join_path(root, 'sources')
	os.mkdir_all(sources)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	executable := os.join_path(root, 'release')
	os.write_file(source, program)!
	build := os.exec([@VEXE, '-gc', 'none', '-prealloc', '-ownership', '-o', executable, source])
	assert build.exit_code == 0, build.output
	run := os.exec([executable, sources])
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['unused', 'kept', 'texts_only'], run.output
}
