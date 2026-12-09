module parser

import os
import v.pref
import v.workers

fn test_release_source_texts_preserves_borrowed_parallel_sources() {
	root := os.join_path(os.vtmp_dir(), 'v3_source_storage_release_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut paths := []string{}
	mut texts := []string{}
	padding := '/*' + ' '.repeat(40 * 1024) + '*/\n'
	for i in 0 .. 4 {
		path := os.join_path(root, '${i}.v')
		text := 'module main\n${padding}fn kept_${i}() int { return ${i} }\n'
		os.write_file(path, text)!
		paths << path
		texts << text
	}
	mut p := Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	p.preload_source(paths[1], texts[1])
	p.a.worker_pool = workers.new(3)
	_, was_parallel := p.parse_files_dispatch(paths, true)
	assert was_parallel
	assert p.diagnostics.len == 0
	assert p.a.source_texts.len == 4
	p.release_source_storage()
	for file_id, text in p.a.source_texts {
		file := p.a.source_files[file_id] or { panic('missing source file') }
		assert text == texts[paths.index(file.name)]
	}
	$if !windows {
		// The first chunk owns a disk source in every merge configuration. Other
		// chunks may copy their kept texts when scoped merging is serial.
		assert p.retained_source_buffers.len > 0
		assert p.retained_source_buffers.len <= 3
	}
	p.a.close_workers()
	p.release_source_texts()
	assert p.a.source_texts.len == 0
	assert p.batch_source_buffers.len == 0
	assert p.retained_source_buffers.len == 0
	// The caller still owns the preloaded text after both cleanup operations.
	assert texts[1] == os.read_file(paths[1])!
	p.release_source_texts()
	assert p.retained_source_buffers.len == 0
}

fn test_kept_batch_sources_distinguish_owned_from_borrowed_texts() {
	$if windows {
		return
	}
	path := os.join_path(os.vtmp_dir(), 'v3_source_owner_${os.getpid()}.v')
	os.write_file(path, 'module main\nfn owned() {}\n')!
	defer { os.rm(path) or {} }
	borrowed := 'module main\nfn borrowed() {}\n'.clone()
	mut batch := new_batch_sources([path, '${path}.borrowed'])
	batch.read(0, path)
	batch.preload(1, borrowed)
	assert batch.keep_text(batch.sources[0], 0, 2)
	assert batch.keep_text(batch.sources[0], 0, 2)
	assert batch.keep_text(borrowed, 0, 2)
	mut p := Parser.new(pref.new_preferences())
	p.a.source_texts[0] = batch.sources[0]
	p.a.source_texts[1] = borrowed
	p.retain_kept_batch_sources(mut batch, 0, 2)
	p.retain_kept_batch_sources(mut batch, 0, 2)
	assert p.retained_source_buffers.len == 1
	batch.release(0, 2)
	assert p.a.source_texts[0] == 'module main\nfn owned() {}\n'
	assert p.a.source_texts[1] == borrowed
	p.release_source_texts()
	assert p.a.source_texts.len == 0
	assert p.retained_source_buffers.len == 0
	assert borrowed == 'module main\nfn borrowed() {}\n'
	p.release_source_texts()
}
