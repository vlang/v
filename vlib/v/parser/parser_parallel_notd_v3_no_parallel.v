module parser

import os
import runtime
import time
import v.flat
import v.pref
import v.scanner
import v.token
import v.workers

// Parallel file parsing. The input file list is split into contiguous,
// size-balanced chunks; each worker parses its chunk into a private Parser +
// FlatAst on its own thread, and the master folds the results back in chunk
// order, shifting node ids and children offsets by the merge position. A
// file's nodes only ever reference nodes of the same file, and chunks are
// contiguous slices of the input list merged in input order, so the merged
// nodes/children arrays are laid out exactly as a serial parse of the same
// list — the phases downstream see an identical AST either way.

const min_parallel_parse_files = 4
const min_parallel_parse_bytes = 131072
const max_parallel_parse_jobs = 18
const max_parallel_parse_chunks = 48
const parallel_parse_chunks_per_job = 2
// More chunks than this cost more in worker setup and merge tasks than the
// earlier start of the large files saves.
const max_parallel_parse_isolated_chunks = 96
const comptime_const_prepass_alias_prefix = '\x00v3-comptime-alias:'
// The key of a module that a file parsed ahead declares, among the const names of
// its chunk (see parallel_comptime_const_names).
const comptime_ahead_module_prefix = '\x00v3-module:'

struct ComptimeConstPrepassToken {
	tok token.Token
	lit string
}

struct ComptimeConstPrepassDecl {
	key       string
	value     string
	has_value bool
}

struct ComptimeConstPrepassChunk {
mut:
	decls []ComptimeConstPrepassDecl
	names map[string]bool
}

// ParseChunkArgs is the payload handed to each worker thread.
struct ParseChunkArgs {
	worker        voidptr // &Parser
	paths_ptr     voidptr // &[]string
	starts_ptr    voidptr // &[]int (worker-local starts; the master shifts them on merge)
	flags_ptr     voidptr // &[]u8 (what Parser.file_scan_hook answers for each file)
	prepass_chunk voidptr // &ComptimeConstPrepassChunk
	batch         voidptr // &BatchSources
	chunk_index   int
	start         int
	end           int
	chunk_bytes   int
	scope_enabled bool
mut:
	scope  voidptr
	prefix voidptr // &ParsePrefixBase
}

// ParsePrefixBase is what a parse worker builds the comptime const state at the
// start of its chunk from: the master's state before the batch and, in input
// order, the foldable const declarations of every chunk. Read-only while the
// parse pool runs.
@[heap]
struct ParsePrefixBase {
	values map[string]string
	names  map[string]bool
	chunks []&ComptimeConstPrepassChunk
}

// load_parse_prefix gives the worker of chunk `chunk_index` the comptime const
// state that a serial parse has at the start of that chunk: the base with the
// declarations of every earlier chunk replayed in input order. The workers build
// it side by side, instead of the master cloning one snapshot per chunk.
fn (mut w Parser) load_parse_prefix(base &ParsePrefixBase, chunk_index int) {
	w.comptime_const_values, w.comptime_string_consts = base.state_before(chunk_index)
}

// state_before returns the comptime const values and names that the chunk
// `chunk_index` starts from.
fn (base &ParsePrefixBase) state_before(chunk_index int) (map[string]string, map[string]bool) {
	mut values := base.values.clone()
	mut names := base.names.clone()
	for chunk_idx in 0 .. chunk_index {
		decls := base.chunks[chunk_idx].decls
		for decl in decls {
			names[decl.key] = true
		}
		apply_parallel_comptime_const_decls(mut values, decls)
	}
	return values, names
}

// parse_chunk_thread parses one worker's contiguous range of files into the
// worker's private FlatAst, recording each file's worker-local first node id
// into its own preallocated slot of the shared starts array.
@[direct_array_access]
fn parse_chunk_thread(arg voidptr) voidptr {
	mut a := unsafe { &ParseChunkArgs(arg) }
	mut w := unsafe { &Parser(a.worker) }
	a.scope = parser_worker_scope_begin(a.scope_enabled)
	if a.chunk_index > 0 {
		w.load_parse_prefix(unsafe { &ParsePrefixBase(a.prefix) }, a.chunk_index)
	}
	w.reserve_for_source(a.chunk_bytes)
	paths := unsafe { &[]string(a.paths_ptr) }
	mut starts := unsafe { &[]int(a.starts_ptr) }
	batch := unsafe { &BatchSources(a.batch) }
	mut scan_flags := unsafe { &[]u8(a.flags_ptr) }
	w.begin_text_cache_batch(a.end - a.start)
	for i in a.start .. a.end {
		first_node := w.a.nodes.len
		unsafe {
			(*starts)[i] = first_node
		}
		w.parse_into_source((*paths)[i], batch.source_at(i) or { '' })
		if !isnil(w.file_scan_hook) {
			// The nodes of the file are still in this thread's cache; a later pass
			// over the merged tree would read them from memory again.
			unsafe {
				(*scan_flags)[i] = w.file_scan_hook(w.a, first_node, w.a.nodes.len)
			}
		}
	}
	if a.scope != unsafe { nil } {
		// The merge rebinds the texts of this chunk through a cache of this arena.
		w.merge_text_cache = if isnil(w.text_value_cache) {
			flat.new_text_probe_cache()
		} else {
			w.text_value_cache
		}
	}
	w.end_text_cache_batch()
	parser_worker_scope_leave(a.scope)
	return unsafe { nil }
}

fn precollect_const_chunk_thread(arg voidptr) voidptr {
	mut a := unsafe { &ParseChunkArgs(arg) }
	a.scope = parser_worker_scope_begin(a.scope_enabled)
	mut w := unsafe { &Parser(a.worker) }
	paths := unsafe { &[]string(a.paths_ptr) }
	mut chunk := unsafe { &ComptimeConstPrepassChunk(a.prepass_chunk) }
	unsafe {
		w.precollect_parallel_comptime_consts(*paths, a.start, a.end, mut chunk.decls)
	}
	parser_worker_scope_leave(a.scope)
	return unsafe { nil }
}

fn precollect_const_names_chunk_thread(arg voidptr) voidptr {
	mut a := unsafe { &ParseChunkArgs(arg) }
	mut w := unsafe { &Parser(a.worker) }
	paths := unsafe { &[]string(a.paths_ptr) }
	mut chunk := unsafe { &ComptimeConstPrepassChunk(a.prepass_chunk) }
	// This first pass of the batch reads the sources for all of its passes.
	mut batch := unsafe { &BatchSources(a.batch) }
	for i in a.start .. a.end {
		path := (*paths)[i]
		if batch.has_source(i) {
			// The caller read it for this batch.
			continue
		}
		if source := w.preloaded_sources[path] {
			batch.preload(i, source)
		} else {
			batch.read(i, path)
		}
	}
	// Only the collected names survive this pass, including on the caller thread.
	a.scope = parser_worker_scope_begin(true)
	chunk.names = w.parallel_comptime_const_names(*paths, a.start, a.end)
	parser_worker_scope_leave(a.scope)
	return unsafe { nil }
}

fn clone_comptime_const_prepass_decls(values []ComptimeConstPrepassDecl) []ComptimeConstPrepassDecl {
	mut cloned := []ComptimeConstPrepassDecl{cap: values.len}
	for value in values {
		cloned << ComptimeConstPrepassDecl{
			key:       value.key.clone()
			value:     value.value.clone()
			has_value: value.has_value
		}
	}
	return cloned
}

fn parser_worker_scope_begin(enabled bool) voidptr {
	$if prealloc {
		if enabled {
			return unsafe { prealloc_scope_begin() }
		}
	}
	return unsafe { nil }
}

fn parser_worker_scope_leave(scope voidptr) {
	$if prealloc {
		if scope != unsafe { nil } {
			unsafe { prealloc_scope_leave(scope) }
		}
	}
}

fn parser_worker_scope_free(scope voidptr) {
	$if prealloc {
		if scope != unsafe { nil } {
			unsafe { prealloc_scope_free_after(scope) }
		}
	}
}

fn (p &Parser) timing_profile(message string) {
	if p.prefs.verbose {
		eprintln(message)
	}
}

// parse_files_dispatch parses paths in order, appending to p.a exactly like a
// serial parse_into loop, across worker threads when there is enough work.
// Returns each file's first node id in p.a and whether threads were used.
@[direct_array_access]
pub fn (mut p Parser) parse_files_dispatch(paths []string, allow_parallel bool) ([]int, bool) {
	first_file := p.a.file_node_ids.len
	previous_paths := p.parse_batch_paths
	p.parse_batch_paths = paths.clone()
	p.reset_translated_sizeof_declarations()
	defer { p.parse_batch_paths = previous_paths }
	next_paths := p.next_batch_paths
	p.next_batch_paths = []string{}
	if !isnil(p.speculated_batch) {
		if starts := p.merge_speculated_batch(paths) {
			p.drop_batch_preloads()
			p.lower_modules(first_file)
			return starts, true
		}
	}
	if !allow_parallel || paths.len < min_parallel_parse_files {
		p.drop_batch_preloads()
		return p.parse_files_with_starts(paths), false
	}
	pdsw := time.new_stopwatch()
	if isnil(p.a.worker_pool) {
		p.a.worker_pool = workers.new(runtime.nr_jobs() - 1)
	}
	n_jobs := parse_job_count(p.a.worker_pool.size() + 1, paths.len)
	if n_jobs <= 1 {
		// One job parses the batch in order: the sizes below only split it.
		p.drop_batch_preloads()
		return p.parse_files_with_starts(paths), false
	}
	mut sizes := []i64{cap: paths.len + next_paths.len}
	mut total_bytes := i64(0)
	for path in paths {
		size := if path in p.batch_preload_index {
			i64(p.batch_preloads[p.batch_preload_index[path]].len)
		} else if path in p.preloaded_sources {
			i64(p.preloaded_sources[path].len)
		} else {
			i64(os.file_size(path))
		}
		sizes << size
		total_bytes += size
	}
	if total_bytes < min_parallel_parse_bytes {
		p.drop_batch_preloads()
		return p.parse_files_with_starts(paths), false
	}
	// The files expected in the batch after this one are parsed by the pool
	// phases of this one, in chunks of their own behind the batch's.
	mut next_bytes := i64(0)
	for path in next_paths {
		size := i64(os.file_size(path))
		sizes << size
		next_bytes += size
	}
	// More chunks than workers: the pool queue packs them dynamically, so
	// one oversized source file no longer pins a whole equal-share chunk.
	mut n_chunks := n_jobs * parallel_parse_chunks_per_job
	if n_chunks > max_parallel_parse_chunks {
		n_chunks = max_parallel_parse_chunks
	}
	if n_chunks > paths.len {
		n_chunks = paths.len
	}
	if n_chunks < n_jobs {
		n_chunks = n_jobs
	}
	chunk_bytes_target := (total_bytes + next_bytes) / i64(n_chunks) + 1
	mut bounds := parse_chunk_bounds_isolating(sizes[..paths.len], n_chunks, chunk_bytes_target)
	// The batch's own chunks; the chunks from there on hold the files of the next one.
	n_own_chunks := bounds.len - 1
	all_paths := if next_paths.len > 0 {
		next_bounds := parse_chunk_bounds_isolating(sizes[paths.len..], n_chunks, chunk_bytes_target)
		for bi in 1 .. next_bounds.len {
			bounds << paths.len + next_bounds[bi]
		}
		mut joined := paths.clone()
		joined << next_paths
		joined
	} else {
		paths
	}
	n_chunks = bounds.len - 1
	thread_count := n_chunks - 1
	mut previous_const_names := p.comptime_string_consts.clone()
	dispatch_file_id_start := p.next_file_id
	mut starts := []int{len: all_paths.len}
	mut scan_flags := []u8{len: all_paths.len}
	mut prepass_chunks := []&ComptimeConstPrepassChunk{cap: n_chunks}
	for _ in 0 .. n_chunks {
		prepass_chunks << &ComptimeConstPrepassChunk{}
	}
	// Worker parsers are cheap to build (no AST clone: parse output is
	// per-file independent), so all of them are created up front. Each
	// pre-reserves for its chunk's source bytes to avoid growth doubling.
	mut parser_workers := []&Parser{cap: thread_count}
	mut worker_chunk_bytes := []int{len: thread_count}
	for ci in 0 .. thread_count {
		mut w := Parser.new(p.prefs)
		w.parses_ahead = ci + 1 >= n_own_chunks
		w.parse_batch_paths = if w.parses_ahead { next_paths.clone() } else { paths.clone() }
		w.next_file_id = dispatch_file_id_start + bounds[ci + 1]
		w.quick_source_sums = p.quick_source_sums
		w.no_source_digests = p.no_source_digests
		w.keep_source_texts = p.keep_source_texts
		w.defer_typed_templates = p.defer_typed_templates
		w.file_scan_hook = p.file_scan_hook
		if p.preloaded_sources.len > 0 {
			// The workers only read the table, and the texts stay with the master.
			w.preloaded_sources = p.preloaded_sources.clone()
		}
		mut chunk_bytes := i64(0)
		for i in bounds[ci + 1] .. bounds[ci + 2] {
			chunk_bytes += sizes[i]
		}
		worker_chunk_bytes[ci] = int(chunk_bytes)
		parser_workers << w
	}
	mut master_chunk_bytes := i64(0)
	for i in bounds[0] .. bounds[1] {
		master_chunk_bytes += sizes[i]
	}
	// The first pass reads every source once; the later passes and the sizeof
	// declaration scans of sibling files take them from here.
	mut batch := new_batch_sources(all_paths)
	if p.batch_preloads.len > 0 {
		for i, path in paths {
			if path in p.batch_preload_index {
				batch.adopt(i, p.take_batch_preload(path))
			}
		}
		p.drop_batch_preloads()
	}
	p.batch_sources = batch
	for mut worker in parser_workers {
		worker.batch_sources = batch
	}
	mut args := []ParseChunkArgs{cap: n_chunks}
	args << ParseChunkArgs{
		worker:        voidptr(p)
		paths_ptr:     unsafe { voidptr(&all_paths) }
		starts_ptr:    unsafe { voidptr(&starts) }
		flags_ptr:     unsafe { voidptr(&scan_flags) }
		prepass_chunk: voidptr(prepass_chunks[0])
		batch:         voidptr(batch)
		start:         bounds[0]
		end:           bounds[1]
		chunk_bytes:   int(master_chunk_bytes)
		scope_enabled: false
	}
	for ci in 0 .. thread_count {
		args << ParseChunkArgs{
			worker:        voidptr(parser_workers[ci])
			paths_ptr:     unsafe { voidptr(&all_paths) }
			starts_ptr:    unsafe { voidptr(&starts) }
			flags_ptr:     unsafe { voidptr(&scan_flags) }
			prepass_chunk: voidptr(prepass_chunks[ci + 1])
			batch:         voidptr(batch)
			chunk_index:   ci + 1
			start:         bounds[ci + 1]
			end:           bounds[ci + 2]
			chunk_bytes:   worker_chunk_bytes[ci]
			scope_enabled: true
		}
	}
	fail := os.getenv('V3_TEST_PTHREAD_CREATE_FAIL')
	// The guard-proof superset needs every chunk's names before the ordered
	// prepass starts. Scan it in parallel too, then retain only owned keys.
	mut name_tasks := []workers.Task{cap: n_chunks}
	for ci in 0 .. n_chunks {
		helper_idx := ci - 1
		name_tasks << workers.Task{
			run:        precollect_const_names_chunk_thread
			arg:        unsafe { voidptr(&args[ci]) }
			force_sync: ci == 0 || fail == 'parser:all' || fail == 'parser:${helper_idx}'
		}
	}
	ppsw0 := time.new_stopwatch()
	p.a.worker_pool.run(name_tasks)
	p.timing_profile('  [ttime]   pp read+names    ${f64(ppsw0.elapsed().microseconds()) / 1000.0:7.2f} ms')
	mut prepass_const_names := previous_const_names.clone()
	// The files ahead prove their guards against the names that their own batch
	// will: the parser's and theirs. Those that this batch adds to the parser's
	// are not known yet, and are checked when the batch arrives (see
	// speculated_batch_mismatch).
	mut ahead_const_names := map[string]bool{}
	mut ahead_modules := map[string]bool{}
	if n_own_chunks < n_chunks {
		ahead_const_names = previous_const_names.clone()
	}
	for ci in 0 .. n_chunks {
		for name, _ in prepass_chunks[ci].names {
			if ci < n_own_chunks {
				prepass_const_names[name.clone()] = true
			} else if name.starts_with(comptime_ahead_module_prefix) {
				ahead_modules[name[comptime_ahead_module_prefix.len..].clone()] = true
			} else {
				ahead_const_names[name.clone()] = true
			}
		}
		prepass_chunks[ci].names = map[string]bool{}
		parser_worker_scope_free(args[ci].scope)
		args[ci].scope = unsafe { nil }
	}
	// The prepasses read the superset from the batch (see
	// parallel_comptime_branch_enabled); nothing else reads it.
	batch.const_names = prepass_const_names.move()
	batch.ahead_const_names = ahead_const_names.move()
	batch.has_const_names = true
	// Collect ordered foldable-const declarations in parallel. Once every
	// chunk is scanned, replay the declarations in input order to make a
	// prefix snapshot for each worker: later chunks inherit earlier consts,
	// while no chunk can see declarations from its own or a later range.
	mut prepass_tasks := []workers.Task{cap: n_chunks}
	for ci in 0 .. n_chunks {
		helper_idx := ci - 1
		prepass_tasks << workers.Task{
			run:        precollect_const_chunk_thread
			arg:        unsafe { voidptr(&args[ci]) }
			force_sync: ci == 0 || fail == 'parser:all' || fail == 'parser:${helper_idx}'
		}
	}
	ppsw := time.new_stopwatch()
	p.a.worker_pool.run(prepass_tasks)
	p.timing_profile('  [ttime]   pp prepass pool  ${f64(ppsw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	for ci in 1 .. n_chunks {
		if args[ci].scope != unsafe { nil } {
			prepass_chunks[ci].decls =
				clone_comptime_const_prepass_decls(prepass_chunks[ci].decls)
			parser_worker_scope_free(args[ci].scope)
			args[ci].scope = unsafe { nil }
		}
	}
	// The master parses its chunk while the workers build their prefixes, so
	// they start from a snapshot of its state.
	prefix_base := &ParsePrefixBase{
		values: p.comptime_const_values.clone()
		names:  previous_const_names.move()
		chunks: prepass_chunks.clone()
	}
	// The state that the chunks of the next batch build on: it has to be the
	// parser's own when that batch arrives (see merge_speculated_batch).
	mut next_values := map[string]string{}
	mut next_names := map[string]bool{}
	if n_own_chunks < n_chunks {
		next_values, next_names = prefix_base.state_before(n_own_chunks)
	}
	for ci in 0 .. n_chunks {
		args[ci].prefix = voidptr(prefix_base)
	}
	// Largest chunks first: the queue is drained in submission order, so
	// front-loading the heavy chunks minimizes the tail.
	mut order := []int{cap: thread_count}
	for ci in 1 .. n_chunks {
		order << ci
	}
	// Keep this capture-free so the compiler can self-host with `-no-closures`.
	for i in 1 .. order.len {
		current := order[i]
		current_bytes := worker_chunk_bytes[current - 1]
		mut j := i
		for j > 0 && worker_chunk_bytes[order[j - 1] - 1] < current_bytes {
			order[j] = order[j - 1]
			j--
		}
		order[j] = current
	}
	mut tasks := []workers.Task{cap: n_chunks}
	for ci in order {
		helper_idx := ci - 1
		tasks << workers.Task{
			run:        parse_chunk_thread
			arg:        unsafe { voidptr(&args[ci]) }
			force_sync: fail == 'parser:all' || fail == 'parser:${helper_idx}'
		}
	}
	tasks << workers.Task{
		run:        parse_chunk_thread
		arg:        unsafe { voidptr(&args[0]) }
		force_sync: true
	}
	// The merges of this batch and of the one parsed ahead copy into the unused
	// capacity of the caller's arrays: make that resident meanwhile, behind the
	// chunks that the workers start with (see merge_prefault_thread).
	mut prefaults := p.merge_prefault_ranges(total_bytes + next_bytes)
	for pi in 0 .. prefaults.len {
		prefault_task := workers.Task{
			run: merge_prefault_thread
			arg: unsafe { voidptr(&prefaults[pi]) }
		}
		if tasks.len > p.a.worker_pool.size() {
			tasks.insert(p.a.worker_pool.size() - 1, prefault_task)
		} else {
			tasks.insert(0, prefault_task)
		}
	}
	// The chunks share what each sibling file adds to the sizeof declaration
	// tables. The table grows in the chunks' arenas, so drop it with the pool.
	sizeof_shared := TranslatedSizeofShared.new()
	p.translated_sizeof_shared = sizeof_shared
	p.translated_sizeof_worker = 0
	for ci in 0 .. thread_count {
		parser_workers[ci].translated_sizeof_shared = sizeof_shared
		parser_workers[ci].translated_sizeof_worker = ci + 1
	}
	ppsw2 := time.new_stopwatch()
	any_started := p.a.worker_pool.run(tasks)
	p.translated_sizeof_shared = unsafe { nil }
	for ci in 0 .. thread_count {
		parser_workers[ci].translated_sizeof_shared = unsafe { nil }
	}
	p.timing_profile('  [ttime]   pp parse pool    ${f64(ppsw2.elapsed().microseconds()) / 1000.0:7.2f} ms')
	// A template can allocate extra source IDs inside any chunk. Rebase later
	// chunks in input order so those IDs remain identical to serial parsing
	// and cannot collide with a later source file.
	mut next_chunk_file_id := p.next_file_id
	// The workers of the batch's own chunks; the others stay as they are.
	own_thread_count := n_own_chunks - 1
	mut own_workers := parser_workers[..own_thread_count].clone()
	for ci in 0 .. own_thread_count {
		worker_first_file_id := dispatch_file_id_start + bounds[ci + 1]
		parser_workers[ci].remap_worker_file_ids(worker_first_file_id, next_chunk_file_id - worker_first_file_id)
		next_chunk_file_id = parser_workers[ci].next_file_id
	}
	// Merge each helper in fixed chunk order (input file order),
	// so node numbering stays deterministic and byte-identical to serial.
	ppsw3 := time.new_stopwatch()
	if par_parse_merge_enabled() {
		p.merge_parsed_workers_parallel(mut own_workers, mut starts, bounds, mut args)
	} else {
		for ci in 0 .. own_thread_count {
			p.merge_parsed_worker(mut parser_workers[ci], mut starts, bounds[ci + 1], bounds[ci + 2], args[ci + 1].scope)
			parser_worker_scope_free(args[ci + 1].scope)
		}
	}
	p.timing_profile('  [ttime]   pp merge         ${f64(ppsw3.elapsed().microseconds()) / 1000.0:7.2f} ms')
	// The merge rebound every text of a scoped worker to the master AST, and the
	// worker's own source buffers died with its arena: nothing refers to those
	// sources any more. The master keeps its own chunk's sources, and so does a
	// worker without a scope, whose buffers moved to the master AST.
	p.batch_sources = unsafe { nil }
	for ci in 0 .. n_own_chunks {
		p.retain_kept_batch_sources(mut batch, bounds[ci], bounds[ci + 1])
		if args[ci].scope != unsafe { nil } {
			batch.release(bounds[ci], bounds[ci + 1])
		} else {
			p.retain_batch_sources(batch, bounds[ci], bounds[ci + 1])
		}
	}
	p.next_file_id = next_chunk_file_id
	if n_own_chunks < n_chunks {
		mut next_bounds := []int{cap: n_chunks - n_own_chunks + 1}
		for ci in n_own_chunks .. n_chunks + 1 {
			next_bounds << bounds[ci] - paths.len
		}
		p.speculated_batch = voidptr(&SpeculatedBatch{
			paths:             next_paths
			workers:           parser_workers[own_thread_count..].clone()
			args:              args[n_own_chunks..].clone()
			bounds:            next_bounds
			starts:            starts[paths.len..].clone()
			scan_flags:        if isnil(p.file_scan_hook) {
				[]u8{}
			} else {
				scan_flags[paths.len..].clone()
			}
			batch:             batch
			batch_start:       paths.len
			first_file_id:     dispatch_file_id_start + paths.len
			values:            next_values
			names:             next_names
			modules:           ahead_modules
			quick_source_sums: p.quick_source_sums
			no_source_digests: p.no_source_digests
			keep_source_texts: p.keep_source_texts
		})
		starts = starts[..paths.len].clone()
		scan_flags = scan_flags[..paths.len].clone()
	}
	p.batch_scan_flags = if isnil(p.file_scan_hook) { []u8{} } else { scan_flags }
	ahead := if next_paths.len > 0 { ', ahead: ${next_paths.len}' } else { '' }
	p.timing_profile('  [ttime]   pp dispatch      ${f64(pdsw.elapsed().microseconds()) / 1000.0:7.2f} ms (files: ${paths.len}${ahead})')
	p.lower_modules(first_file)
	return starts, any_started
}

// merge_prefault_nodes_per_kb is a low estimate of the nodes that a parse makes
// of 1024 source bytes (the compiler's own sources make about 120): the merge
// of a parallel parse fills at least that much of the caller's arrays.
const merge_prefault_nodes_per_kb = 112

// merge_prefault_min_bytes is the batch size from which the capacity that its
// merge fills is made resident ahead of it.
const merge_prefault_min_bytes = 1048576

// merge_prefault_ranges returns the unused capacity of the caller's node and
// children arrays that the merges of a batch of `source_bytes` will fill, for
// merge_prefault_thread: nothing unless the arrays hold that capacity already
// (the self-host reserves its whole tree), since an array that grows moves.
fn (p &Parser) merge_prefault_ranges(source_bytes i64) []MergePrefaultArgs {
	mut ranges := []MergePrefaultArgs{}
	$if prealloc {
		if source_bytes < merge_prefault_min_bytes {
			return ranges
		}
		estimate := int(source_bytes / 1024 * merge_prefault_nodes_per_kb)
		// Twice the estimate fits: the caller's own chunk, which is appended while
		// the task runs, then cannot make either array move under it.
		if p.a.nodes.cap - p.a.nodes.len >= estimate * 2 {
			unsafe {
				start := &u8(p.a.nodes.data) + p.a.nodes.len * int(sizeof(flat.Node))
				ranges << MergePrefaultArgs{
					start: voidptr(start)
					end:   voidptr(start + estimate * int(sizeof(flat.Node)))
				}
			}
		}
		if p.a.children.cap - p.a.children.len >= estimate * 2 {
			unsafe {
				start := &u8(p.a.children.data) + p.a.children.len * int(sizeof(flat.NodeId))
				ranges << MergePrefaultArgs{
					start: voidptr(start)
					end:   voidptr(start + estimate * int(sizeof(flat.NodeId)))
				}
			}
		}
	}
	return ranges
}

// SpeculatedBatch is the parse of the files that the caller expected in its
// next batch (speculate_next_batch), done by the pool phases of the batch
// before it: the two batches then share one read, one prepass and one parse
// phase, whose length the largest file of both decides, instead of each waiting
// for its own largest file. The chunks are parsed like the worker chunks of any
// batch and stay in their workers, unmerged, until the next batch is known.
@[heap]
struct SpeculatedBatch {
mut:
	paths   []string
	workers []&Parser
	// The chunk of worker `i`: its task, and the files bounds[i] .. bounds[i + 1].
	args   []ParseChunkArgs
	bounds []int
	// The worker-local first node of each file.
	starts []int
	// What Parser.file_scan_hook answered for each file; empty without a hook.
	scan_flags []u8
	// The sources of both batches; those of `paths` start at `batch_start`.
	batch       &BatchSources = unsafe { nil }
	batch_start int
	// The id that the first file was parsed with.
	first_file_id int
	// The comptime const state that the first chunk started from: that of the
	// parser before the batch ahead, with the foldable consts that the prepass
	// found in that batch.
	values map[string]string
	names  map[string]bool
	// The modules that the files declare.
	modules           map[string]bool
	quick_source_sums bool
	no_source_digests bool
	keep_source_texts bool
}

// speculate_next_batch names the files that the caller expects in the batch
// after the next one. A parallel parse of the next batch parses them as well
// and keeps the result for the batch that follows, which takes it only when it
// holds exactly these files and the parser is in the state that the parse
// assumed (see merge_speculated_batch); otherwise it parses its files itself.
pub fn (mut p Parser) speculate_next_batch(paths []string) {
	p.next_batch_paths = paths.clone()
}

// discard_speculated_batch releases a parse ahead that no batch took.
pub fn (mut p Parser) discard_speculated_batch() {
	p.next_batch_paths = []string{}
	if isnil(p.speculated_batch) {
		return
	}
	mut spec := unsafe { &SpeculatedBatch(p.speculated_batch) }
	p.speculated_batch = unsafe { nil }
	spec.release()
}

// release frees the arenas that the chunks were parsed in, and their sources.
fn (mut spec SpeculatedBatch) release() {
	for ci in 0 .. spec.args.len {
		if spec.args[ci].scope != unsafe { nil } {
			parser_worker_scope_free(spec.args[ci].scope)
			spec.args[ci].scope = unsafe { nil }
		}
		// Nothing from a discarded speculative AST can borrow these buffers.
		spec.batch.release(spec.batch_start + spec.bounds[ci], spec.batch_start +
			spec.bounds[ci + 1])
	}
}

// speculated_batch_mismatch returns why the parse ahead `spec` is not the parse
// of `paths` that this batch would do, or ''. The chunks of a batch are parsed
// from: the files and their order; the parser's comptime const values and
// names before the batch, with the foldable consts of the chunks before each;
// the const names of the batch and before it, which the prepass proves its
// guards against; and the source options. With all of these equal, the chunks
// ahead are the worker chunks of this batch, parsed with other chunk bounds.
fn (p &Parser) speculated_batch_mismatch(spec &SpeculatedBatch, paths []string) string {
	if paths.len != spec.paths.len {
		return '${paths.len} files, ${spec.paths.len} expected'
	}
	for i, path in paths {
		if path != spec.paths[i] {
			return 'file ${i} is ${path}, not ${spec.paths[i]}'
		}
	}
	if p.diagnostic_limit_reached || p.preloaded_sources.len > 0 || p.batch_preloads.len > 0 {
		return 'the parser state'
	}
	if p.quick_source_sums != spec.quick_source_sums
		|| p.no_source_digests != spec.no_source_digests
		|| p.keep_source_texts != spec.keep_source_texts {
		return 'the source options'
	}
	if p.comptime_const_values.len != spec.values.len {
		return '${p.comptime_const_values.len} const values, ${spec.values.len} expected'
	}
	for key, value in spec.values {
		actual := p.comptime_const_values[key] or { return 'no const value ${key}' }
		if actual != value {
			return 'the const value ${key}'
		}
	}
	if p.comptime_string_consts.len != spec.names.len {
		return '${p.comptime_string_consts.len} const names, ${spec.names.len} expected'
	}
	for key, _ in spec.names {
		if key !in p.comptime_string_consts {
			return 'no const name ${key}'
		}
	}
	// The prepass of this batch would prove its guards against the parser's
	// const names and those of the files. The parse ahead had the parser's names
	// of one batch earlier, which the names above hold, and those of the files:
	// it lacked the names that the batch between added. A guard asks for a name
	// of the module of its file only, so the two sets answer the prepass alike
	// unless such a name belongs to a module of these files.
	ahead := spec.batch.ahead_const_names
	for key, _ in spec.names {
		if key !in ahead && key.all_before('\n') in spec.modules {
			return 'the const name ${key.replace('\n', '.')} is new'
		}
	}
	return ''
}

// merge_speculated_batch takes the parse ahead of `paths`, when it is the
// parse that this batch would do, and merges its chunks like the worker chunks
// of a batch: returns the first node of each file. Returns none, with the parse
// ahead released, when the batch has to parse its files itself.
@[direct_array_access]
fn (mut p Parser) merge_speculated_batch(paths []string) ?[]int {
	sw := time.new_stopwatch()
	mut spec := unsafe { &SpeculatedBatch(p.speculated_batch) }
	p.speculated_batch = unsafe { nil }
	mismatch := p.speculated_batch_mismatch(spec, paths)
	if mismatch.len > 0 {
		spec.release()
		p.timing_profile('  [ttime]   pp ahead dropped: ${mismatch}')
		return none
	}
	thread_count := spec.workers.len
	// A template can allocate extra source IDs inside any chunk: rebase the
	// chunks in input order, from the id that this batch starts at.
	mut next_chunk_file_id := p.next_file_id
	for ci in 0 .. thread_count {
		worker_first_file_id := spec.first_file_id + spec.bounds[ci]
		spec.workers[ci].remap_worker_file_ids(worker_first_file_id, next_chunk_file_id - worker_first_file_id)
		next_chunk_file_id = spec.workers[ci].next_file_id
	}
	// The merge takes the chunk of worker `i` at index `i + 1`: a batch's first
	// chunk is the caller's own, which is empty here.
	mut bounds := []int{cap: spec.bounds.len + 1}
	bounds << 0
	bounds << spec.bounds
	mut args := []ParseChunkArgs{cap: spec.args.len + 1}
	args << ParseChunkArgs{}
	args << spec.args
	mut starts := spec.starts.clone()
	if par_parse_merge_enabled() {
		p.merge_parsed_workers_parallel(mut spec.workers, mut starts, bounds, mut args)
	} else {
		for ci in 0 .. thread_count {
			p.merge_parsed_worker(mut spec.workers[ci], mut starts, bounds[ci + 1], bounds[ci + 2], args[ci + 1].scope)
			parser_worker_scope_free(args[ci + 1].scope)
		}
	}
	for ci in 0 .. thread_count {
		p.retain_kept_batch_sources(mut spec.batch, spec.batch_start + spec.bounds[ci],
			spec.batch_start + spec.bounds[ci + 1])
		if spec.args[ci].scope != unsafe { nil } {
			spec.batch.release(spec.batch_start + spec.bounds[ci], spec.batch_start +
				spec.bounds[ci + 1])
		} else {
			p.retain_batch_sources(spec.batch, spec.batch_start + spec.bounds[ci],
				spec.batch_start + spec.bounds[ci + 1])
		}
	}
	p.next_file_id = next_chunk_file_id
	p.batch_scan_flags = spec.scan_flags
	p.timing_profile('  [ttime]   pp ahead merge   ${f64(sw.elapsed().microseconds()) / 1000.0:7.2f} ms (files: ${paths.len})')
	return starts
}

fn remap_worker_pos(pos token.Pos, first_file_id int, next_file_id int, delta int) token.Pos {
	if delta == 0 || pos.id < first_file_id || pos.id >= next_file_id {
		return pos
	}
	return token.Pos{
		...pos
		id: i32(pos.id + delta)
	}
}

fn (mut p Parser) remap_worker_file_ids(first_file_id int, delta int) {
	if delta == 0 {
		return
	}
	old_next_file_id := p.next_file_id
	for i in 0 .. p.a.nodes.len {
		pos := remap_worker_pos(p.a.nodes[i].pos, first_file_id, old_next_file_id, delta)
		p.a.nodes[i] = p.a.nodes[i].with_pos(pos)
	}
	mut source_files := map[int]&token.File{}
	for file_id, file in p.a.source_files {
		shifted_id := if file_id >= first_file_id && file_id < old_next_file_id {
			file_id + delta
		} else {
			file_id
		}
		source_files[shifted_id] = file
	}
	p.a.source_files = source_files.move()
	// The kept texts are keyed like the files they are the text of.
	if p.a.source_texts.len > 0 {
		mut source_texts := map[int]string{}
		for file_id, text in p.a.source_texts {
			shifted_id := if file_id >= first_file_id && file_id < old_next_file_id {
				file_id + delta
			} else {
				file_id
			}
			source_texts[shifted_id] = text
		}
		p.a.source_texts = source_texts.move()
	}
	mut template_call_sites := map[int]token.Pos{}
	for file_id, call_site in p.a.template_call_sites {
		shifted_id := if file_id >= first_file_id && file_id < old_next_file_id {
			file_id + delta
		} else {
			file_id
		}
		template_call_sites[shifted_id] = remap_worker_pos(call_site, first_file_id, old_next_file_id, delta)
	}
	p.a.template_call_sites = template_call_sites.move()
	mut template_actions := map[int]string{}
	for file_id, action in p.a.template_actions {
		shifted_id := if file_id >= first_file_id && file_id < old_next_file_id {
			file_id + delta
		} else {
			file_id
		}
		template_actions[shifted_id] = action
	}
	p.a.template_actions = template_actions.move()
	for i in 0 .. p.diagnostics.len {
		p.diagnostics[i] = Diagnostic{
			...p.diagnostics[i]
			pos:        remap_worker_pos(p.diagnostics[i].pos, first_file_id, old_next_file_id, delta)
			detail_pos: remap_worker_pos(p.diagnostics[i].detail_pos, first_file_id, old_next_file_id,
				delta)
		}
	}
	if p.cur_file_id >= first_file_id && p.cur_file_id < old_next_file_id {
		p.cur_file_id += delta
	}
	p.next_file_id += delta
}

@[direct_array_access]
fn (mut p Parser) parallel_comptime_const_names(paths []string, start int, end int) map[string]bool {
	// This superset is only for prepass guard proofs. Full parser workers receive
	// ordered prefixes, so disabled and later declarations cannot enter their scope.
	mut names := map[string]bool{}
	for i in start .. end {
		path := paths[i]
		src := p.batch_source(i, path) or { continue }
		mut files := token.FileSet.new()
		file := files.add_file(path, src.len)
		mut s := scanner.new_scanner(p.prefs, .normal)
		s.init(file, src)
		mut module_name := ''
		if p.parses_ahead {
			// A file parsed ahead also names its modules: '' before its module line.
			names[comptime_ahead_module_prefix] = true
		}
		for {
			tok := scan_parallel_const_name_token(mut s)
			if tok == .eof { break }
			if tok == .key_module && s.scan() == .name {
				module_name = s.lit
				if p.parses_ahead {
					names[comptime_ahead_module_prefix + module_name] = true
				}
			} else if tok == .key_const {
				mut decls := []ComptimeConstPrepassDecl{}
				p.precollect_parallel_const_decl(mut s, module_name, mut decls)
				for decl in decls { names[decl.key] = true }
			}
		}
	}
	return names
}

// Only declaration keywords matter to the name superset. Preserve the scanner's
// handling of comments, directives, strings and interpolation; skip unrelated
// ASCII words whole so a suffix such as `some_const` cannot become a keyword.
@[direct_array_access]
fn scan_parallel_const_name_token(mut s scanner.Scanner) token.Token {
	for {
		if !s.in_str_incomplete && !s.in_str_inter {
			src := s.src
			src_len := src.len
			mut off := s.offset
			for off < src_len {
				class := const_name_skim_classes[src[off]]
				if class & skim_stop != 0 || (class & skim_quote_prefix != 0 && off + 1 < src_len
					&& (src[off + 1] == `'` || src[off + 1] == `"`)) {
					break
				}
				off++
				if class & skim_word != 0 {
					for off < src_len && const_name_skim_classes[src[off]] & skim_word != 0 {
						off++
					}
				}
			}
			s.offset = off
		}
		tok := s.scan()
		if tok in [.key_module, .key_const, .eof] {
			return tok
		}
	}
	return .eof
}

// batch_source returns the source of the file at `idx` of the parse batch,
// `path`: the one the batch read, or else the file read here.
fn (p &Parser) batch_source(idx int, path string) !string {
	if !isnil(p.batch_sources) {
		if source := p.batch_sources.source_at(idx) {
			return source
		}
	}
	return p.read_source_file(path)
}

@[direct_array_access]
fn (mut p Parser) precollect_parallel_comptime_consts(paths []string, start int, end int, mut decls []ComptimeConstPrepassDecl) {
	p.reset_prepass_line_file()
	defer {
		p.reset_prepass_line_file()
	}
	mut values := p.comptime_const_values.clone()
	for i in start .. end {
		path := paths[i]
		// The full parse records the structured I/O diagnostic. The prepass only
		// supplies ordered const snapshots and must not consume a failed read.
		src := p.batch_source(i, path) or { continue }
		if src.len == 0 {
			continue
		}
		mut file_set := token.FileSet.new()
		file := file_set.add_file(path, src.len)
		mut s := scanner.new_scanner(p.prefs, .normal)
		s.init(file, src)
		mut module_name := ''
		module_name = p.precollect_parallel_comptime_scope(mut s, src, path, module_name, false, true, mut values, mut decls)
	}
}

// Follow declaration-level comptime branches so only consts from the selected branch enter
// the ordered worker-prefix snapshots.
fn (mut p Parser) precollect_parallel_comptime_scope(mut s scanner.Scanner, src string, path string, module_name string, stop_at_rcbr bool, publish_values bool, mut values map[string]string, mut decls []ComptimeConstPrepassDecl) string {
	mut current_module := module_name
	mut has_pending_attrs := false
	mut pending_decl_disabled := false
	for {
		tok := s.scan()
		if tok == .eof {
			return current_module
		}
		if tok == .lcbr {
			skip_parallel_comptime_block(mut s)
			continue
		}
		if tok == .rcbr {
			if stop_at_rcbr {
				return current_module
			}
			continue
		}
		if tok == .dollar {
			saved_s := s
			comptime_kind := s.scan()
			if comptime_kind == .key_if {
				current_module = p.precollect_parallel_comptime_if(mut s, src, path, current_module, publish_values, mut values, mut decls)
				continue
			}
			if comptime_kind == .key_match {
				current_module = p.precollect_parallel_comptime_match(mut s, src, path, current_module, publish_values, mut values, mut decls)
				continue
			}
			s = saved_s
			continue
		}
		if tok == .attribute || tok == .lsbr {
			has_pending_attrs = true
			if !p.parallel_decl_attr_enabled(mut s, src, path, current_module) {
				pending_decl_disabled = true
			}
			continue
		}
		if has_pending_attrs {
			if tok == .semicolon || tok == .key_pub {
				continue
			}
			disabled := pending_decl_disabled
			has_pending_attrs = false
			pending_decl_disabled = false
			if tok == .key_const {
				if !disabled {
					p.precollect_parallel_const_decl_and_apply(mut s, current_module, publish_values, mut values, mut decls)
				}
				continue
			}
		}
		if tok == .key_module {
			if s.scan() == .name {
				current_module = s.lit
			}
			continue
		}
		if tok == .key_const {
			p.precollect_parallel_const_decl_and_apply(mut s, current_module, publish_values, mut values, mut decls)
		}
	}
	return current_module
}

fn (mut p Parser) precollect_parallel_const_decl_and_apply(mut s scanner.Scanner, module_name string, publish_values bool, mut values map[string]string, mut decls []ComptimeConstPrepassDecl) {
	start := decls.len
	p.precollect_parallel_const_decl(mut s, module_name, mut decls)
	if decls.len > start {
		if !publish_values {
			for i in start .. decls.len {
				decls[i] = ComptimeConstPrepassDecl{ ...decls[i], has_value: false }
			}
		}
		apply_parallel_comptime_const_decls(mut values, decls[start..])
	}
}

fn (mut p Parser) precollect_parallel_comptime_if(mut s scanner.Scanner, src string, path string, module_name string, publish_values bool, mut values map[string]string, mut decls []ComptimeConstPrepassDecl) string {
	mut current_module := module_name
	mut any_taken := false
	mut has_condition := true
	mut unresolved := false
	for {
		mut is_enabled := true
		mut condition_known := true
		if has_condition && any_taken {
			// A later branch of a chain with a taken one is skipped whatever its
			// condition says. Evaluating a `$pkgconfig` condition would ask pkg-config.
			skip_parallel_comptime_condition(mut s)
		} else if has_condition {
			if enabled := p.parallel_comptime_branch_enabled(mut s, src, path, current_module, values) {
				is_enabled = enabled
			} else {
				condition_known = false
			}
		}
		if !any_taken && !condition_known { unresolved = true }
		take_branch := !any_taken && is_enabled
		if !any_taken && unresolved && (!condition_known || is_enabled) {
			// Names remain declarations, but neither undecided arm can publish a value.
			current_module = p.precollect_parallel_comptime_scope(mut s, src, path, current_module, true, false, mut values, mut decls)
			if condition_known && is_enabled { any_taken = true }
		} else if !unresolved && take_branch {
			current_module = p.precollect_parallel_comptime_scope(mut s, src, path, current_module, true, publish_values, mut values, mut decls)
			any_taken = true
		} else {
			skip_parallel_comptime_block(mut s)
		}

		saved_s := s
		mut tok := s.scan()
		for tok == .semicolon {
			tok = s.scan()
		}
		if tok != .dollar || s.scan() != .key_else {
			s = saved_s
			return current_module
		}
		tok = s.scan()
		for tok == .semicolon {
			tok = s.scan()
		}
		if tok == .dollar {
			if s.scan() != .key_if {
				return current_module
			}
			has_condition = true
			continue
		}
		if tok == .key_if {
			has_condition = true
			continue
		}
		if tok != .lcbr {
			return current_module
		}
		has_condition = false
	}
	return current_module
}

// skip_parallel_comptime_condition moves past the condition of a branch, to the
// `{` of its block, as parallel_comptime_branch_enabled does.
fn skip_parallel_comptime_condition(mut s scanner.Scanner) {
	for {
		tok := s.scan()
		if tok == .eof || tok == .lcbr {
			return
		}
	}
}

fn (mut p Parser) parallel_comptime_branch_enabled(mut s scanner.Scanner, src string, path string, module_name string, values map[string]string) ?bool {
	mut cond := ''
	mut cond_start := s.offset
	mut prev := ''
	for {
		tok := s.scan()
		if tok == .eof {
			return false
		}
		if tok == .lcbr {
			break
		}
		if tok == .semicolon {
			continue
		}
		if cond.len == 0 {
			cond_start = s.pos
		}
		mut piece := parallel_comptime_prepass_token_text(tok, s, src)
		piece = p.resolve_parallel_comptime_prepass_at_token(piece, s.pos, src, path, module_name)
		if cond.len > 0 && comptime_cond_needs_space(prev, piece) {
			cond += ' '
		}
		cond += piece
		prev = piece
	}
	resolved := p.resolve_parallel_comptime_prepass_text(cond, cond_start, src, path, module_name, values, true)
	// The scanner prepass has no import bindings or string-expression AST.
	// Leave these declarations for the same proof used by the full parser.
	mut resolver := p.new_parallel_comptime_prepass_resolver(src, path, module_name)
	resolver.comptime_const_values = values.clone()
	// The superset of the const names of the batch and before it.
	resolver.comptime_string_consts = if !isnil(p.batch_sources) && p.batch_sources.has_const_names {
		if p.parses_ahead {
			p.batch_sources.ahead_const_names.clone()
		} else {
			p.batch_sources.const_names.clone()
		}
	} else {
		p.comptime_string_consts.clone()
	}
	if resolver.comptime_cond_references_unresolved_local(resolved) { return none }
	return p.eval_comptime_cond(resolved)
}

fn (mut p Parser) precollect_parallel_comptime_match(mut s scanner.Scanner, src string, path string, module_name string, publish_values bool, mut values map[string]string, mut decls []ComptimeConstPrepassDecl) string {
	mut current_module := module_name
	mut subject := ''
	mut subject_start := s.offset
	mut subject_is_literal := false
	mut subject_has_pseudo := false
	mut prev := ''
	for {
		tok := s.scan()
		if tok == .eof {
			return current_module
		}
		if tok == .lcbr {
			break
		}
		if tok == .semicolon {
			continue
		}
		mut piece := parallel_comptime_prepass_token_text(tok, s, src)
		if piece.starts_with('@') {
			subject_has_pseudo = true
		}
		piece = p.resolve_parallel_comptime_prepass_at_token(piece, s.pos, src, path, current_module)
		if subject.len == 0 {
			subject_start = s.pos
			subject_is_literal = tok in [.string, .char, .number, .key_true, .key_false]
		} else if comptime_cond_needs_space(prev, piece) {
			subject += ' '
		}
		subject += piece
		prev = piece
	}
	resolved_subject := p.resolve_parallel_comptime_prepass_text(subject, subject_start, src, path, current_module, values, false)
	subject_known := subject_is_literal || subject_has_pseudo || resolved_subject != subject
	mut matched := false
	for {
		mut tok := s.scan()
		for tok == .semicolon {
			tok = s.scan()
		}
		if tok == .eof || tok == .rcbr {
			return current_module
		}

		mut is_else := tok == .key_else
		if tok == .dollar {
			saved_s := s
			if s.scan() == .key_else {
				is_else = true
				tok = s.scan()
				for tok == .semicolon {
					tok = s.scan()
				}
			} else {
				s = saved_s
			}
		} else if is_else {
			tok = s.scan()
			for tok == .semicolon {
				tok = s.scan()
			}
		}

		mut pattern_matches := false
		if !is_else {
			mut pattern := ''
			mut pattern_start := s.pos
			mut pattern_prev := ''
			mut nested_depth := 0
			for {
				if tok == .lcbr && nested_depth == 0 {
					if pattern.len > 0 {
						resolved_pattern := p.resolve_parallel_comptime_prepass_text(pattern, pattern_start, src, path, current_module, values, false)
						if comptime_cond_value(resolved_pattern) == comptime_cond_value(resolved_subject) {
							pattern_matches = true
						}
					}
					break
				}
				if tok == .comma && nested_depth == 0 {
					resolved_pattern := p.resolve_parallel_comptime_prepass_text(pattern, pattern_start, src, path, current_module, values, false)
					if comptime_cond_value(resolved_pattern) == comptime_cond_value(resolved_subject) {
						pattern_matches = true
					}
					pattern = ''
					pattern_prev = ''
					tok = s.scan()
					pattern_start = s.pos
					continue
				}
				mut piece := parallel_comptime_prepass_token_text(tok, s, src)
				piece = p.resolve_parallel_comptime_prepass_at_token(piece, s.pos, src, path, current_module)
				if pattern.len > 0 && comptime_cond_needs_space(pattern_prev, piece) {
					pattern += ' '
				}
				pattern += piece
				pattern_prev = piece
				if tok == .lpar || tok == .lsbr {
					nested_depth++
				} else if (tok == .rpar || tok == .rsbr) && nested_depth > 0 {
					nested_depth--
				}
				tok = s.scan()
				if tok == .eof {
					return current_module
				}
			}
		} else if tok != .lcbr {
			return current_module
		}

		take_arm := subject_known && !matched && (is_else || pattern_matches)
		if !subject_known {
			current_module = p.precollect_parallel_comptime_scope(mut s, src, path, current_module, true, false, mut values, mut decls)
		} else if take_arm {
			current_module = p.precollect_parallel_comptime_scope(mut s, src, path, current_module, true, publish_values, mut values, mut decls)
			matched = true
		} else {
			skip_parallel_comptime_block(mut s)
		}
	}
	return current_module
}

fn (mut p Parser) resolve_parallel_comptime_prepass_text(text string, pos int, src string, path string, module_name string, values map[string]string, preserve_flags bool) string {
	mut resolver := p.new_parallel_comptime_prepass_resolver(src, path, module_name)
	resolver.tok_pos = pos
	resolver.comptime_const_values = values.clone()
	return resolver.resolve_comptime_cached_values(resolver.resolve_comptime_at_values(text), preserve_flags)
}

fn (mut p Parser) resolve_parallel_comptime_prepass_at_token(text string, pos int, src string, path string, module_name string) string {
	if !text.starts_with('@') {
		return text
	}
	mut resolver := p.new_parallel_comptime_prepass_resolver(src, path, module_name)
	return resolver.resolve_comptime_at_values_at(text, pos)
}

fn (mut p Parser) new_parallel_comptime_prepass_resolver(src string, path string, module_name string) &Parser {
	mut resolver := Parser.new(p.prefs)
	resolver.cur_file = path
	resolver.cur_module = module_name
	resolver.s.init(p.prepass_line_file(src, path), src)
	return resolver
}

// prepass_line_file returns the line table of `src` for the resolvers of a
// prepass. Every condition of a source used to index all of its lines anew;
// they only read the table, so one serves them all. The prepass drops it
// (reset_prepass_line_file) before the memory of its task is released.
fn (mut p Parser) prepass_line_file(src string, path string) &token.File {
	if !isnil(p.prepass_lines.file) && p.prepass_lines.src == voidptr(src.str)
		&& p.prepass_lines.len == src.len && p.prepass_lines.path == path {
		return p.prepass_lines.file
	}
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file(path, src.len)
	// This temporary file is only used for pseudo-variable positions. The full
	// parser hashes the source once when it creates the file retained by the AST.
	for i, c in src {
		if c == `\n` {
			file.add_line(i + 1)
		}
	}
	p.prepass_lines = PrepassLineFile{
		src:  voidptr(src.str)
		len:  src.len
		path: path
		file: file
	}
	return file
}

fn (mut p Parser) reset_prepass_line_file() {
	p.prepass_lines = PrepassLineFile{}
}

fn parallel_comptime_prepass_token_text(tok token.Token, s &scanner.Scanner, src string) string {
	if tok == .string || tok == .char {
		return comptime_cond_string_token_text(s.lit)
	}
	if s.pos >= 0 && s.offset <= src.len && s.pos < s.offset {
		return src[s.pos..s.offset]
	}
	return s.lit
}

@[direct_array_access]
fn skip_parallel_comptime_block(mut s scanner.Scanner) {
	mut depth := 1
	for depth > 0 {
		// Only block boundaries matter in a skipped declaration body. Let the
		// scanner handle comments, directives and quoted/interpolated text, but
		// avoid classifying every identifier and operator in the body twice.
		if !s.in_str_incomplete && !s.in_str_inter {
			src := s.src
			src_len := src.len
			mut off := s.offset
			for off < src_len {
				class := comptime_block_skim_classes[src[off]]
				if class == skim_stop || (class == skim_quote_prefix && off + 1 < src_len
					&& (src[off + 1] == `'` || src[off + 1] == `"`)) {
					break
				}
				off++
			}
			s.offset = off
		}
		tok := s.scan()
		if tok == .eof {
			return
		}
		if tok == .lcbr {
			depth++
		} else if tok == .rcbr {
			depth--
		}
	}
}

fn (mut p Parser) parallel_decl_attr_enabled(mut s scanner.Scanner, src string, path string, module_name string) bool {
	first := s.scan()
	if first != .key_if {
		mut bracket_depth := if first == .lsbr || first == .attribute { 1 } else { 0 }
		if first == .rsbr || first == .eof {
			return true
		}
		for {
			tok := s.scan()
			if tok == .eof {
				return true
			}
			if tok == .lsbr || tok == .attribute {
				bracket_depth++
			} else if tok == .rsbr {
				if bracket_depth == 0 {
					return true
				}
				bracket_depth--
			}
		}
	}
	mut cond := ''
	mut cond_start := s.offset
	mut bracket_depth := 0
	mut prev := ''
	for {
		tok := s.scan()
		if tok == .eof {
			break
		}
		if tok == .lsbr || tok == .attribute {
			bracket_depth++
		} else if tok == .rsbr {
			if bracket_depth == 0 {
				break
			}
			bracket_depth--
		}
		if tok == .semicolon {
			continue
		}
		mut piece := parallel_comptime_prepass_token_text(tok, s, src)
		piece = p.resolve_parallel_comptime_prepass_at_token(piece, s.pos, src, path, module_name)
		if cond.len == 0 {
			cond_start = s.pos
		} else if comptime_cond_needs_space(prev, piece) {
			cond += ' '
		}
		cond += piece
		prev = piece
	}
	if !cond.contains('@') {
		return p.eval_comptime_cond(cond)
	}
	mut resolver := p.new_parallel_comptime_prepass_resolver(src, path, module_name)
	resolver.tok_pos = cond_start
	return resolver.eval_comptime_cond(resolver.resolve_comptime_at_values(cond))
}

fn (mut p Parser) precollect_parallel_const_decl(mut s scanner.Scanner, module_name string, mut decls []ComptimeConstPrepassDecl) {
	mut tok := s.scan()
	grouped := tok == .lpar
	if grouped {
		tok = s.scan()
	}
	for tok != .eof {
		for tok == .semicolon {
			tok = s.scan()
		}
		if grouped && tok == .rpar {
			return
		}
		if tok != .name {
			return
		}
		name := s.lit
		tok = s.scan()
		if tok != .assign {
			return
		}
		mut value_tokens := []ComptimeConstPrepassToken{}
		mut paren_depth := 0
		mut bracket_depth := 0
		mut brace_depth := 0
		mut closed_group := false
		for {
			before_tok := s
			tok = s.scan()
			if tok == .eof {
				break
			}
			if tok == .semicolon && paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 {
				break
			}
			if tok == .rcbr && paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 {
				s = before_tok
				break
			}
			if tok == .rpar {
				if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 && grouped {
					closed_group = true
					break
				}
				if paren_depth > 0 {
					paren_depth--
				}
			} else if tok == .lpar {
				paren_depth++
			} else if tok == .lsbr {
				bracket_depth++
			} else if tok == .rsbr && bracket_depth > 0 {
				bracket_depth--
			} else if tok == .lcbr {
				brace_depth++
			} else if tok == .rcbr && brace_depth > 0 {
				brace_depth--
			}
			value_tokens << ComptimeConstPrepassToken{
				tok: tok
				lit: s.lit
			}
		}
		value := p.parallel_comptime_const_value(value_tokens)
		decls << ComptimeConstPrepassDecl{
			key:       comptime_const_value_key(module_name, name)
			value:     value or { '' }
			has_value: value != none
		}
		if !grouped || closed_group || tok == .eof {
			return
		}
		tok = s.scan()
	}
}

// parallel_number_arm_end recognizes a braced number, optionally negated.
// A negative number in the skipped arm need not prevent folding the other arm.
fn parallel_number_arm_end(tokens []ComptimeConstPrepassToken, start int) ?int {
	if start + 2 >= tokens.len || tokens[start].tok != .lcbr {
		return none
	}
	number := if tokens[start + 1].tok == .minus { start + 2 } else { start + 1 }
	if number + 1 >= tokens.len || tokens[number].tok != .number || tokens[number + 1].tok != .rcbr {
		return none
	}
	return number + 2
}

fn (p &Parser) parallel_comptime_const_value(tokens []ComptimeConstPrepassToken) ?string {
	mut start := 0
	mut end := tokens.len
	for end - start >= 2 && tokens[start].tok == .lpar && tokens[end - 1].tok == .rpar {
		start++
		end--
	}
	// The full parser selects target-dependent $if expressions before recording
	// const values. Missing even one of them invalidates the entire batch ahead.
	if end - start >= 11 && tokens[start].tok == .dollar && tokens[start + 1].tok == .key_if
		&& tokens[start + 2].tok == .name && !p.prefs.preserve_comptime_conditionals && !p.prefs.is_fmt {
		flag := tokens[start + 2].lit
		if !pref.comptime_flag_is_target_dependent(flag) || !p.comptime_cond_name_is_flag(flag, flag, flag.len) {
			return none
		}
		then_end := parallel_number_arm_end(tokens, start + 3)?
		if then_end + 2 >= end || tokens[then_end].tok != .dollar || tokens[then_end + 1].tok != .key_else
			|| parallel_number_arm_end(tokens, then_end + 2)? != end {
			return none
		}
		// The full parser records a number literal but not a unary minus.
		if pref.comptime_flag_value(p.prefs, flag) {
			start += 4
			end = then_end - 1
		} else {
			start = then_end + 3
			end--
		}
	}
	if end - start != 1 {
		return none
	}
	t := tokens[start]
	return match t.tok {
		.number {
			t.lit
		}
		.key_true {
			'true'
		}
		.key_false {
			'false'
		}
		.char {
			'`${t.lit}`'
		}
		.string {
			comptime_cond_quoted_string(strip_quotes(t.lit))
		}
		.name {
			comptime_const_prepass_alias_prefix + t.lit
		}
		else {
			none
		}
	}
}

fn apply_parallel_comptime_const_decls(mut values map[string]string, decls []ComptimeConstPrepassDecl) {
	for decl in decls {
		if !decl.has_value { continue }
		if !decl.value.starts_with(comptime_const_prepass_alias_prefix) {
			values[decl.key] = decl.value
			continue
		}
		alias_name := decl.value[comptime_const_prepass_alias_prefix.len..]
		module_name := decl.key.all_before('\n')
		module_key := comptime_const_value_key(module_name, alias_name)
		builtin_key := comptime_const_value_key('builtin', alias_name)
		if resolved := values[module_key] {
			values[decl.key] = resolved
		} else if resolved := values[builtin_key] {
			values[decl.key] = resolved
		}
	}
}

// merge_parsed_worker appends a finished worker's parsed output to the master
// AST. Worker node ids and children offsets are 0-based (the worker started
// from an empty FlatAst), so every node-id reference moves by the master's
// node count and every children_start by the master's children count at merge
// time. Negative child slots (flat.empty_node sentinels) are left untouched.
struct PendingSourceFile {
	file_id int
	file    &token.File // the worker's, which the master clones
	// The text of the file, when its worker kept it (Parser.keep_source_texts).
	text     string
	has_text bool
	// The text is in the worker's arena, not a buffer that the batch keeps.
	clone_text bool
}

struct ParseMergeCopyArgs {
	master       voidptr
	worker       voidptr
	node_offset  int
	child_offset int
	has_scope    bool
	// The sources that the worker parsed: the files at [batch_start, batch_end)
	// of `batch` (&BatchSources).
	batch       voidptr
	batch_start int
	batch_end   int
mut:
	miss_nodes    []int
	pending_files []PendingSourceFile
}

// MergeTextProbeArgs is the task of probe_worker_texts_thread.
struct MergeTextProbeArgs {
	master voidptr // &Parser
	worker voidptr // &Parser
mut:
	missing []bool
}

// probe_worker_texts_thread marks the texts of one worker's table that the
// master's text table does not hold. Nothing writes the master table while the
// probes run.
@[direct_array_access]
fn probe_worker_texts_thread(arg voidptr) voidptr {
	mut probe := unsafe { &MergeTextProbeArgs(arg) }
	p := unsafe { &Parser(probe.master) }
	w := unsafe { &Parser(probe.worker) }
	for i, value in w.a.text_values {
		if value !in p.a.text_ids {
			probe.missing[i] = true
		}
	}
	return unsafe { nil }
}

fn new_parse_merge_text_cache() &flat.TextProbeCache {
	return flat.new_text_probe_cache()
}

// parse_merge_copy_thread copies one worker's nodes/children into the master
// arrays at precomputed offsets, applying the same id relocations as the
// serial merge. Chunks write disjoint master ranges, so the copies run
// concurrently; string payloads stay in the worker scopes until the serial
// intern pass rebinds them.
@[direct_array_access]
fn parse_merge_copy_thread(arg voidptr) voidptr {
	mut ma := unsafe { &ParseMergeCopyArgs(arg) }
	mut p := unsafe { &Parser(ma.master) }
	mut w := unsafe { &Parser(ma.worker) }
	node_shift := ma.node_offset
	child_shift := i32(ma.child_offset)
	for k in 0 .. w.a.children.len {
		cid := w.a.children[k]
		p.a.children[ma.child_offset + k] = if int(cid) >= 0 {
			flat.NodeId(int(cid) + node_shift)
		} else {
			cid
		}
	}
	// A scoped worker left a cache in its arena, which is released after the
	// merge: one allocated here would stay in this pool thread's arena for good.
	mut value_cache := w.merge_text_cache
	owns_value_cache := isnil(value_cache)
	if owns_value_cache {
		value_cache = new_parse_merge_text_cache()
	} else {
		value_cache.reset()
	}
	defer {
		if owns_value_cache {
			// Only the buffers are owned here; their strings borrow the master AST.
			unsafe {
				free(value_cache)
			}
		}
	}
	for k in 0 .. w.a.nodes.len {
		mut node := w.a.nodes[k]
		if node.children_count != 0 {
			node.children_start += child_shift
		}
		node.typ = shift_inferred_type_id(node.typ, node_shift)
		node.source_value = shift_inferred_type_id(node.source_value, node_shift)
		node.value = shift_inferred_value(node.kind, node.value, node_shift)
		// Declaration attributes are linked by an internal directive whose value
		// embeds the worker-local declaration id; relocate it like a child id.
		if node.kind == .directive && node.value.starts_with('@attributes:') {
			local_id := node.value['@attributes:'.len..].int()
			node.value = '@attributes:${local_id + node_shift}'
		}
		// Probe-intern against the (currently frozen) master text table: hits
		// are rebound here; missing texts go to the ordered serial tail so the
		// canonical table's insertion order matches the serial merge.
		mut all_hit := true
		node.value, all_hit = p.a.probe_text_ptr_cached(node.value, mut value_cache.ptrs, mut value_cache.values)
		// A payload belongs to the retiring parser scope, and the ordered tail rebuilds
		// it on the master. One rebuilt here would be in this pool thread's arena,
		// which the thread releases when the pool stops after C generation, while the
		// tree still names the payload.
		if node.generic_params().len > 0 || node.enum_backing_type_id() != 0
			|| node.debugger_value_type_ids().len > 0 || node.has_lowered_type_metadata()
			|| (node.kind == .type_decl && node.integer_range() != '') {
			all_hit = false
		}
		if !all_hit {
			ma.miss_nodes << node_shift + k
		}
		p.a.nodes[node_shift + k] = node
	}
	unsafe {
		// Ownership of the copied elements moved to the master.
		w.a.children.len = 0
		w.a.nodes.len = 0
	}
	if ma.has_scope {
		// List the diagnostic line tables that leave the scoped worker. The master
		// clones them while the worker still owns them: a clone made here would be in
		// this pool thread's arena, which does not last as long as the tree.
		// A source file does not necessarily have a matching source buffer:
		// template parsing stores the generated V source separately from the
		// real template file registered for diagnostic remapping.
		mut batch := unsafe { &BatchSources(ma.batch) }
		for file_id, file in w.a.source_files {
			// The text goes with the line table: both leave the worker's arena.
			// The text of a file is the buffer that the batch read, which the batch
			// then leaves to the table of kept texts; any other text (a template's
			// generated source, a file read by the worker) is in the arena and copied.
			has_text := file_id in w.a.source_texts
			mut text := ''
			mut clone_text := false
			if has_text {
				text = w.a.source_texts[file_id]
				clone_text = isnil(batch) || !batch.keep_text(text, ma.batch_start, ma.batch_end)
			}
			ma.pending_files << PendingSourceFile{
				file_id:    file_id
				file:       file
				text:       text
				has_text:   has_text
				clone_text: clone_text
			}
		}
	}
	return unsafe { nil }
}

fn clone_parser_source_file(file &token.File) &token.File {
	return file.clone_index()
}

fn par_parse_merge_enabled() bool {
	return os.getenv('V3_NO_PAR_PARSE_MERGE') == ''
}

// merge_parsed_workers_parallel is the pooled equivalent of the ordered
// merge_parsed_worker loop: the node/children copies land in precomputed
// disjoint ranges across the pool, then the order-sensitive tail (interning,
// exports, diagnostics) runs serially in chunk order exactly like the serial
// merge.
@[direct_array_access]
fn (mut p Parser) merge_parsed_workers_parallel(mut parser_workers []&Parser, mut starts []int, bounds []int, mut args []ParseChunkArgs) {
	thread_count := parser_workers.len
	base_nodes := p.a.nodes.len
	base_children := p.a.children.len
	mut node_offsets := []int{len: thread_count + 1}
	mut child_offsets := []int{len: thread_count + 1}
	node_offsets[0] = base_nodes
	child_offsets[0] = base_children
	for ci in 0 .. thread_count {
		node_offsets[ci + 1] = node_offsets[ci] + parser_workers[ci].a.nodes.len
		child_offsets[ci + 1] = child_offsets[ci] + parser_workers[ci].a.children.len
	}
	// Each worker has already interned its node payloads in source order. Merge
	// those unique tables once, in chunk order, so the copy threads can rebind
	// every payload without leaving a serial per-node miss pass behind. The pool
	// first marks the texts the master table lacks; a text it holds already
	// stays as it is, so only the marked ones go through the ordered inserts.
	pmsw := time.new_stopwatch()
	mut probes := []MergeTextProbeArgs{cap: thread_count}
	for worker in parser_workers {
		probes << MergeTextProbeArgs{
			master:  voidptr(p)
			worker:  voidptr(worker)
			missing: []bool{len: worker.a.text_count()}
		}
	}
	mut probe_tasks := []workers.Task{cap: thread_count}
	for ci in 0 .. thread_count {
		probe_tasks << workers.Task{
			run:        probe_worker_texts_thread
			arg:        unsafe { voidptr(&probes[ci]) }
			force_sync: ci == 0
		}
	}
	p.a.worker_pool.run(probe_tasks)
	pm_probe_us := pmsw.elapsed().microseconds()
	mut text_headroom := 0
	for probe in probes {
		for missing in probe.missing {
			if missing {
				text_headroom++
			}
		}
	}
	p.a.reserve_transform_texts(text_headroom)
	for ci, worker in parser_workers {
		missing := probes[ci].missing
		for i, value in worker.a.text_values {
			if missing[i] {
				p.a.intern_text(value)
			}
		}
	}
	pm_intern_us := pmsw.elapsed().microseconds()
	unsafe {
		p.a.nodes.grow_len(node_offsets[thread_count] - base_nodes)
		p.a.children.grow_len(child_offsets[thread_count] - base_children)
	}
	mut margs := []ParseMergeCopyArgs{cap: thread_count}
	for ci in 0 .. thread_count {
		margs << ParseMergeCopyArgs{
			master:       voidptr(p)
			worker:       voidptr(parser_workers[ci])
			node_offset:  node_offsets[ci]
			child_offset: child_offsets[ci]
			has_scope:    args[ci + 1].scope != unsafe { nil }
			batch:        args[ci + 1].batch
			batch_start:  args[ci + 1].start
			batch_end:    args[ci + 1].end
			miss_nodes:   []int{cap: 4096}
		}
	}
	mut tasks := []workers.Task{cap: thread_count}
	for ci in 0 .. thread_count {
		tasks << workers.Task{
			run:        parse_merge_copy_thread
			arg:        unsafe { voidptr(&margs[ci]) }
			force_sync: ci == 0
		}
	}
	p.a.worker_pool.run(tasks)
	pm_copy_us := pmsw.elapsed().microseconds()
	// One cache serves every chunk of every merge: the texts that it maps stay
	// where they are until the worker arenas are released below.
	if isnil(p.merge_text_cache) {
		p.merge_text_cache = flat.new_text_probe_cache()
	} else {
		p.merge_text_cache.reset()
	}
	for ci in 0 .. thread_count {
		p.a.intern_node_texts_at_cached(margs[ci].miss_nodes, mut p.merge_text_cache)
		p.merge_parsed_worker_bookkeeping(mut *parser_workers[ci], mut starts, bounds[ci + 1], bounds[ci + 2], args[ci + 1].scope, node_offsets[ci], margs[ci].pending_files, margs[ci].has_scope)
	}
	pm_tail_us := pmsw.elapsed().microseconds()
	// Unmapping the worker arenas is most of the merge when done in a row; the
	// pool releases them side by side.
	mut free_tasks := []workers.Task{cap: thread_count}
	for ci in 0 .. thread_count {
		if args[ci + 1].scope != unsafe { nil } {
			free_tasks << workers.Task{
				run:        parser_worker_scope_free_thread
				arg:        args[ci + 1].scope
				force_sync: free_tasks.len == 0
			}
		}
	}
	p.a.worker_pool.run(free_tasks)
	if p.prefs.verbose {
		pm_free_us := pmsw.elapsed().microseconds()
		p.timing_profile('  [ttime]     pm probe ${f64(pm_probe_us) / 1000.0:.2f} ms, intern ${f64(pm_intern_us - pm_probe_us) / 1000.0:.2f} ms (texts: ${text_headroom}), copy ${f64(pm_copy_us - pm_intern_us) / 1000.0:.2f} ms, tail ${f64(pm_tail_us - pm_copy_us) / 1000.0:.2f} ms, free ${f64(pm_free_us - pm_tail_us) / 1000.0:.2f} ms (chunks: ${thread_count})')
	}
}

fn parser_worker_scope_free_thread(scope voidptr) voidptr {
	parser_worker_scope_free(scope)
	return unsafe { nil }
}

fn (mut p Parser) merge_parsed_worker(mut w Parser, mut starts []int, chunk_start int, chunk_end int, worker_scope voidptr) {
	node_shift := p.a.nodes.len
	child_shift := i32(p.a.children.len)
	new_children := w.a.children.len
	if new_children > 0 {
		old_len := p.a.children.len
		unsafe {
			p.a.children.grow_len(new_children)
			vmemcpy(&p.a.children[old_len], &w.a.children[0], new_children * int(sizeof(flat.NodeId)))
			// Ownership of the copied elements moved to the master.
			w.a.children.len = 0
		}
		for k in old_len .. p.a.children.len {
			cid := p.a.children[k]
			if int(cid) >= 0 {
				p.a.children[k] = flat.NodeId(int(cid) + node_shift)
			}
		}
	}
	new_nodes := w.a.nodes.len
	if new_nodes > 0 {
		for k in 0 .. new_nodes {
			if w.a.nodes[k].children_count != 0 {
				w.a.nodes[k].children_start += child_shift
			}
		}
		nodes_old_len := p.a.nodes.len
		unsafe {
			p.a.nodes.grow_len(new_nodes)
			vmemcpy(&p.a.nodes[nodes_old_len], &w.a.nodes[0], new_nodes * int(sizeof(flat.Node)))
			// flat.Node owns strings/slices. Zero the source length after the raw
			// move so only the master owns and eventually releases those payloads.
			w.a.nodes.len = 0
		}
		for k in nodes_old_len .. p.a.nodes.len {
			p.a.nodes[k].typ = shift_inferred_type_id(p.a.nodes[k].typ, node_shift)
			p.a.nodes[k].source_value = shift_inferred_type_id(p.a.nodes[k].source_value,
				node_shift)
			p.a.nodes[k].value = shift_inferred_value(p.a.nodes[k].kind, p.a.nodes[k].value,
				node_shift)
			// Declaration attributes are linked by an internal directive whose value embeds the
			// worker-local declaration id. Relocate that id just like child NodeId references.
			if p.a.nodes[k].kind == .directive && p.a.nodes[k].value.starts_with('@attributes:') {
				local_id := p.a.nodes[k].value['@attributes:'.len..].int()
				unsafe {
					mut node := &p.a.nodes[k]
					node.value = '@attributes:${local_id + node_shift}'
				}
			}
		}
	}
	p.merge_parsed_worker_tail(mut w, mut starts, chunk_start, chunk_end, worker_scope, node_shift, p.a.nodes.len)
}

// merge_parsed_worker_tail runs the serial per-chunk bookkeeping that follows
// the node/children copy: text interning (order-sensitive — canonical table
// ids must match the serial merge), starts relocation and export/diagnostic
// merging. node_end bounds the intern range so the parallel merge (where all
// chunks are already present in the master arrays) interns only this chunk.
fn (mut p Parser) merge_parsed_worker_tail(mut w Parser, mut starts []int, chunk_start int, chunk_end int, worker_scope voidptr, node_shift int, node_end int) {
	// Worker text tables are private. Rebind every moved payload to the
	// master's compilation-wide canonical text table before the worker dies.
	p.a.intern_node_texts_range(node_shift, node_end)
	p.merge_parsed_worker_bookkeeping(mut w, mut starts, chunk_start, chunk_end, worker_scope, node_shift, [], false)
}

@[direct_array_access]
fn (mut p Parser) merge_parsed_worker_bookkeeping(mut w Parser, mut starts []int, chunk_start int, chunk_end int, worker_scope voidptr, node_shift int, pending_files []PendingSourceFile, use_pending bool) {
	// Per-file region starts move by the merge offset.
	for i in chunk_start .. chunk_end {
		starts[i] += node_shift
	}
	for fid in w.a.file_node_ids {
		p.a.file_node_ids << fid + node_shift
	}
	unsafe {
		w.a.file_node_ids.len = 0
	}
	p.a.file_index_incomplete = p.a.file_index_incomplete || w.a.file_index_incomplete
	p.a.debugger_stmts += w.a.debugger_stmts
	p.a.has_vsh_source = p.a.has_vsh_source || w.a.has_vsh_source
	if w.a.raw_vsh_file != '' {
		p.a.raw_vsh_file = w.a.raw_vsh_file
	}
	// The worker validated its exports against its own files only; revalidate
	// them here against disabled fns accumulated from earlier chunks, exactly
	// like the serial parse where register_pending_export sees every previously
	// parsed file. The worker's own disabled marks are folded in afterwards, so
	// a disable in a later file keeps earlier exports — matching the serial
	// order-dependent behavior.
	for rec in w.export_records {
		if rec.name in p.a.disabled_fns || rec.qname in p.a.disabled_fns {
			continue
		}
		_, qname := p.a.intern_text(rec.qname)
		_, value := p.a.intern_text(rec.value)
		p.a.export_fn_names[qname] = value
	}
	for name, disabled in w.a.disabled_fns {
		if disabled {
			_, canonical := p.a.intern_text(name)
			p.a.disabled_fns[canonical] = true
		}
	}
	for key, skipped in w.a.comptime_skipped_names {
		if skipped {
			// The key holds the file name and a source offset, neither of which
			// `remap_worker_file_ids` touches, so it carries over as it is.
			_, canonical := p.a.intern_text(key)
			p.a.comptime_skipped_names[canonical] = true
		}
	}
	for key, skipped in w.a.comptime_skipped_read_names {
		if skipped {
			_, canonical := p.a.intern_text(key)
			p.a.comptime_skipped_read_names[canonical] = true
		}
	}
	for key, skipped in w.a.comptime_skipped_decl_names {
		if skipped {
			_, canonical := p.a.intern_text(key)
			p.a.comptime_skipped_decl_names[canonical] = true
		}
	}
	for key, skipped in w.a.comptime_skipped_qualifiers {
		if skipped {
			_, canonical := p.a.intern_text(key)
			p.a.comptime_skipped_qualifiers[canonical] = true
		}
	}
	for key, skipped in w.a.comptime_skipped_goto_labels {
		if skipped {
			_, canonical := p.a.intern_text(key)
			p.a.comptime_skipped_goto_labels[canonical] = true
		}
	}
	for type_id, is_contextual in w.a.contextual_anon_struct_types {
		if is_contextual {
			p.a.contextual_anon_struct_types[type_id] = true
		}
	}
	for type_id, is_synthesized in w.a.synthesized_anon_struct_types {
		if is_synthesized {
			p.a.synthesized_anon_struct_types[type_id] = true
		}
	}
	for name, is_noreturn in w.a.noreturn_fns {
		if is_noreturn {
			_, canonical := p.a.intern_text(name)
			p.a.noreturn_fns[canonical] = true
		}
	}
	for diagnostic in w.diagnostics {
		p.append_diagnostic(Diagnostic{
			file:           diagnostic.file.clone()
			pos:            diagnostic.pos
			line:           diagnostic.line
			column:         diagnostic.column
			message:        diagnostic.message.clone()
			severity:       diagnostic.severity.clone()
			details:        diagnostic.details.clone()
			detail_pos:     diagnostic.detail_pos
			detail_message: diagnostic.detail_message.clone()
		})
	}
	for key, req in w.template_requests {
		if key !in p.template_requests {
			p.template_requests[key.clone()] = TemplateRequest{
				path:    req.path.clone()
				mode:    req.mode
				fn_name: req.fn_name.clone()
			}
		}
	}
	for key, diagnostic in w.deferred_header_diagnostics {
		if key !in p.reported_template_diagnostics {
			p.reported_template_diagnostics[key.clone()] = true
			p.deferred_header_diagnostics[key.clone()] = TemplateDiagnostic{
				path:    diagnostic.path.clone()
				line:    diagnostic.line
				start:   diagnostic.start
				end:     diagnostic.end
				message: diagnostic.message.clone()
			}
		}
	}
	for key, _ in w.reported_template_diagnostics {
		if key !in p.reported_template_diagnostics {
			p.reported_template_diagnostics[key.clone()] = true
		}
	}
	for file_id, call_site in w.a.template_call_sites {
		p.a.template_call_sites[file_id] = call_site
	}
	for file_id, action in w.a.template_actions {
		_, canonical := p.a.intern_text(action)
		p.a.template_actions[file_id] = canonical
	}
	if use_pending {
		// The copy thread listed the line tables and texts to keep; the copies
		// belong to the master's arena.
		for pf in pending_files {
			p.a.source_files[pf.file_id] = clone_parser_source_file(pf.file)
			if pf.has_text {
				p.a.source_texts[pf.file_id] = if pf.clone_text { pf.text.clone() } else { pf.text }
			}
		}
	} else if worker_scope == unsafe { nil } {
		for source in w.a.source_buffers {
			p.a.source_buffers << source
		}
		unsafe {
			// The string headers moved to the master AST. The worker must no longer
			// release the storage referenced by them.
			w.a.source_buffers.len = 0
		}
		for file_id, file in w.a.source_files {
			p.a.source_files[file_id] = file
		}
		for file_id, text in w.a.source_texts {
			p.a.source_texts[file_id] = text
		}
	} else {
		// Node and metadata text has already been promoted into the master text
		// table. Keep only the compact line indexes needed by diagnostics and let
		// the much larger worker source buffers die with the task arena.
		for file_id, file in w.a.source_files {
			p.a.source_files[file_id] = clone_parser_source_file(file)
		}
		for file_id, text in w.a.source_texts {
			p.a.source_texts[file_id] = text.clone()
		}
	}
	for key, value in w.comptime_const_values {
		if key !in p.comptime_const_values {
			p.comptime_const_values[key.clone()] = value.clone()
		}
	}
	for key, value in w.comptime_string_consts {
		// Every entry is `true`; most come from the prefix that the master holds.
		if key !in p.comptime_string_consts {
			p.comptime_string_consts[key.clone()] = value
		}
	}
	p.parsed_v_files += w.parsed_v_files
	for path in w.parsed_v_file_paths {
		p.parsed_v_file_paths << path.clone()
	}
	p.parsed_v_header_files += w.parsed_v_header_files
	for path in w.parsed_v_header_file_paths {
		p.parsed_v_header_file_paths << path.clone()
	}
}

// parse_job_count caps the worker count by the runtime job count, a fixed
// ceiling and the file count.
fn parse_job_count(n_runtime_jobs int, n_files int) int {
	if n_runtime_jobs <= 0 || n_files <= 0 {
		return 0
	}
	mut n := n_runtime_jobs
	if n > max_parallel_parse_jobs {
		n = max_parallel_parse_jobs
	}
	if n > n_files {
		n = n_files
	}
	return n
}

// parse_chunk_bounds_isolating is parse_chunk_bounds with every large file in a
// chunk of its own. One thread parses a file, so the largest files decide how
// long the pool runs: alone in their chunks they are the largest tasks, which
// the queue starts first, instead of waiting behind the smaller files that
// happen to precede them in a balanced range. The runs of files between them
// are split by the same byte target.
@[direct_array_access]
fn parse_chunk_bounds_isolating(sizes []i64, n int, target i64) []int {
	large := target / 2 + 1
	mut bounds := []int{cap: 2 * n + 2}
	bounds << 0
	mut acc := i64(0)
	for i in 0 .. sizes.len {
		size := sizes[i] + 1
		if size >= large {
			if acc > 0 {
				bounds << i
			}
			bounds << i + 1
			acc = 0
			continue
		}
		if acc > 0 && acc + size > target {
			bounds << i
			acc = 0
		}
		acc += size
	}
	if acc > 0 {
		bounds << sizes.len
	}
	if bounds.len - 1 > max_parallel_parse_isolated_chunks {
		return parse_chunk_bounds(sizes, n)
	}
	return bounds
}

// parse_chunk_bounds splits the file list into n contiguous ranges of roughly
// equal source byte count (parse time tracks source size closely). Contiguity
// in input order is required so the ordered merge reproduces the serial layout.
@[direct_array_access]
fn parse_chunk_bounds(sizes []i64, n int) []int {
	mut total := i64(0)
	for size in sizes {
		total += size + 1
	}
	mut bounds := []int{cap: n + 1}
	bounds << 0
	mut acc := i64(0)
	mut chunk := 1
	for i in 0 .. sizes.len {
		acc += sizes[i] + 1
		if chunk < n && acc >= total * i64(chunk) / i64(n) {
			bounds << i + 1
			chunk++
		}
	}
	for bounds.len < n + 1 {
		bounds << sizes.len
	}
	return bounds
}
