module transform

import os
import runtime
import sync
import time
import v.flat { NodeId, Node }
import v.types
import v.workers

// Parallel function-body transform. Each worker transforms a disjoint set of
// closure-free functions on its own cloned AST + forked TypeChecker, and the
// master folds the results back together in a fixed order so the build stays
// deterministic.

const min_parallel_transform_items = 256
const max_parallel_transform_jobs = 7
// Every self-host helper owns a full base-AST clone. Seven lanes keep the
// production compiler build below 4 GB while retaining useful parallelism.
const max_selfhost_transform_jobs = 7
// Every growable lane clones the base AST, so the lane count is also a memory
// decision. Bound the combined clone size instead of trusting the lane cap
// alone: a bigger program on the same machine then keeps its memory ceiling.
const selfhost_transform_clone_budget_bytes = u64(2_600_000_000)
// The threads of the interface boxing scan share the AST but each has its own checker context. Eight
// keep a large build below the ordinary memory ceiling.
const max_shared_transform_jobs = 8
// The shared transform of a compiler build uses bounded batches and can fill more cores without
// cloning the base AST.
const max_shared_selfhost_transform_jobs = 18
// One chunk per lane bounds the number of private worker views kept until merge.
const shared_transform_chunks_per_job = 1
const max_parallel_monomorph_jobs = 18
// User builds keep bounded specialization batches. Use the host's wider pool
// for those batches now that each batch releases its scratch before the next.
const default_bounded_monomorph_jobs = 8
// Recycle scratch arenas throughout large self-hosting transforms.
const scoped_transform_batches = 16
const scoped_selfhost_transform_batches = 4
const scoped_transform_max_batch_items = 2048
// Helpers rewind one scratch arena per batch, so the transform peak holds every
// helper's largest batch at once. Large chunks use more, smaller
// batches; each batch stays big enough that its fork and publication are cheap.
const shared_helper_transform_batches = 64
const shared_helper_min_batch_cost = 2048
// The caller transforms the first chunk itself and also publishes each of its
// batches into the master state, which made it the last chunk to finish. Give it
// a smaller share of the work than every helper.
const shared_master_chunk_share_percent = 85
// A compiler build cuts the chunks, taken one after the other, into pieces that
// the threads pull from one queue: equal chunks do not finish together on cores
// of unequal speed or on a loaded host, and the threads that were done then
// idled until the last chunk ended. A piece holds 2/5 of an even share of the
// work that is left when it starts, so that a thread several times slower than
// the others still finishes its piece with them, and never less than about two
// scratch batches. The caller's own first piece is a small one: the caller forks
// the helpers before it and merges them after it.
// Reserve one largest-function margin per piece without starving the cost shares.
// Sizing for six jobs yields about 75 pieces for a compiler build, enough for
// all 18 workers. Finer pieces force hundreds of functions back to serial lowering.
const shared_piece_sizing_jobs = 6
const shared_piece_share_num = 2
const shared_piece_share_den = 5
const shared_piece_min_cost = 8192
const shared_first_piece_job_fraction = 8
// No piece is larger than this fraction of one job's even share of all the work.
// The caller merges helpers in piece order, so the oldest unfinished piece holds
// back every finished one after it: on a slow core a larger piece kept most of
// the merge waiting until the pool had nothing left to run beside it.
const shared_piece_max_job_fraction = 6
// When every piece has finished, the caller still merges this many helpers
// itself; a longer backlog goes to the join, which moves regions on the pool.
const shared_piece_inline_backlog = 6
// An append region is a share of the pool by cost, and what a few functions
// append varies far more around the average than what a whole chunk appends. A
// piece's region therefore counts this much cost on top of its own.
const shared_piece_region_floor_cost = 12_000
// The estimated cost of one scratch batch of a piece (see shared_helper_batch_count).
// Every batch forks a checker and a transformer with cold caches and publishes
// its results on its own, and a piece is already at most a sixth of one job's
// share, so its scratch is bounded without cutting it further: with 4200 here a
// compiler build ran about 1150 batches and retired 8% more instructions in the
// stage at the same peak memory. Only a piece of a much larger program is split.
const shared_piece_batch_cost = 40_000
// The caller moves helper regions into place while the pool is running, at the
// peak of the stage. It releases the storage they were moved out of whenever this
// much of it has gathered, instead of holding all of it until the join.
const shared_piece_discard_bytes = 8 * 1024 * 1024
// The lookup caches of the helper a thread is running stay mapped for its next one.
const shared_piece_cache_keep_bytes = 2 * 1024 * 1024
// Lowering resolves about one call per twelve source nodes on appended nodes
// (159 thousand for the 1.93 million nodes of a compiler build); the sparse
// call-name map is sized for one per ten.
const shared_sparse_call_names_per_base_nodes = 10
// The helpers of a compiler build log 710 thousand rewritten base nodes, a bit
// more than one in three; the master's log is sized for one in two.
const shared_owned_base_log_per_base_nodes = 2
const scoped_monomorph_batch_specs = 512
const scoped_monomorph_node_threshold = 1_000_000
// Every non-empty batch uses the memory-bounded scoped path; see
// should_use_scoped_monomorphize for why the cutoff is 1 instead of a batch size.
const scoped_monomorph_specs_threshold = 1

// should_use_scoped_monomorphize reports whether a specialization batch must run on
// the memory-bounded scoped path. The regular path keeps every worker's scratch arena
// alive until the batch is merged, and nested discoveries can grow one drain batch
// into thousands of specializations, so a small batch can still explode: for the veb +
// json2 + orm reproduction of vlang/v#28564 the bounded path lowers the monomorphize
// peak from 19.4 GB to 7.4 GB at a slightly better wall time. Raising
// scoped_monomorph_specs_threshold re-admits that unbounded retention for the batches
// below it, so the cutoff stays at one specialization.
// direct_monomorph_spec_budget is how many specializations the master emits
// itself before every further batch takes the scoped path. A few
// specializations leave little in the stage arena, while forking a worker,
// preparing its read-only indexes and publishing its arena cost a fixed share of
// the whole tree.
const direct_monomorph_spec_budget = 32

// emits_directly reports whether the master emits `specs` itself, and counts
// them against direct_monomorph_spec_budget when it does.
fn (mut t Transformer) emits_directly(specs []PendingGenericFnSpec) bool {
	if t.direct_monomorph_specs + specs.len > direct_monomorph_spec_budget { return false }
	t.direct_monomorph_specs += specs.len
	return true
}

fn should_use_scoped_monomorphize(node_count int, spec_count int) bool {
	if spec_count <= 0 { return false }
	return node_count >= scoped_monomorph_node_threshold
		|| spec_count >= scoped_monomorph_specs_threshold
}

// RegionRelocateArgs is one worker region's in-place id-relocation job: the
// shifts are precomputed from the (deterministic) region content lengths, so
// disjoint regions relocate concurrently before the serial compaction pass.
struct RegionRelocateArgs {
	worker      voidptr // &Transformer (region view)
	node_start  int
	node_end    int
	child_start int
	child_end   int
	node_shift  i32
	child_shift i32
}

fn region_relocate_thread(arg voidptr) voidptr {
	a := unsafe { &RegionRelocateArgs(arg) }
	mut w := unsafe { &Transformer(a.worker) }
	w.relocate_region_in_place(a.node_start, a.node_end, a.child_start, a.child_end, a.node_shift, a.child_shift)
	return unsafe { nil }
}

// relocate_worker_regions computes final offsets in merge order, then lets
// each helper relocate its private appended region before the serial copy.
fn (mut t Transformer) relocate_worker_regions(worker_ptrs []voidptr, node_starts []int, child_starts []int) {
	mut running_nodes := t.a.nodes.len
	mut running_children := t.a.children.len
	mut reloc_args := []RegionRelocateArgs{cap: worker_ptrs.len}
	for ci, ptr in worker_ptrs {
		w := unsafe { &Transformer(ptr) }
		ns := node_starts[ci]
		cs := child_starts[ci]
		reloc_args << RegionRelocateArgs{
			worker:      ptr
			node_start:  ns
			node_end:    w.a.nodes.len
			child_start: cs
			child_end:   w.a.children.len
			node_shift:  i32(running_nodes - ns)
			child_shift: i32(running_children - cs)
		}
		running_nodes += w.a.nodes.len - ns
		running_children += w.a.children.len - cs
	}
	mut tasks := []workers.Task{cap: reloc_args.len}
	for i in 0 .. reloc_args.len {
		tasks << workers.Task{
			run:        region_relocate_thread
			arg:        unsafe { voidptr(&reloc_args[i]) }
			force_sync: i == 0
		}
	}
	t.a.worker_pool.run(tasks)
	t.merge_regions_relocated = true
}

// RegionCompaction is one relocated worker region's move into its final slot
// of the shared master arrays.
struct RegionCompaction {
	node_src  int
	node_dst  int
	node_len  int
	child_src int
	child_dst int
	child_len int
mut:
	wave          int
	nodes_base    voidptr
	children_base voidptr
	node_size     uint
	child_size    uint
}

fn region_compact_thread(arg voidptr) voidptr {
	c := unsafe { &RegionCompaction(arg) }
	if c.node_len > 0 && c.node_dst != c.node_src {
		unsafe {
			vmemmove(&u8(c.nodes_base) + uint(c.node_dst) * c.node_size, &u8(c.nodes_base) +
				uint(c.node_src) * c.node_size, int(uint(c.node_len) * c.node_size))
		}
	}
	if c.child_len > 0 && c.child_dst != c.child_src {
		unsafe {
			vmemmove(&u8(c.children_base) + uint(c.child_dst) * c.child_size, &u8(c.children_base) +
				uint(c.child_src) * c.child_size, int(uint(c.child_len) * c.child_size))
		}
	}
	return unsafe { nil }
}

@[inline]
fn index_ranges_overlap(a_start int, a_len int, b_start int, b_len int) bool {
	return a_len > 0 && b_len > 0 && a_start < b_start + b_len && b_start < a_start + a_len
}

// compact_worker_regions_parallel moves every relocated worker region of the
// shared arrays into its final slot, using the merge-order offsets that
// relocate_worker_regions applied. Regions only move left, so a destination can
// overlap the not yet copied source of an earlier region but never a later
// one; each move therefore runs in a wave after the moves it overwrites, and
// the regions of one wave copy concurrently on the pool. The arrays grow to
// their final length first. Returns no moves when the layout breaks that
// invariant, leaving the copies to merge_worker's serial compaction.
fn (mut t Transformer) compact_worker_regions_parallel(worker_ptrs []voidptr, node_starts []int, child_starts []int) []RegionCompaction {
	// The merge renumbers the workers' nodes and rewrites edges of the base.
	t.a.reset_parents()
	mut moves := []RegionCompaction{cap: worker_ptrs.len}
	mut running_nodes := t.a.nodes.len
	mut running_children := t.a.children.len
	for ci, ptr in worker_ptrs {
		w := unsafe { &Transformer(ptr) }
		node_len := w.a.nodes.len - node_starts[ci]
		child_len := w.a.children.len - child_starts[ci]
		moves << RegionCompaction{
			node_src:  node_starts[ci]
			node_dst:  running_nodes
			node_len:  node_len
			child_src: child_starts[ci]
			child_dst: running_children
			child_len: child_len
		}
		running_nodes += node_len
		running_children += child_len
	}
	if running_nodes > t.a.nodes.cap || running_children > t.a.children.cap {
		return []RegionCompaction{}
	}
	mut wave_count := 0
	for k in 0 .. moves.len {
		for j in 0 .. moves.len {
			if j == k { continue }
			if index_ranges_overlap(moves[j].node_src, moves[j].node_len, moves[k].node_dst,
				moves[k].node_len)
				|| index_ranges_overlap(moves[j].child_src, moves[j].child_len, moves[k].child_dst, moves[k].child_len) {
				if j > k {
					return []RegionCompaction{}
				}
				if moves[j].wave + 1 > moves[k].wave {
					moves[k].wave = moves[j].wave + 1
				}
			}
		}
		if moves[k].wave + 1 > wave_count {
			wave_count = moves[k].wave + 1
		}
	}
	unsafe {
		t.a.nodes.grow_len(running_nodes - t.a.nodes.len)
		t.a.children.grow_len(running_children - t.a.children.len)
	}
	for mut move in moves {
		move.nodes_base = t.a.nodes.data
		move.children_base = t.a.children.data
		move.node_size = uint(t.a.nodes.element_size)
		move.child_size = uint(t.a.children.element_size)
	}
	for wave in 0 .. wave_count {
		mut tasks := []workers.Task{cap: moves.len}
		for i in 0 .. moves.len {
			if moves[i].wave != wave || (moves[i].node_len == 0 && moves[i].child_len == 0) {
				continue
			}
			tasks << workers.Task{
				run:        region_compact_thread
				arg:        unsafe { voidptr(&moves[i]) }
				force_sync: tasks.len == 0
			}
		}
		t.a.worker_pool.run(tasks)
	}
	// Everything past the final lengths is now dead region storage; merge_worker
	// only publishes annotations for base nodes and tables from here on. Release
	// those pages before the merge allocates, rather than after the stage.
	unsafe { t.a.discard_unused_capacity() }
	return moves
}

// RegionAbsorbArgs is one worker region's relocate-and-append job. The master
// grows its arrays to the final length first, so every worker can write its
// own disjoint destination slice at the same time and the merge that follows
// only has to publish annotations.
struct RegionAbsorbArgs {
	worker      voidptr // &Transformer (region view)
	node_start  int
	node_end    int
	child_start int
	child_end   int
	node_shift  i32
	child_shift i32
mut:
	dst_nodes    voidptr
	dst_children voidptr
}

fn region_absorb_thread(arg voidptr) voidptr {
	a := unsafe { &RegionAbsorbArgs(arg) }
	mut w := unsafe { &Transformer(a.worker) }
	w.absorb_region_into(a.node_start, a.node_end, a.child_start, a.child_end, a.node_shift, a.child_shift, a.dst_nodes, a.dst_children)
	return unsafe { nil }
}

fn transform_clone_storage_free_thread(arg voidptr) voidptr {
	storage := unsafe { &TransformCloneStorage(arg) }
	release_transform_clone_storage(storage)
	return unsafe { nil }
}

// absorb_worker_regions relocates every helper's appended region straight
// into its final master slot, in parallel. It records the per-worker shifts
// for the serial merge that follows and reports how many it prepared.
fn (mut t Transformer) absorb_worker_regions(worker_ptrs []voidptr, base_nodes int, base_children int) []RegionAbsorbArgs {
	// The merge renumbers the workers' nodes and rewrites edges of the base.
	t.a.reset_parents()
	if worker_ptrs.len == 0 {
		return []RegionAbsorbArgs{}
	}
	mut absorb_args := []RegionAbsorbArgs{cap: worker_ptrs.len}
	mut running_nodes := t.a.nodes.len
	mut running_children := t.a.children.len
	nodes_old_len := t.a.nodes.len
	children_old_len := t.a.children.len
	for ptr in worker_ptrs {
		w := unsafe { &Transformer(ptr) }
		absorb_args << RegionAbsorbArgs{
			worker:      ptr
			node_start:  base_nodes
			node_end:    w.a.nodes.len
			child_start: base_children
			child_end:   w.a.children.len
			node_shift:  i32(running_nodes - base_nodes)
			child_shift: i32(running_children - base_children)
		}
		running_nodes += w.a.nodes.len - base_nodes
		running_children += w.a.children.len - base_children
	}
	// One growth each: the destination pointers below must stay valid for the
	// whole parallel pass, so no worker may trigger a reallocation.
	if running_nodes > nodes_old_len {
		unsafe {
			t.a.nodes.grow_len(running_nodes - nodes_old_len)
		}
	}
	if running_children > children_old_len {
		unsafe {
			t.a.children.grow_len(running_children - children_old_len)
		}
	}
	// Address the destinations off the array bases: a worker that appended
	// nothing lands exactly on the end of the array.
	nodes_base := unsafe { &u8(t.a.nodes.data) }
	children_base := unsafe { &u8(t.a.children.data) }
	node_size := uint(t.a.nodes.element_size)
	child_size := uint(t.a.children.element_size)
	for i in 0 .. absorb_args.len {
		node_off := uint(absorb_args[i].node_start + int(absorb_args[i].node_shift))
		child_off := uint(absorb_args[i].child_start + int(absorb_args[i].child_shift))
		absorb_args[i].dst_nodes = unsafe { voidptr(nodes_base + node_off * node_size) }
		absorb_args[i].dst_children = unsafe {
			voidptr(children_base + child_off * child_size)
		}
	}
	mut tasks := []workers.Task{cap: absorb_args.len}
	for i in 0 .. absorb_args.len {
		tasks << workers.Task{
			run:        region_absorb_thread
			arg:        unsafe { voidptr(&absorb_args[i]) }
			force_sync: i == 0
		}
	}
	t.a.worker_pool.run(tasks)
	t.merge_regions_relocated = true
	t.merge_regions_absorbed = true
	return absorb_args
}

// transform_pre_scan_index_thread builds the AST/tc-only prepare() indexes
// (deferred via defer_pre_scan_indexes) on a helper thread, directly on the
// master transformer: the fields it writes are untouched by the concurrent
// collect_types walk, and the permanent thread arena keeps them alive. Alias
// method collection stays on the master because its normalization reads the
// type maps collect_types is still populating.
// The pre-scan helpers build their indexes in disposable arenas returned
// to the joiner. The indexes stay live through transform; lowered node
// texts that borrow from them are canonicalized before the driver frees
// the arenas together with the preparation arena.
fn transform_pre_scan_index_thread(arg voidptr) voidptr {
	mut t := unsafe { &Transformer(arg) }
	scope := transform_worker_scope_begin(t.retain_prescan_scopes)
	t.build_source_parent_index()
	t.collect_multi_return_fn_ret_types()
	t.rebuild_variadic_suffix_index()
	transform_worker_scope_leave(scope)
	return scope
}

// ReceiverSuffixIndexBuild is the receiver-method suffix index a helper thread
// builds while prepare() goes on.
@[heap]
struct ReceiverSuffixIndexBuild {
	t voidptr // &Transformer, whose signature tables are only read
mut:
	index  map[string]string
	scope  voidptr
	handle thread
}

// receiver_suffix_index_thread builds the index in an arena of its own, which is
// kept with the pre-scan arenas: the index and the names in it are read until
// the transform has finished.
fn receiver_suffix_index_thread(mut build ReceiverSuffixIndexBuild) {
	t := unsafe { &Transformer(build.t) }
	scope := transform_worker_scope_begin(t.retain_prescan_scopes)
	build.index = t.receiver_method_suffix_index_of_signatures()
	transform_worker_scope_leave(scope)
	build.scope = scope
}

// start_receiver_suffix_index builds the receiver-method suffix index: at once,
// or for a compiler build on a helper thread that only reads the signature
// tables, which the caller must not change before finish_receiver_suffix_index.
@[unsafe]
fn (mut t Transformer) start_receiver_suffix_index() &ReceiverSuffixIndexBuild {
	if !t.receiver_suffix_index_beside_prepare {
		t.rebuild_receiver_method_suffix_index()
		return unsafe { nil }
	}
	t.ensure_private_signature_maps()
	mut build := &ReceiverSuffixIndexBuild{
		t: voidptr(t)
	}
	build.handle = spawn receiver_suffix_index_thread(mut build)
	return build
}

// finish_receiver_suffix_index installs the index a helper thread built.
fn (mut t Transformer) finish_receiver_suffix_index(started &ReceiverSuffixIndexBuild) {
	if isnil(started) { return }
	mut build := unsafe { started }
	build.handle.wait()
	t.receiver_method_suffix_index = build.index.move()
	t.add_prescan_scope(build.scope)
}

// transform_const_fixed_scan_thread classifies array-literal constants on a
// helper thread while the master builds its lookup indexes in prepare().
// The scan worker only reads the immutable AST and post-check tc tables,
// plus its own private const-suffix map, so it never observes the maps the
// master is concurrently building.
fn transform_const_fixed_scan_thread(arg voidptr) voidptr {
	mut w := unsafe { &Transformer(arg) }
	scope := transform_worker_scope_begin(w.scope_parallel_workers)
	w.collect_const_suffixes()
	w.precompute_const_array_fixed_storage()
	w.worker_scope = scope
	transform_worker_scope_leave(scope)
	return unsafe { nil }
}

// transform_param_prep_thread snapshots function parameter types while the
// master prepares its independent type indexes. The worker owns its checker
// caches and publishes only its completed declaration maps after joining.
fn transform_param_prep_thread(arg voidptr) voidptr {
	mut w := unsafe { &Transformer(arg) }
	scope := transform_worker_scope_begin(w.retain_prescan_scopes)
	w.prepare_parallel_call_param_types()
	transform_worker_scope_leave(scope)
	return scope
}

// TransformChunkArgs is the payload handed to each persistent worker.
struct TransformChunkArgs {
	worker    voidptr // &Transformer
	items_ptr voidptr // &[]FnWorkItem
}

// transform_chunk_thread runs one worker's chunk of function bodies.
fn transform_chunk_thread(arg voidptr) voidptr {
	a := unsafe { &TransformChunkArgs(arg) }
	mut w := unsafe { &Transformer(a.worker) }
	items := unsafe { &[]FnWorkItem(a.items_ptr) }
	if w.scope_parallel_workers && w.retain_worker_results {
		// A batch releases its scratch memory at its end. One batch for a whole chunk would keep all
		// of it until the chunk is done: gigabytes for functions with many dense `match` expressions.
		batches := if w.building_v {
			scoped_selfhost_transform_batches
		} else {
			shared_helper_transform_batches
		}
		w.transform_scoped_helper_batches(*items, batches, false)
	} else {
		w.transform_pure_items_serial(*items)
	}
	return unsafe { nil }
}

fn scoped_transform_batch_count(n_items int, total_cost i64, max_batches int, building_v bool) int {
	if n_items <= 0 { return 0 }
	mut batches := int_min(n_items, int_max(1, max_batches))
	if !building_v {
		// Small programs do not need a fresh checker and transformer for every
		// few function bodies. Keep the existing self-host scratch bounds.
		by_cost := int_max(1, int(total_cost / shared_helper_min_batch_cost))
		batches = int_min(batches, by_cost)
	}
	return batches
}

// shared_helper_batch_count picks the scratch batch count for one helper chunk.
fn shared_helper_batch_count(items []FnWorkItem, building_v bool) int {
	mut total := i64(0)
	for item in items {
		total += i64(item.cost) + 1
	}
	if !building_v {
		return scoped_transform_batch_count(items.len, total, shared_helper_transform_batches, false)
	}
	by_cost := int(total / shared_helper_min_batch_cost)
	return int_max(scoped_transform_batches, int_min(shared_helper_transform_batches, by_cost))
}

// shared_chunk_thread runs one shared-base worker's chunk. No clone, no
// chain: every worker was fully built by the master before spawning. It
// stops at the first function its region has no room for and records in
// `a.lowered` how many functions, from the front, it lowered.
fn shared_chunk_thread(arg voidptr) voidptr {
	mut a := unsafe { &SharedChunkArgs(arg) }
	mut w := unsafe { &Transformer(a.worker) }
	items := unsafe { &[]FnWorkItem(a.items_ptr) }
	mut csw := time.new_stopwatch()
	if w.scope_parallel_workers && (!a.is_master || w.retain_worker_results) {
		batches := if a.batches > 0 {
			a.batches
		} else {
			shared_helper_batch_count(*items, w.building_v)
		}
		a.lowered = w.transform_scoped_helper_batches(*items, batches, false)
	} else {
		a.lowered = w.transform_pure_items_serial(*items)
	}
	$if v_ttime ? {
		mut cost := i64(0)
		for it in *items {
			cost += i64(it.cost) + 1
		}
		a.cost = cost
		a.elapsed_us = csw.elapsed().microseconds()
	}
	return unsafe { nil }
}

// SharedChunkArgs is the payload handed to each shared-base worker thread.
struct SharedChunkArgs {
	items_ptr voidptr = unsafe { nil } // &[]FnWorkItem
	is_master bool
	// batches overrides shared_helper_batch_count when positive.
	batches int
mut:
	worker voidptr = unsafe { nil } // &Transformer
	// merged says that the caller merged this helper while the pool was running.
	merged bool
	// lowered is how many of the items were lowered; the rest had no room in the
	// fixed append region and are lowered after the join.
	lowered    int
	cost       i64
	elapsed_us i64
}

// SharedPullArgs is the payload of one thread of a shared-base run whose pieces
// are pulled from a queue.
struct SharedPullArgs {
	master       voidptr // &Transformer
	pieces       voidptr // &[]SharedChunkArgs
	chunks       voidptr // &[][]FnWorkItem, the items of every piece
	queue        chan int
	done         chan int // the helpers the pool threads have finished
	node_starts  []int
	child_starts []int
	is_caller    bool
mut:
	// merges_early lets the caller merge finished helpers before the join.
	merges_early bool
	// What the caller merged before the join: how many helpers, in piece order,
	// and the nodes and children it moved into place for them.
	merged_count    int
	merged_nodes    int
	merged_children int
	fork_scope      voidptr
	merge_scope     voidptr
	cache_scope     voidptr
}

// shared_pull_thread runs queued pieces until none is left. The caller's thread
// first forks every helper, queueing each one as soon as it exists so that the
// pool starts while the rest are prepared, transforms piece 0 on the master and
// then also merges the helpers that have finished (see merge_and_pull_shared_pieces).
fn shared_pull_thread(arg voidptr) voidptr {
	mut a := unsafe { &SharedPullArgs(arg) }
	mut pieces := unsafe { &[]SharedChunkArgs(a.pieces) }
	if a.is_caller {
		mut t := unsafe { &Transformer(a.master) }
		a.fork_scope = t.fork_shared_pieces(mut pieces, a)
		shared_chunk_thread(unsafe { voidptr(&pieces[0]) })
		t.merge_and_pull_shared_pieces(mut pieces, mut a)
	} else {
		for {
			idx := <-a.queue or { break }
			run_pulled_shared_piece(mut pieces, mut a, idx)
			a.done <- idx
		}
	}
	transform_worker_scope_free(a.cache_scope)
	transform_worker_scope_leave(a.merge_scope)
	return unsafe { nil }
}

// run_pulled_shared_piece transforms one queued piece on the calling thread.
fn run_pulled_shared_piece(mut pieces []SharedChunkArgs, mut a SharedPullArgs, idx int) {
	mut w := unsafe { &Transformer(pieces[idx].worker) }
	// One arena holds the merge bookkeeping of every helper this thread runs:
	// an arena per helper kept a mostly empty block for each of them until the
	// merge. It stays current between the helpers, which only append to it.
	if a.merge_scope == unsafe { nil } {
		a.merge_scope = transform_worker_scope_begin(true)
	}
	if a.merge_scope != unsafe { nil } && w.skip_generics && !isnil(w.tc.fork_overlay) {
		w.merge_scratch_scope = a.merge_scope
		w.merge_scratch_shared = true
	}
	if a.cache_scope == unsafe { nil }
		|| !transform_worker_scope_reenter(a.cache_scope, shared_piece_cache_keep_bytes) {
		transform_worker_scope_free(a.cache_scope)
		a.cache_scope = transform_worker_scope_begin(true)
	}
	w.install_fresh_worker_caches()
	transform_worker_scope_leave(a.cache_scope)
	shared_chunk_thread(unsafe { voidptr(&pieces[idx]) })
	w.drop_worker_caches()
}

// merge_and_pull_shared_pieces is the caller's share of a queued run after its
// own piece. Helpers are merged in piece order, and the queue hands the pieces
// out in that order, so the caller can publish a helper's results as soon as it
// and every helper before it has finished, while the pool lowers later pieces:
// merging them all after the join was the longest serial stretch of the stage.
// The caller runs a queued piece itself whenever no helper is ready. A helper's
// appended region is relocated and moved into its final slot here as well: the
// slot starts where the regions before it end, which are all in place by then,
// and lies below every region a running helper still appends to.
fn (mut t Transformer) merge_and_pull_shared_pieces(mut pieces []SharedChunkArgs, mut a SharedPullArgs) {
	chunks := unsafe { &[][]FnWorkItem(a.chunks) }
	last := pieces.len - 1
	mut finished := []bool{len: pieces.len}
	mut next := 1
	mut running_nodes := t.a.nodes.len
	mut running_children := t.a.children.len
	mut queue_open := true
	mut finished_count := 0
	node_size := u64(t.a.nodes.element_size)
	mut discarded_to := 0
	for next <= last {
		// Only this thread receives from `done`, so a counted entry is there.
		for a.merges_early && a.done.len > 0 {
			idx := <-a.done or { break }
			finished[idx] = true
			finished_count++
		}
		if a.merges_early && finished_count == last
			&& last - next >= shared_piece_inline_backlog {
			// The pool is idle now, and the join moves what is left on all of it.
			break
		}
		if a.merges_early && finished[next] {
			ww := unsafe { &Transformer(pieces[next].worker) }
			if ww.signature_maps_changed || ww.generated_capture_contexts.len > 0
				|| ww.ignored_comptime_for_nodes.len > 0
				|| ww.worker_scope != unsafe { nil }
				|| (!isnil(ww.tc) && ww.tc.transform_signatures_changed()) {
				// These publish into tables the running helpers read, or need the
				// final node count. Leave this helper and the rest to the join.
				a.merges_early = false
				continue
			}
			node_start := a.node_starts[next]
			child_start := a.child_starts[next]
			node_shift := i32(running_nodes - node_start)
			child_shift := i32(running_children - child_start)
			// The move is leftward inside one array and runs front to back, so it
			// reads ahead of what it writes.
			mut moved := unsafe { &Transformer(pieces[next].worker) }
			moved.absorb_region_into(node_start, ww.a.nodes.len, child_start, ww.a.children.len,
				node_shift, child_shift, unsafe {
					voidptr(&u8(t.a.nodes.data) + u64(running_nodes) * u64(t.a.nodes.element_size))
				}, unsafe {
					voidptr(&u8(t.a.children.data) +
						u64(running_children) * u64(t.a.children.element_size))
				})
			// The bookkeeping arena of the pieces this thread ran is current; the
			// master's tables belong in the stage arena.
			merge_state := transform_stage_scope_suspend(a.merge_scope)
			t.merge_worker_used_fns(ww)
			t.merge_regions_absorbed = true
			t.merge_regions_relocated = true
			t.merge_before_join = true
			t.merge_absorbed_node_shift = node_shift
			t.merge_absorbed_child_shift = child_shift
			// Only the functions this piece lowered: the rest are handed back after
			// the join, and are lowered and marked transformed there.
			t.merge_worker(ww, (*chunks)[next][..pieces[next].lowered], node_start, child_start,
				false)
			t.merge_regions_absorbed = false
			t.merge_regions_relocated = false
			t.merge_before_join = false
			transform_stage_scope_resume(a.merge_scope, merge_state)
			pieces[next].merged = true
			running_nodes += ww.a.nodes.len - node_start
			running_children += ww.a.children.len - child_start
			a.merged_count = next
			a.merged_nodes = running_nodes - t.a.nodes.len
			a.merged_children = running_children - t.a.children.len
			// Everything between the moved nodes and the end of this region is dead:
			// the regions up to here have all been moved out of it.
			if discarded_to < running_nodes {
				discarded_to = running_nodes
			}
			if u64(ww.a.nodes.len - discarded_to) * node_size >= shared_piece_discard_bytes {
				unsafe {
					prealloc_discard_pages(&u8(t.a.nodes.data) + u64(discarded_to) * node_size,
						uint(u64(ww.a.nodes.len - discarded_to) * node_size))
				}
				discarded_to = ww.a.nodes.len
			}
			next++
			continue
		}
		if queue_open {
			idx := <-a.queue or {
				queue_open = false
				continue
			}
			run_pulled_shared_piece(mut pieces, mut a, idx)
			finished[idx] = true
			finished_count++
			continue
		}
		if !a.merges_early { break }
		// Every piece left is running on a pool thread: wait for one to finish.
		idx := <-a.done or { break }
		finished[idx] = true
		finished_count++
	}
}

// fork_shared_pieces forks the helper of every queued piece on its append region
// and queues the piece. The helpers live in the returned arena until the merge.
fn (mut t Transformer) fork_shared_pieces(mut pieces []SharedChunkArgs, a &SharedPullArgs) voidptr {
	scope := transform_worker_scope_begin(t.scope_parallel_workers)
	// Resolving a selector first asks whether any static type method has its name.
	// Every helper forked below inherits the list of those names and the number of
	// signatures it covers; the list lives in this arena, like the helpers. A helper
	// whose batches only merge into its own checker never lists the names itself.
	t.tc.refresh_transform_static_method_names()
	for idx in 1 .. pieces.len {
		view := shared_region_view(mut t.a, a.node_starts[idx], a.node_starts[idx + 1], a.child_starts[idx],
			a.child_starts[idx + 1])
		wtc := t.tc.fork_for_parallel_transform(view)
		mut ww := t.fork_worker_accumulator(view, wtc)
		ww.defer_oor_writes = false
		// The default of a struct field can have a function literal, which a function without
		// one lifts where it creates the struct. Two helpers must not give it the same name.
		ww.global_temp_counter = a.node_starts[idx]
		pieces[idx].worker = voidptr(ww)
		a.queue <- idx
	}
	// The master checker outlives this arena, and lists the names for its own batches.
	t.tc.forget_transform_static_method_names()
	a.queue.close()
	transform_worker_scope_leave(scope)
	return scope
}

// split_chunks_into_pieces cuts the items of the chunks, taken in chunk order,
// into consecutive pieces for `n_jobs` threads, so that the pieces lower the same
// functions in the same order as the chunks would.
fn split_chunks_into_pieces(chunks [][]FnWorkItem, n_jobs int) [][]FnWorkItem {
	mut total := i64(0)
	mut count := 0
	for chunk in chunks {
		count += chunk.len
		for it in chunk {
			total += i64(it.cost) + 1
		}
	}
	mut items := []FnWorkItem{cap: count}
	for chunk in chunks {
		items << chunk
	}
	jobs := i64(int_max(1, int_min(n_jobs, shared_piece_sizing_jobs)))
	mut pieces := [][]FnWorkItem{}
	mut remaining := total
	mut start := 0
	for start < items.len {
		mut target := if start == 0 {
			total / (jobs * shared_first_piece_job_fraction)
		} else {
			remaining * shared_piece_share_num / (jobs * shared_piece_share_den)
		}
		if target > total / (jobs * shared_piece_max_job_fraction) {
			target = total / (jobs * shared_piece_max_job_fraction)
		}
		if target < shared_piece_min_cost {
			target = shared_piece_min_cost
		}
		mut end := start
		mut cost := i64(0)
		for end < items.len && (cost < target || end == start) {
			cost += i64(items[end].cost) + 1
			end++
		}
		// A remainder too small for a piece of its own joins this one.
		if remaining - cost < shared_piece_min_cost {
			end = items.len
			cost = remaining
		}
		pieces << items[start..end]
		remaining -= cost
		start = end
	}
	return pieces
}

// shared_piece_batch_count is shared_helper_batch_count for one piece of a chunk:
// the same batch size, for however much of the chunk the piece holds.
fn shared_piece_batch_count(items []FnWorkItem) int {
	mut total := i64(0)
	for item in items {
		total += i64(item.cost) + 1
	}
	by_cost := int((total + shared_piece_batch_cost / 2) / shared_piece_batch_cost)
	return int_max(1, int_min(shared_helper_transform_batches, by_cost))
}

// ScopedTextScanArgs is the payload for one scoped-text flag-scan worker.
struct ScopedTextScanArgs {
	a      &flat.FlatAst = unsafe { nil }
	scopes voidptr
	start  int
	end    int
	flags  voidptr // &u8 base of the per-node flag array
}

struct WorkerScopeFreeArgs {
	scopes []voidptr
	start  int
	end    int
}

// node_has_any_scoped_text reports whether any node text is owned by one of
// `scopes`. `lo`/`hi` bound the union of the arenas' address ranges: nearly
// every text lives outside them, so the per-arena search is rarely needed.
@[inline]
fn node_has_any_scoped_text(node &Node, scopes []voidptr, lo uint, hi uint, mut gap ScopedTextInterval) bool {
	if node.value.len > 0 && text_pointer_in_scopes(node.value.str, scopes, lo, hi, mut gap) {
		return true
	}
	if node.payload == 0 { return false }
	payload := node.payload_ptr()
	if text_pointer_in_scopes(payload, scopes, lo, hi, mut gap) { return true }
	debugger_types := payload.debugger_value_types.ids
	if node.kind == .debugger_stmt && debugger_types.len > 0
		&& text_pointer_in_scopes(debugger_types.data, scopes, lo, hi, mut gap) {
		return true
	}
	call_args := payload.call_type_args.ids
	if call_args.len > 0 && text_pointer_in_scopes(call_args.data, scopes, lo, hi, mut gap) {
		return true
	}
	constraints := payload.generic_constraints.ids
	if constraints.len > 0 && text_pointer_in_scopes(constraints.data, scopes, lo, hi, mut gap) {
		return true
	}
	params := payload.generic_params
	if params.len == 0 { return false }
	if text_pointer_in_scopes(params.data, scopes, lo, hi, mut gap) { return true }
	for param in params {
		if param.len > 0 && text_pointer_in_scopes(param.str, scopes, lo, hi, mut gap) {
			return true
		}
	}
	return false
}

// Reject pointers outside the union once, before consulting individual arenas.
@[inline]
fn text_pointer_in_scopes(ptr voidptr, scopes []voidptr, lo uint, hi uint, mut gap ScopedTextInterval) bool {
	addr := uint(ptr)
	if addr < lo || addr >= hi { return false }
	return !(addr >= gap.lo && addr < gap.hi) && scan_text_pointer(ptr, scopes, mut gap)
}

// Adjacent nodes often borrow text from the same source buffer. Intersect the
// unowned intervals of all detached arenas so the next address in that gap
// needs no per-arena lookup. Each scan worker keeps its own interval.
fn scan_text_pointer(ptr voidptr, scopes []voidptr, mut gap ScopedTextInterval) bool {
	mut lo := uint(0)
	mut hi := ~uint(0)
	for scope in scopes {
		left, right := transform_scope_unowned_interval(scope, ptr)
		if left == right { return true }
		if left > lo {
			lo = left
		}
		if right < hi {
			hi = right
		}
	}
	gap.lo = lo
	gap.hi = hi
	return false
}

// scopes_address_range returns the union address range of `scopes`.
fn scopes_address_range(scopes []voidptr) (uint, uint) {
	mut lo := uint(0)
	mut hi := uint(0)
	$if prealloc {
		for scope in scopes {
			scope_lo, scope_hi := transform_scope_address_range(scope)
			if scope_hi <= scope_lo { continue }
			if hi == 0 || scope_lo < lo {
				lo = scope_lo
			}
			if scope_hi > hi {
				hi = scope_hi
			}
		}
	}
	return lo, hi
}

// A whole-tree text scan streams every node once: it is bound by memory, so a
// few threads share a large tree.
const node_text_scan_threads = 4
const node_text_scan_min_nodes = 262144

// NodeTextScanArgs is one thread's node range of nodes_have_text_in_scopes.
struct NodeTextScanArgs {
	a      &flat.FlatAst = unsafe { nil }
	scopes []voidptr
	lo     uint
	hi     uint
	start  int
	end    int
}

// node_text_scan_range reports whether a node of the range has a text or payload
// in one of the arenas. It only reads the tree and allocates nothing.
fn node_text_scan_range(args NodeTextScanArgs) bool {
	mut gap := ScopedTextInterval{}
	for idx in args.start .. args.end {
		node := unsafe { &args.a.nodes[idx] }
		if node_has_any_scoped_text(node, args.scopes, args.lo, args.hi, mut gap) { return true }
	}
	return false
}

// nodes_have_text_in_scopes reports whether any node text or payload lives in
// one of `scopes`. It only reads the tree, on the calling thread and a few
// threads of its own, so it can run beside a stage that does not write the tree.
pub fn nodes_have_text_in_scopes(a &flat.FlatAst, scopes []voidptr) bool {
	lo, hi := scopes_address_range(scopes)
	if hi <= lo { return false }
	n := a.nodes.len
	jobs := int_max(1, int_min(node_text_scan_threads, n / node_text_scan_min_nodes))
	mut threads := []thread bool{cap: jobs - 1}
	for ji in 1 .. jobs {
		threads << spawn node_text_scan_range(NodeTextScanArgs{
			a:      a
			scopes: scopes
			lo:     lo
			hi:     hi
			start:  int(i64(n) * ji / jobs)
			end:    int(i64(n) * (ji + 1) / jobs)
		})
	}
	mut found := node_text_scan_range(NodeTextScanArgs{
		a:      a
		scopes: scopes
		lo:     lo
		hi:     hi
		start:  0
		end:    n / jobs
	})
	for th in threads {
		if th.wait() {
			found = true
		}
	}
	return found
}

// scoped_text_scan_thread flags this worker's node range. Pure reads plus
// byte writes into a disjoint flag range: no allocations, so it is safe to
// run on pool threads regardless of their arena state.
fn scoped_text_scan_thread(arg voidptr) voidptr {
	a := unsafe { &ScopedTextScanArgs(arg) }
	flags := unsafe { &u8(a.flags) }
	scopes := unsafe { &[]voidptr(a.scopes) }
	lo, hi := scopes_address_range(*scopes)
	mut gap := ScopedTextInterval{}
	for idx in a.start .. a.end {
		node := unsafe { &a.a.nodes[idx] }
		if node_has_any_scoped_text(node, *scopes, lo, hi, mut gap) {
			unsafe {
				flags[idx] = 1
			}
		}
	}
	return unsafe { nil }
}

// TopLevelKindScanArgs is the payload for one top-level-kind flag-scan worker.
struct TopLevelKindScanArgs {
	a                 &flat.FlatAst      = unsafe { nil }
	tc                &types.TypeChecker = unsafe { nil }
	start             int
	end               int
	flags             voidptr // &u8 base of the per-node flag array (index 0 == node `base`)
	escape_flags      voidptr // optional &u8 base for escape-precheck candidates
	base              int
	prefix_param_scan bool
}

// literal_decl_scan_thread marks the sparse node kinds needed to associate
// a function literal with its containing top-level declaration. The low
// nibble is also a cheap transform-cost weight used to balance fn workers.
// Genuine top-level boundaries are marked by the master after the scan: node
// kind alone cannot distinguish a top-level type from a local type declaration.
fn literal_decl_scan_thread(arg voidptr) voidptr {
	a := unsafe { &TopLevelKindScanArgs(arg) }
	flags := unsafe { &u8(a.flags) }
	escape_flags := unsafe { &u8(a.escape_flags) }
	for i in a.start .. a.end {
		node := unsafe { &a.a.nodes[i] }
		mut flag := match node.kind {
			.call, .struct_init {
				u8(8)
			}
			.selector {
				u8(6)
			}
			.assign, .decl_assign, .selector_assign, .index_assign {
				u8(5)
			}
			.array_literal, .array_init, .map_init, .fn_literal, .lambda_expr, .string_interp {
				u8(4)
			}
			.index, .if_expr, .match_stmt, .for_stmt, .for_in_stmt, .select_stmt {
				u8(3)
			}
			.infix, .cast_expr, .as_expr, .or_expr, .return_stmt {
				u8(2)
			}
			else {
				u8(1)
			}
		}
		if node.kind in [.fn_literal, .lambda_expr] {
			flag |= 16
		}
		if node.kind == .fn_decl {
			flag |= 32
		} else if node.kind in [.const_decl, .global_decl] {
			flag |= 64
		}
		unsafe {
			flags[i - a.base] = flag
		}
		// Receiver-address calls are left to the serial precheck, which can tell
		// a local receiver from a `mut` parameter of the enclosing function.
		mut may_escape := node.kind == .prefix && node.op == .amp
		if !may_escape && node.kind == .call && node.children_count > 1 {
			name := a.tc.resolved_call_name(NodeId(i)) or {
				unsafe {
					escape_flags[i - a.base] = 1
				}
				continue
			}
			params := a.tc.fn_param_types[name] or {
				unsafe {
					escape_flags[i - a.base] = 1
				}
				continue
			}
			for param in params {
				if escape_type_is_void_pointer(param) {
					may_escape = true
					break
				}
			}
		}
		if may_escape {
			unsafe {
				escape_flags[i - a.base] = 1
			}
		}
	}
	return unsafe { nil }
}

// top_level_kind_scan_thread flags file/module nodes and generic-candidate
// fn decls in this worker's range. Pure reads plus byte writes into a
// disjoint flag range: no allocations, so it is safe on pool threads in any
// arena state. Candidate detection uses only the state-free placeholder
// prescreen, a strict superset of generic_fn_decl_needs_erasure_scan.
fn top_level_kind_scan_thread(arg voidptr) voidptr {
	a := unsafe { &TopLevelKindScanArgs(arg) }
	flags := unsafe { &u8(a.flags) }
	for i in a.start .. a.end {
		node := unsafe { &a.a.nodes[i] }
		if node.kind == .file || node.kind == .module_decl {
			unsafe {
				flags[i - a.base] = 1
			}
		} else if node.kind == .fn_decl
			&& fn_decl_generic_candidate_prescreen(a.a, node, a.prefix_param_scan) {
			unsafe {
				flags[i - a.base] = 1
			}
		}
	}
	return unsafe { nil }
}

struct AnonymousStructInitScanArgs {
	a     &flat.FlatAst = unsafe { nil }
	start int
	end   int
	flags voidptr // &u8 base of the per-node flag array
}

// anonymous_struct_init_scan_thread flags the anonymous struct literals in its
// range. It only reads nodes and writes its own flag bytes.
fn anonymous_struct_init_scan_thread(arg voidptr) voidptr {
	a := unsafe { &AnonymousStructInitScanArgs(arg) }
	flags := unsafe { &u8(a.flags) }
	for i in a.start .. a.end {
		node := unsafe { &a.a.nodes[i] }
		if node.kind == .struct_init
			&& ((node.children_count > 0 && node.source_value_id() == transform_source_type_struct)
				|| node.source_value_id() == transform_source_type_union) {
			unsafe {
				flags[i] = 1
			}
		}
	}
	return unsafe { nil }
}

// scan_anonymous_struct_init_flags_parallel sets flags[i] for every anonymous
// struct literal below `limit`. It returns false when no pool can run the scan.
fn scan_anonymous_struct_init_flags_parallel(a &flat.FlatAst, limit int, mut flags []u8) bool {
	if isnil(a.worker_pool) || limit < 65536 || limit > a.nodes.len || flags.len < limit {
		return false
	}
	n_jobs := a.worker_pool.size() + 1
	chunk := (limit + n_jobs - 1) / n_jobs
	mut args := []AnonymousStructInitScanArgs{cap: n_jobs}
	for ji in 0 .. n_jobs {
		start := ji * chunk
		end := if start + chunk > limit { limit } else { start + chunk }
		if start >= end { break }
		args << AnonymousStructInitScanArgs{
			a:     a
			start: start
			end:   end
			flags: flags.data
		}
	}
	mut tasks := []workers.Task{cap: args.len}
	for ji in 0 .. args.len {
		tasks << workers.Task{
			run:        anonymous_struct_init_scan_thread
			arg:        unsafe { voidptr(&args[ji]) }
			force_sync: ji == 0
		}
	}
	a.worker_pool.run(tasks)
	return true
}

// scan_literal_decl_flags_parallel fills the sparse literal/declaration flags
// used by collect_literal_fn_decls. The master can then word-scan the compact
// byte array instead of streaming every full AST node header.
fn scan_literal_decl_flags_parallel(t &Transformer, limit int, mut flags []u8, mut escape_flags []u8) bool {
	a := t.a
	if isnil(t.tc) || isnil(a.worker_pool) || limit < 65536 || limit > a.nodes.len
		|| flags.len < limit || escape_flags.len < limit || t.tc.top_level_idx.len == 0
		|| t.tc.top_level_idx_nodes_len != limit {
		return false
	}
	n_jobs := a.worker_pool.size() + 1
	chunk := (limit + n_jobs - 1) / n_jobs
	mut args := []TopLevelKindScanArgs{cap: n_jobs}
	for ji in 0 .. n_jobs {
		start := ji * chunk
		mut end := start + chunk
		if end > limit {
			end = limit
		}
		if start >= end { break }
		args << TopLevelKindScanArgs{
			a:            a
			tc:           t.tc
			start:        start
			end:          end
			flags:        flags.data
			escape_flags: escape_flags.data
		}
	}
	mut tasks := []workers.Task{cap: args.len}
	for ji in 0 .. args.len {
		tasks << workers.Task{
			run:        literal_decl_scan_thread
			arg:        unsafe { voidptr(&args[ji]) }
			force_sync: ji == 0
		}
	}
	a.worker_pool.run(tasks)
	// top_level_idx also contains synthesized anonymous/function-local type
	// declarations so later passes can find them. They are not subtree
	// boundaries: an escape candidate before one still belongs to the enclosing
	// function. Exclude those exact ids while marking reset points.
	mut synthetic_pos := 0
	for idx in t.tc.top_level_idx {
		for synthetic_pos < t.tc.synthetic_top_level_type_ids.len
			&& t.tc.synthetic_top_level_type_ids[synthetic_pos] < idx {
			synthetic_pos++
		}
		if synthetic_pos < t.tc.synthetic_top_level_type_ids.len
			&& t.tc.synthetic_top_level_type_ids[synthetic_pos] == idx {
			synthetic_pos++
			continue
		}
		if idx >= 0 && idx < limit {
			flags[idx] |= u8(128)
		}
	}
	return true
}

// fn_decl_generic_candidate_prescreen is the allocation-free superset filter
// for generic_fn_decl_needs_erasure_scan: explicit generic params, or a
// possible placeholder in the signature texts. Fn decls failing it can never
// need erasure.
@[inline]
fn fn_decl_generic_candidate_prescreen(a &flat.FlatAst, node &Node, prefix_param_scan bool) bool {
	if node.payload != 0 && node.generic_params().len > 0 { return true }
	if type_id_may_have_generic_placeholder(node.typ) || generic_placeholder_prescreen(node.value_text()) {
		return true
	}
	for i in 0 .. node.children_count {
		child := a.child_node(node, i)
		if child.kind != .param {
			if prefix_param_scan { break }
			continue
		}
		if type_id_may_have_generic_placeholder(child.typ) { return true }
	}
	return false
}

// scan_top_level_kind_flags_parallel fills `flags` (one byte per node id in
// [base, base + flags.len)) for file/module/fn-decl nodes, using the shared
// worker pool. Returns false when no pool is available so the caller can walk
// the range serially instead.
fn scan_top_level_kind_flags_parallel(a &flat.FlatAst, base int, mut flags []u8, prefix_param_scan bool) bool {
	n := flags.len
	if isnil(a.worker_pool) || n < 65536 || base < 0 || base + n > a.nodes.len { return false }
	n_jobs := a.worker_pool.size() + 1
	chunk := (n + n_jobs - 1) / n_jobs
	mut args := []TopLevelKindScanArgs{cap: n_jobs}
	for ji in 0 .. n_jobs {
		start := base + ji * chunk
		mut end := start + chunk
		if end > base + n {
			end = base + n
		}
		if start >= end { break }
		args << TopLevelKindScanArgs{
			a:                 a
			start:             start
			end:               end
			flags:             flags.data
			base:              base
			prefix_param_scan: prefix_param_scan
		}
	}
	mut tasks := []workers.Task{cap: args.len}
	for ji in 0 .. args.len {
		tasks << workers.Task{
			run:        top_level_kind_scan_thread
			arg:        unsafe { voidptr(&args[ji]) }
			force_sync: ji == 0
		}
	}
	a.worker_pool.run(tasks)
	return true
}

// ScopedTextPromoteArgs is the payload for one fused text-promotion worker.
struct ScopedTextPromoteArgs {
	a     &flat.FlatAst = unsafe { nil }
	scope voidptr
	start int
	end   int
}

// scoped_text_promote_thread publishes scope-owned node texts for this
// worker's id range: text-table hits reuse the canonical entry (read-only
// map probe), misses clone into the worker's persistent arena. Node slot
// writes are range-disjoint, so no synchronization is needed.
fn scoped_text_promote_thread(arg voidptr) voidptr {
	a := unsafe { &ScopedTextPromoteArgs(arg) }
	mut ast := unsafe { &flat.FlatAst(voidptr(a.a)) }
	for idx in a.start .. a.end {
		mut node := unsafe { &ast.nodes[idx] }
		if node.value.len > 0 && transform_scope_owns(a.scope, node.value.str) {
			node.value = promote_scoped_text_read_only(ast, node.value)
		}
		if node.payload == 0 { continue }
		params := node.generic_params()
		if params.len == 0 {
			call_args := node.call_type_args()
			if call_args.len > 0 && (transform_scope_owns(a.scope, node.payload_ptr()) || transform_scope_owns(a.scope, call_args.data)) {
				node.set_call_type_args(call_args)
				continue
			}
			debugger_types := node.debugger_value_type_ids()
			if debugger_types.len > 0 && (transform_scope_owns(a.scope, node.payload_ptr()) || transform_scope_owns(a.scope, debugger_types.data)) {
				node.set_debugger_value_type_ids(debugger_types)
			} else if node.enum_backing_type_id() != 0 && transform_scope_owns(a.scope, node.payload_ptr()) {
				node.set_enum_backing_type_id(node.enum_backing_type_id())
			} else if node.has_lowered_type_metadata() && transform_scope_owns(a.scope, node.payload_ptr()) {
				node.set_generic_params_and_constraint_ids([]string{}, node.generic_constraint_ids())
			}
			continue
		}
		constraints := node.payload_ptr().generic_constraints.ids
		call_args := node.call_type_args()
		debugger_types := node.debugger_value_type_ids()
		mut needs := (debugger_types.len > 0 && transform_scope_owns(a.scope, debugger_types.data)) || transform_scope_owns(a.scope, node.payload_ptr())
			|| transform_scope_owns(a.scope, params.data)
			|| (constraints.len > 0 && transform_scope_owns(a.scope, constraints.data))
			|| (call_args.len > 0 && transform_scope_owns(a.scope, call_args.data))
		if !needs {
			for param in params {
				if param.len > 0 && transform_scope_owns(a.scope, param.str) {
					needs = true
					break
				}
			}
		}
		if !needs { continue }
		mut promoted := []string{cap: params.len}
		for param in params {
			if param.len > 0 && transform_scope_owns(a.scope, param.str) {
				promoted << promote_scoped_text_read_only(ast, param)
			} else {
				promoted << param
			}
		}
		node.set_generic_params(promoted)
	}
	return unsafe { nil }
}

fn promote_scoped_text_read_only(a &flat.FlatAst, value string) string {
	if id := a.text_ids[value] { return a.text_values[int(id) - 1] }
	return value.clone()
}

// promote_scoped_texts_parallel publishes every transform-scope-owned node
// text over the shared worker pool, replacing the serial canonicalize +
// promote pair for builds without retained regions. Returns false when no pool
// is available so the caller can run the serial walks instead.
pub fn promote_scoped_texts_parallel(mut a flat.FlatAst, scope voidptr) bool {
	n := a.nodes.len
	if isnil(a.worker_pool) || n < 65536 { return false }
	n_jobs := a.worker_pool.size() + 1
	chunk := (n + n_jobs - 1) / n_jobs
	mut args := []ScopedTextPromoteArgs{cap: n_jobs}
	for ji in 0 .. n_jobs {
		start := ji * chunk
		mut end := start + chunk
		if end > n {
			end = n
		}
		if start >= end { break }
		args << ScopedTextPromoteArgs{
			a:     a
			scope: scope
			start: start
			end:   end
		}
	}
	mut tasks := []workers.Task{cap: args.len}
	for ji in 0 .. args.len {
		tasks << workers.Task{
			run:        scoped_text_promote_thread
			arg:        unsafe { voidptr(&args[ji]) }
			force_sync: ji == 0
		}
	}
	a.worker_pool.run(tasks)
	return true
}

// CheckerCachePromoteArgs is the payload for one checker-cache promote worker.
struct CheckerCachePromoteArgs {
	tc              voidptr // &types.TypeChecker
	scope           voidptr
	start           int
	end             int
	generated_start int
}

fn worker_scope_free_thread(arg voidptr) voidptr {
	a := unsafe { &WorkerScopeFreeArgs(arg) }
	for i in a.start .. a.end {
		transform_worker_scope_free(a.scopes[i])
	}
	return unsafe { nil }
}

// checker_cache_promote_thread clones generated-range expression types for this
// worker's id range. Slot writes are range-disjoint; clones allocate in the
// worker's persistent arena, which is never released.
fn checker_cache_promote_thread(arg voidptr) voidptr {
	a := unsafe { &CheckerCachePromoteArgs(arg) }
	mut tc := unsafe { &types.TypeChecker(a.tc) }
	for idx in a.start .. a.end {
		if idx >= a.generated_start && idx < tc.expr_type_set.len && tc.expr_type_set[idx]
			&& idx < tc.expr_type_values.len {
			tc.expr_type_values[idx] = types.new_type_reference(types.Type(types.clone_owned_type(tc.expr_type_values[idx])))
		}
	}
	return unsafe { nil }
}

// free_worker_scopes_parallel releases independent retained worker arenas on
// the shared pool. Returns false when a serial release is cheaper or required.
fn free_worker_scopes_parallel(a &flat.FlatAst, scopes []voidptr) bool {
	if isnil(a.worker_pool) || scopes.len < 4 { return false }
	n_jobs := if scopes.len < a.worker_pool.size() + 1 {
		scopes.len
	} else {
		a.worker_pool.size() + 1
	}
	chunk := (scopes.len + n_jobs - 1) / n_jobs
	mut args := []WorkerScopeFreeArgs{cap: n_jobs}
	for ji in 0 .. n_jobs {
		start := ji * chunk
		mut end := start + chunk
		if end > scopes.len {
			end = scopes.len
		}
		if start >= end { break }
		args << WorkerScopeFreeArgs{
			scopes: scopes
			start:  start
			end:    end
		}
	}
	mut tasks := []workers.Task{cap: args.len}
	for ji in 0 .. args.len {
		tasks << workers.Task{
			run:        worker_scope_free_thread
			arg:        unsafe { voidptr(&args[ji]) }
			force_sync: ji == 0
		}
	}
	a.worker_pool.run(tasks)
	return true
}

// promote_scoped_checker_node_caches_parallel runs the per-id loops of the
// checker node-cache promotion over the shared worker pool. Returns false when
// no pool is available so the caller can run them serially instead.
pub fn promote_scoped_checker_node_caches_parallel(mut tc types.TypeChecker, a &flat.FlatAst, scope voidptr, generated_start int) bool {
	n := tc.resolved_calls.len
	if isnil(a.worker_pool) || n < 65536 || os.getenv('V3_NO_PAR_CHECKER_PROMOTE') != '' {
		return false
	}
	n_jobs := a.worker_pool.size() + 1
	chunk := (n + n_jobs - 1) / n_jobs
	mut args := []CheckerCachePromoteArgs{cap: n_jobs}
	for ji in 0 .. n_jobs {
		start := ji * chunk
		mut end := start + chunk
		if end > n {
			end = n
		}
		if start >= end { break }
		args << CheckerCachePromoteArgs{
			tc:              voidptr(tc)
			scope:           scope
			start:           start
			end:             end
			generated_start: generated_start
		}
	}
	mut tasks := []workers.Task{cap: args.len}
	for ji in 0 .. args.len {
		tasks << workers.Task{
			run:        checker_cache_promote_thread
			arg:        unsafe { voidptr(&args[ji]) }
			force_sync: ji == 0
		}
	}
	a.worker_pool.run(tasks)
	return true
}

// scan_scoped_text_flags_parallel fills `flags` (one byte per node id in
// [0, flags.len)) for nodes whose text is owned by `scope`, using the shared
// worker pool. Returns false when no pool is available so the caller can walk
// every node serially instead.
pub fn scan_scoped_text_flags_parallel(a &flat.FlatAst, scope voidptr, mut flags []u8) bool {
	return scan_scoped_text_flags_parallel_multi(a, [scope], mut flags)
}

// scan_scoped_text_flags_parallel_multi flags every node whose text is owned by
// any of `scopes`.
pub fn scan_scoped_text_flags_parallel_multi(a &flat.FlatAst, scopes []voidptr, mut flags []u8) bool {
	n := flags.len
	if isnil(a.worker_pool) || n < 65536 { return false }
	n_jobs := a.worker_pool.size() + 1
	chunk := (n + n_jobs - 1) / n_jobs
	mut args := []ScopedTextScanArgs{cap: n_jobs}
	for ji in 0 .. n_jobs {
		start := ji * chunk
		mut end := start + chunk
		if end > n {
			end = n
		}
		if start >= end { break }
		args << ScopedTextScanArgs{
			a:      a
			scopes: unsafe { voidptr(&scopes) }
			start:  start
			end:    end
			flags:  flags.data
		}
	}
	mut tasks := []workers.Task{cap: args.len}
	for ji in 0 .. args.len {
		tasks << workers.Task{
			run:        scoped_text_scan_thread
			arg:        unsafe { voidptr(&args[ji]) }
			force_sync: ji == 0
		}
	}
	a.worker_pool.run(tasks)
	return true
}

struct MonomorphChunkArgs {
	worker        voidptr              = unsafe { nil } // &Transformer
	claims        &MonomorphClaimState = unsafe { nil }
	is_master     bool
	worker_idx    int
	base_nodes    int
	base_children int
	node_start    int
	child_start   int
	struct_decls  map[u32]GenericStructDecl
	sum_decls     map[u32]GenericSumDecl
mut:
	roots         []NodeId
	emitted_specs []PendingGenericFnSpec
	generated     []string
	scan_nodes    []int
	struct_specs  map[u32]u32
	sum_specs     map[u32]GenericSpecContext
	scope         voidptr = unsafe { nil }
}

struct MonomorphScanArgs {
	a     &flat.FlatAst = unsafe { nil }
	start int
	end   int
mut:
	nodes []int
}

@[heap]
struct MonomorphClaimState {
mut:
	mu             &sync.Mutex = unsafe { nil }
	cond           &sync.Cond  = unsafe { nil }
	claimed        GenericFnSpecBoolMap
	type_instances u64
	limit_reached  bool
	queues         [][]PendingGenericFnSpec
	queue_costs    []i64
	remaining      int
}

fn monomorph_scan_thread(arg voidptr) voidptr {
	mut scan := unsafe { &MonomorphScanArgs(arg) }
	mut nodes := []int{cap: (scan.end - scan.start) / 16}
	for i in scan.start .. scan.end {
		if scan.a.nodes[i].kind in [.call, .index, .index_assign, .selector_assign] {
			nodes << i
		}
	}
	scan.nodes = unsafe { nodes }
	return unsafe { nil }
}

fn monomorph_chunk_thread(arg voidptr) voidptr {
	mut a := unsafe { &MonomorphChunkArgs(arg) }
	mut w := unsafe { &Transformer(a.worker) }
	mut scope := unsafe { nil }
	if !a.is_master {
		scope = transform_worker_scope_begin(w.scope_parallel_workers)
	}
	w.parallel_monomorph_worker = true
	// A worker can discover a nested specialization that another worker will
	// emit. Register that signature in the discovering worker immediately so
	// it can transform the current call with the correct return type.
	w.generic_signatures_pre_registered = false
	w.defer_nested_generic_emissions = true
	w.generic_clone_children.ensure_cap(65536)
	generated_start := w.a.nodes.len
	mut roots := []NodeId{cap: 64}
	mut emitted_specs := []PendingGenericFnSpec{cap: 64}
	mut generated := []string{}
	mut struct_specs := map[u32]u32{}
	mut sum_specs := map[u32]GenericSpecContext{}
	mut private_region := false
	mut claims := a.claims
	for {
		claims.mu.lock()
		mut queue_idx := 0
		for claims.remaining > 0 {
			mut heaviest := i64(0)
			for idx, cost in claims.queue_costs {
				if cost > heaviest {
					heaviest = cost
					queue_idx = idx
				}
			}
			if heaviest > 0 && claims.queues[queue_idx].len > 0 { break }
			claims.cond.wait()
		}
		if claims.remaining == 0 {
			claims.mu.unlock()
			break
		}
		if claims.queues[queue_idx].len == 0 {
			// A condition variable may wake spuriously. Recheck all queues.
			claims.mu.unlock()
			continue
		}
		spec := claims.queues[queue_idx].pop()
		claims.queue_costs[queue_idx] -= i64(w.generic_decl_source_cost(spec.decl))
		claims.mu.unlock()
		if !w.generic_specialization_registered(spec.decl, spec.args.ids) {
			value := specialized_generic_fn_value(spec.decl.node.value, spec.args.ids)
			w.register_specialized_fn_signature_value(spec.decl, value, spec.args.ids)
		}
		// What a specialization appends can be many times its source: an interface
		// conversion is lowered once per implementing type. Only a build of the
		// compiler keeps the fixed shared regions sized from that source; every other
		// build works on a private copy that can grow, as the transform stage does.
		if !private_region && (!w.building_v || !w.monomorph_worker_has_headroom(spec)) {
			w.detach_monomorph_worker_region(a.base_nodes, a.base_children, a.node_start, a.child_start, spec)
			private_region = true
		}
		spec_nodes_start := w.a.nodes.len
		root := w.emit_generic_fn_specialization(spec.decl, spec.args.ids)
		generated << w.generated_fn_used_names(spec.decl, root, spec.args.ids)
		for i in spec_nodes_start .. w.a.nodes.len {
			node := w.a.nodes[i]
			w.collect_generic_struct_specs_from_node(node, spec.decl.module, spec.decl.file, true, a.struct_decls, mut struct_specs)
			w.collect_generic_sum_specs_from_node(node, spec.decl.module, spec.decl.file, a.sum_decls, mut sum_specs)
		}
		roots << root
		emitted_specs << spec
		pending := w.pending_generic_fn_specs
		w.pending_generic_fn_specs = []PendingGenericFnSpec{}
		claims.mu.lock()
		for request in pending {
			if !claims.claimed.contains(request.key) {
				// Deduplicate before charging a nested request, including requests
				// discovered by different workers in the same batch.
				if w.max_generic_instances > 0
					&& u64(claims.claimed.len) + claims.type_instances >= w.max_generic_instances {
					claims.limit_reached = true
					w.pending_generic_fn_spec_keys.delete(request.key)
					continue
				}
				claims.claimed.set(request.key, true)
				target := monomorph_spec_worker(request.key, claims.queues.len)
				claims.queues[target] << request
				claims.queue_costs[target] += i64(w.generic_decl_source_cost(request.decl))
				claims.remaining++
			} else {
				w.pending_generic_fn_spec_keys.delete(request.key)
			}
		}
		claims.remaining--
		claims.cond.broadcast()
		claims.mu.unlock()
	}
	mut scan_nodes := []int{cap: (w.a.nodes.len - generated_start) / 8}
	for i in generated_start .. w.a.nodes.len {
		if w.a.nodes[i].kind in [.call, .index, .index_assign, .selector_assign] {
			scan_nodes << i
		}
	}
	if !a.is_master {
		w.worker_scope = scope
		transform_worker_scope_leave(scope)
	}
	a.roots = roots
	a.emitted_specs = emitted_specs
	a.generated = generated
	a.scan_nodes = scan_nodes.clone()
	a.struct_specs = struct_specs.move()
	a.sum_specs = sum_specs.move()
	a.scope = scope
	return unsafe { nil }
}

struct InterfaceBoxScanArgs {
	source voidptr = unsafe { nil } // &Transformer
	start  int
	end    int
	file   string
	module string
mut:
	worker voidptr = unsafe { nil } // &Transformer
	scope  voidptr = unsafe { nil }
}

fn interface_box_scan_thread(arg voidptr) voidptr {
	mut a := unsafe { &InterfaceBoxScanArgs(arg) }
	source := unsafe { &Transformer(a.source) }
	scope := transform_worker_scope_begin(source.scope_parallel_workers)
	wtc := source.tc.fork_for_parallel_transform(source.a)
	mut scan := source.fork_scan_worker(wtc)
	scan.cur_file = a.file
	scan.cur_module = a.module
	scan.tc.cur_file = a.file
	scan.tc.cur_module = a.module
	scan.interface_boxed_types_done = true
	scan.collect_interface_boxed_types_range(a.start, a.end)
	transform_worker_scope_leave(scope)
	a.worker = voidptr(scan)
	a.scope = scope
	return unsafe { nil }
}

fn (mut t Transformer) prepare_parallel_monomorph_scan(start int, end int) bool {
	if isnil(t.a.worker_pool) || end - start < 65536 { return false }
	n_jobs := t.a.worker_pool.size() + 1
	chunk := (end - start + n_jobs - 1) / n_jobs
	mut args := []MonomorphScanArgs{cap: n_jobs}
	for ji in 0 .. n_jobs {
		chunk_start := start + ji * chunk
		chunk_end := int_min(chunk_start + chunk, end)
		if chunk_start >= chunk_end { break }
		args << MonomorphScanArgs{
			a:     t.a
			start: chunk_start
			end:   chunk_end
		}
	}
	mut tasks := []workers.Task{cap: args.len}
	for ji in 0 .. args.len {
		tasks << workers.Task{
			run:        monomorph_scan_thread
			arg:        unsafe { voidptr(&args[ji]) }
			force_sync: ji == 0
		}
	}
	t.a.worker_pool.run(tasks)
	mut count := 0
	for arg in args {
		count += arg.nodes.len
	}
	mut nodes := []int{cap: count}
	for arg in args {
		nodes << arg.nodes
	}
	t.parallel_monomorph_scan_nodes = unsafe { nodes }
	t.parallel_monomorph_scan_start = start
	t.parallel_monomorph_scan_end = end
	return true
}

// Serial user builds also need to release specialization scratch between batches.
// This path runs synchronously and never creates or dispatches a worker pool.
fn (mut t Transformer) run_serial_scoped_monomorphize_specs(specs []PendingGenericFnSpec, mut emitted GenericFnSpecBoolMap, mut generated []string) bool {
	$if linux && arm64 {
		return false
	}
	if !t.scope_parallel_workers || !t.scoped_monomorphize || isnil(t.tc)
		|| t.tc.checker_fixture_mode || specs.len == 0 || t.emits_directly(specs) {
		return false
	}
	return t.run_scoped_monomorphize_specs(specs, mut emitted, mut generated)
}

fn (mut t Transformer) run_parallel_monomorphize_specs(specs []PendingGenericFnSpec, struct_decls map[u32]GenericStructDecl, sum_decls map[u32]GenericSumDecl, mut emitted GenericFnSpecBoolMap, mut generated []string) bool {
	$if linux && arm64 {
		// Shared append-only AST regions intermittently corrupt the heap on
		// Linux/ARM64. Keep the safe serial monomorphizer on that target while
		// retaining the other parallel compiler stages.
		return false
	}
	if specs.len == 0 { return false }
	if t.scope_parallel_workers && t.scoped_monomorphize
		&& should_use_scoped_monomorphize(t.a.nodes.len, specs.len) {
		// Keep specialization scratch bounded, but run each bounded batch on the
		// shared worker pool. The old path emitted every specialization serially,
		// which made large user projects spend tens of seconds in this drain loop.
		mut start := 0
		for start < specs.len {
			end := if start + scoped_monomorph_batch_specs < specs.len {
				start + scoped_monomorph_batch_specs
			} else {
				specs.len
			}
			if !t.run_parallel_monomorphize_specs_impl(specs[start..end], struct_decls,
				sum_decls, mut emitted, mut generated, false) {
				return false
			}
			if t.generic_instantiation_limit_reported { break }
			start = end
		}
		return true
	}
	return t.run_parallel_monomorphize_specs_impl(specs, struct_decls, sum_decls, mut emitted,
		mut generated, true)
}

fn (mut t Transformer) run_parallel_monomorphize_specs_impl(specs []PendingGenericFnSpec, struct_decls map[u32]GenericStructDecl, sum_decls map[u32]GenericSumDecl, mut emitted GenericFnSpecBoolMap, mut generated []string, allow_direct bool) bool {
	if specs.len == 0 || (allow_direct && t.emits_directly(specs)) { return false }
	if isnil(t.a.worker_pool) {
		worker_count := runtime.nr_jobs() - 1
		if worker_count <= 0 { return false }
		t.a.worker_pool = workers.new(worker_count)
	}
	available_jobs := t.a.worker_pool.size() + 1
	configured_jobs := os.getenv('V3_MONOMORPH_JOBS').int()
	job_limit := monomorph_job_limit(available_jobs, t.a.nodes.len, configured_jobs)
	n_jobs := monomorph_job_count(job_limit, specs.len)
	if n_jobs <= 1 { return false }
	debug_started := time.ticks()
	base_nodes := t.a.nodes.len
	base_children := t.a.children.len
	// Initial call sites can expose a much larger nested generic closure.
	// Give every append-only worker region enough headroom for that closure;
	// the arrays still retain only the nodes actually merged by the master.
	// Keep a full nested-specialization cushion per worker. A single shared
	// cushion gets divided into tiny regions and makes normal compiler-sized
	// batches detach, copying the entire immutable base AST in every worker.
	// The private growing fallback below remains available for truly uneven
	// batches that exceed their region.
	// Volt's measured closure averages about 1k nodes per specialization,
	// with the largest hash partition below 130k nodes. Keep enough shared
	// space for the normal closure without forcing the backing slabs to grow
	// to several times their retained size. An unusually uneven partition
	// still uses the private-region fallback below.
	node_reserve := specs.len * 256 + n_jobs * 196608
	child_reserve := specs.len * 320 + n_jobs * 229376
	t.a.nodes.ensure_cap(base_nodes + node_reserve)
	t.a.children.ensure_cap(base_children + child_reserve)
	t.monomorph_profile('mono capacity: ${time.ticks() - debug_started} ms')
	mut node_pool := t.a.nodes.cap - base_nodes
	mut child_pool := t.a.children.cap - base_children
	// The regression test deliberately makes every region tiny so private
	// growth is covered without needing a multi-million-node input.
	if os.getenv('V3_TEST_MONOMORPH_GROW') == '1' {
		node_pool = n_jobs * 64
		child_pool = n_jobs * 64
	}
	mut node_starts := []int{len: n_jobs + 1}
	mut child_starts := []int{len: n_jobs + 1}
	for i in 0 .. n_jobs + 1 {
		node_starts[i] = base_nodes + node_pool * i / n_jobs
		child_starts[i] = base_children + child_pool * i / n_jobs
	}
	// Each monomorph worker can lift function literals while specializing its
	// generic bodies. Give every worker a disjoint deterministic name range;
	// private checker snapshots cannot see names created concurrently by peers.
	t.global_temp_counter = node_starts[0]

	// Monomorphization uses a fresh Transformer, so its declaration cache has
	// not been warmed by the earlier function-body transform. Build it before
	// the forks; lazy initialization from several workers corrupts the map.
	t.prepare_parallel_call_param_types()
	// Classify array constants on the master too, so the workers share one
	// read-only cache instead of each rescanning the AST per constant.
	t.precompute_const_array_fixed_storage()
	// Reflected generic JSON bodies query loop-variable roles while every
	// specialization is cloned. Build the immutable source-template index once
	// on the master instead of making every worker scan the multi-million-node
	// AST independently on its first reflected field.
	t.prepare_comptime_reflected_for_roles()
	t.tc.freeze_type_cache_for_forks()
	setup_scope := transform_worker_scope_begin(t.scope_parallel_workers)
	decls := t.cached_generic_fn_decls()
	mut claims := &MonomorphClaimState{
		mu:          sync.new_mutex()
		claimed:     GenericFnSpecBoolMap{}
		queues:      [][]PendingGenericFnSpec{len: n_jobs}
		queue_costs: []i64{len: n_jobs}
		remaining:   specs.len
	}
	claims.cond = sync.new_cond(claims.mu)
	// While workers run, even the master's local maps change. Seed the shared
	// ledger before dispatch with earlier results and all reserved batches.
	if t.max_generic_instances > 0 {
		claims.type_instances = u64(t.generic_struct_specs_cache.len) + u64(t.generic_sum_specs_cache.len)
		for _, entries in t.generic_fn_spec_nodes.buckets {
			for entry in entries {
				claims.claimed.set(entry.key, true)
			}
		}
		for _, entries in t.pending_generic_fn_spec_keys.buckets {
			for entry in entries {
				claims.claimed.set(entry.key, true)
			}
		}
	}
	for spec in specs {
		if !claims.claimed.contains(spec.key) {
			claims.claimed.set(spec.key, true)
		}
		target := monomorph_spec_worker(spec.key, n_jobs)
		claims.queues[target] << spec
		claims.queue_costs[target] += i64(t.generic_decl_source_cost(spec.decl))
	}
	mut args := []MonomorphChunkArgs{len: n_jobs}
	args[0] = MonomorphChunkArgs{
		worker:        voidptr(t)
		claims:        claims
		is_master:     true
		worker_idx:    0
		base_nodes:    base_nodes
		base_children: base_children
		node_start:    node_starts[0]
		child_start:   child_starts[0]
		struct_decls:  struct_decls
		sum_decls:     sum_decls
	}
	for ci in 1 .. n_jobs {
		mut view := shared_region_view(mut t.a, node_starts[ci], node_starts[ci + 1], child_starts[ci], child_starts[ci + 1])
		view.specialized_fn_nodes = map[int]bool{}
		view.specialized_fn_modules = map[int]string{}
		view.specialized_fn_files = map[int]string{}
		mut wtc := t.tc.fork_for_parallel_transform(view)
		mut w := t.fork_worker(view, wtc)
		w.specialization_profile = t.specialization_profile.fork()
		w.global_temp_counter = node_starts[ci]
		w.generic_fn_decls_cache = decls.clone()
		w.generic_fn_decls_ready = true
		w.generic_receiver_methods_by_name = t.generic_receiver_methods_by_name.clone()
		w.generic_decl_name_tails = t.generic_decl_name_tails.clone()
		w.generic_static_method_names = t.generic_static_method_names.clone()
		w.generic_decl_name_tails_count = t.generic_decl_name_tails_count
		args[ci] = MonomorphChunkArgs{
			worker:        voidptr(w)
			claims:        claims
			worker_idx:    ci
			base_nodes:    base_nodes
			base_children: base_children
			node_start:    node_starts[ci]
			child_start:   child_starts[ci]
			struct_decls:  struct_decls
			sum_decls:     sum_decls
		}
	}

	// The caller can itself be a scoped worker sharing its parent's immutable
	// signature base. This algorithm moves and mutates those maps, so detach
	// once before taking ownership of their storage.
	t.ensure_private_signature_maps()
	mut master_tc := unsafe { &types.TypeChecker(voidptr(t.tc)) }
	master_tc.ensure_private_transform_signatures()
	mut shared_fn_ret_types := t.fn_ret_types.move()
	mut shared_receiver_index := t.receiver_method_suffix_index.move()
	t.parallel_monomorph_scan_nodes = []int{}
	t.parallel_monomorph_struct_specs = map[u32]u32{}
	t.parallel_monomorph_sum_specs = map[u32]GenericSpecContext{}
	t.parallel_monomorph_scan_start = base_nodes
	t.fn_ret_types = shared_fn_ret_types.clone()
	t.receiver_method_suffix_index = shared_receiver_index.clone()
	original_nodes_cap := t.a.nodes.cap
	original_children_cap := t.a.children.cap
	original_nodes_data := t.a.nodes.data
	original_children_data := t.a.children.data
	unsafe {
		t.a.nodes.cap = node_starts[1]
		t.a.nodes.flags.set(.nogrow)
		t.a.children.cap = child_starts[1]
		t.a.children.flags.set(.nogrow)
	}
	mut tasks := []workers.Task{cap: n_jobs}
	for ci in 0 .. n_jobs {
		tasks << workers.Task{
			run:        monomorph_chunk_thread
			arg:        unsafe { voidptr(&args[ci]) }
			force_sync: ci == 0
		}
	}
	transform_worker_scope_leave(setup_scope)
	t.monomorph_profile('mono setup: ${time.ticks() - debug_started} ms')
	any_started := t.a.worker_pool.run(tasks)
	if claims.limit_reached {
		t.report_generic_instantiation_limit('generic functions')
	}
	t.monomorph_profile('mono workers: ${time.ticks() - debug_started} ms')
	unsafe {
		if t.a.nodes.data == original_nodes_data {
			t.a.nodes.cap = original_nodes_cap
		}
		t.a.nodes.flags.clear(.nogrow)
		if t.a.children.data == original_children_data {
			t.a.children.cap = original_children_cap
		}
		t.a.children.flags.clear(.nogrow)
	}
	// Worker regions still alias the original backing arrays. Compact them in
	// place when every destination remains before the next unmerged shared
	// region. Uneven/private regions can violate that ordering, so retain the
	// private master copy as the safe fallback for those batches.
	mut merged_nodes_cap := base_nodes
	mut merged_children_cap := base_children
	for ci in 0 .. n_jobs {
		w := unsafe { &Transformer(args[ci].worker) }
		merged_nodes_cap += w.a.nodes.len - node_starts[ci]
		merged_children_cap += w.a.children.len - child_starts[ci]
	}
	merge_in_place := t.monomorph_regions_can_merge_in_place(args, node_starts, child_starts, original_nodes_data, original_children_data, original_nodes_cap, original_children_cap, base_nodes, base_children)
	if !merge_in_place && t.a.nodes.data == original_nodes_data {
		nodes := clone_monomorph_node_region(t.a.nodes, base_nodes, base_nodes, merged_nodes_cap)
		unsafe {
			t.a.nodes.flags.set(.nofree)
		}
		t.a.nodes = nodes
		t.a.file_node_ids = []i32{}
	}
	if !merge_in_place && t.a.children.data == original_children_data {
		children := clone_monomorph_child_region(t.a.children, base_children, base_children, merged_children_cap)
		unsafe {
			t.a.children.flags.set(.nofree)
		}
		t.a.children = children
	}
	master_fn_ret_types := t.fn_ret_types.move()
	master_receiver_index := t.receiver_method_suffix_index.move()
	t.fn_ret_types = shared_fn_ret_types.move()
	t.receiver_method_suffix_index = shared_receiver_index.move()
	for name, ret_id in master_fn_ret_types.ids {
		t.fn_ret_types.set_id(name, ret_id)
	}
	for name, receiver in master_receiver_index {
		t.receiver_method_suffix_index[name] = receiver
	}

	for ci in 0 .. n_jobs {
		// args[ci].worker is a &Transformer stored as a voidptr: the master `t`
		// itself for ci == 0 (round-tripped through voidptr(t) at setup), otherwise a
		// worker forked by fork_worker. worker_pool.run() above already joined every
		// chunk thread, so each worker is finished and its region fully written, and
		// the workers stay live for this merge (args owns them and their arenas back
		// the merged regions), so reinterpreting the pointer here is sound.
		mut w := unsafe { &Transformer(args[ci].worker) }
		t.monomorph_profile('mono worker ${ci}: ${args[ci].emitted_specs.len} specs, ${w.a.nodes.len - node_starts[ci]} nodes, ${w.a.children.len - child_starts[ci]} children')
		mut node_shift := 0
		if ci > 0 {
			t.specialization_profile.merge(w.specialization_profile)
			node_shift = t.a.nodes.len - node_starts[ci]
			t.merge_worker_used_fns(w)
			t.merge_worker(w, []FnWorkItem{}, node_starts[ci], child_starts[ci], false)
			for key, boxed in w.interface_boxed_types {
				if boxed && key !in t.interface_boxed_types {
					t.interface_boxed_types[key] = true
				}
			}
			for key in w.generic_specialization_args_log {
				spec_args := w.generic_specialization_args.key_ids(key) or { continue }
				if !t.generic_specialization_args.contains_key(key) {
					// Copy the numeric array: the worker's copy is
					// backed by its scratch arena, which is released after the
					// merge (a later pass re-seeds from these recorded args).
					t.generic_specialization_args.set_key_ids(key, spec_args)
				}
			}
			// Every emitted worker specialization is registered by the master below.
			// Importing the worker's private log would duplicate materialization work.
		}
		for idx in args[ci].scan_nodes {
			t.parallel_monomorph_scan_nodes << idx + node_shift
		}
		for spec, base in args[ci].struct_specs {
			t.parallel_monomorph_struct_specs[spec] = base
		}
		for spec, context in args[ci].sum_specs {
			t.parallel_monomorph_sum_specs[spec] = GenericSpecContext{
				base:   context.base
				file:   context.file.clone()
				module: context.module.clone()
			}
		}
		t.ensure_node_context_map_capacity()
		for idx, spec in args[ci].emitted_specs {
			root := NodeId(int(args[ci].roots[idx]) + node_shift)
			// A chunk worker can emit a specialization another worker discovered, so
			// the declaration it carries can live in that worker's scratch arena.
			// Publish a copy the master arena owns instead (vlang/v#28489).
			decl := clone_monomorph_worker_decl(spec.decl)
			t.record_monomorph_cache_spec(spec.key, decl.key, decl.module, spec.args.ids)
			if !t.generic_specialization_registered(decl, spec.args.ids) {
				value := specialized_generic_fn_value(decl.node.value, spec.args.ids)
				t.register_specialized_fn_signature_value(decl, value, spec.args.ids)
			}
			t.generic_fn_spec_nodes.set(spec.key, root)
			t.a.specialized_fn_nodes[int(root)] = true
			t.a.specialized_fn_modules[int(root)] = decl.module
			t.a.specialized_fn_files[int(root)] = decl.file
			t.mark_node_context(root, decl.module, decl.file)
			emitted.set(generic_fn_spec_key(decl.key, spec.args.ids), true)
			t.pending_generic_fn_spec_keys.delete(spec.key)
		}
		for name in args[ci].generated {
			generated << name.clone()
		}
		if ci > 0 {
			for pending in w.pending_generic_fn_specs {
				t.request_generic_fn_specialization(clone_monomorph_worker_decl(pending.decl),
					pending.args.ids)
			}
		}
		t.monomorph_profile('mono merged worker ${ci}: ${time.ticks() - debug_started} ms')
	}
	for ci in 1 .. n_jobs {
		if args[ci].scope != unsafe { nil } {
			t.monomorph_worker_scopes << args[ci].scope
		}
	}
	t.parallel_monomorph_worker = false
	t.generic_signatures_pre_registered = false
	t.global_temp_counter = node_starts[n_jobs]
	t.parallel_monomorph_scan_end = t.a.nodes.len
	t.tc.unfreeze_type_cache_after_forks()
	t.parallel_monomorph_scan_nodes = t.parallel_monomorph_scan_nodes.clone()
	mut owned_struct_specs := map[u32]u32{}
	for spec, base_id in t.parallel_monomorph_struct_specs {
		owned_struct_specs[spec] = base_id
	}
	t.parallel_monomorph_struct_specs = owned_struct_specs.move()
	mut owned_sum_specs := map[u32]GenericSpecContext{}
	for spec, context in t.parallel_monomorph_sum_specs {
		owned_sum_specs[spec] = GenericSpecContext{
			base:   context.base
			file:   context.file.clone()
			module: context.module.clone()
		}
	}
	t.parallel_monomorph_sum_specs = owned_sum_specs.move()
	t.monomorph_worker_scopes << setup_scope
	t.monomorph_profile('mono merge: ${time.ticks() - debug_started} ms')
	return any_started
}

// clone_monomorph_worker_decl copies the declaration text a monomorph worker
// put together while it was running into the arena that is current here.
// Workers resolve and lift specialization declarations inside their own scratch
// arena, which is released right after the batch merges; publishing the
// worker's own strings would leave the master's signature and context tables
// holding released memory (`string` comparisons then read unmapped bytes).
fn clone_monomorph_worker_decl(decl GenericFnDecl) GenericFnDecl {
	mut node := decl.node
	node.value = decl.node.value.clone()
	return GenericFnDecl{
		id:     decl.id
		node:   node
		file:   decl.file.clone()
		module: decl.module.clone()
		key:    decl.key.clone()
	}
}

// run_scoped_monomorphize_specs emits a bounded number of specializations in a
// private AST/checker view, merges their persistent output, and releases all
// per-specialization scratch before continuing with the next batch.
fn (mut t Transformer) run_scoped_monomorphize_specs(specs []PendingGenericFnSpec, mut emitted GenericFnSpecBoolMap, mut generated []string) bool {
	if specs.len == 0 { return false }
	// A transformer that owns its declaration parameter maps lends them to each
	// batch's workers only while they run (see the batch loop below).
	param_types_owned := !t.call_param_types_decl_shared
	// Workers treat declaration parameter metadata as immutable. Build the lazy
	// index in the parent arena before a scoped worker can grow its backing map.
	t.prepare_parallel_call_param_types()
	// Classify array constants in the parent arena before forking, so every
	// batch shares one read-only cache instead of rescanning the AST.
	t.precompute_const_array_fixed_storage()
	// Serial batches need the same immutable reflected-loop index as parallel
	// workers; otherwise each batch rescans the entire growing AST for JSON fields.
	t.prepare_comptime_reflected_for_roles()
	// A scoped transformer can itself be a fork whose signature tables still
	// point at its parent's read-only base. Detach before pre-registering the
	// batch, rather than mutating storage another worker may be reading.
	t.ensure_private_signature_maps()
	t.tc.ensure_private_transform_signatures()
	// Every batch's checker copies the receiver/method suffix index. Rebuilt with
	// room for three entries per signature, it holds few enough that each copy
	// compacted it entry by entry. A compacted copy keeps the entries and their
	// order, so copy it once here and let the batches copy that. The checker is
	// shared as `&TypeChecker`, but no batch reads it yet.
	unsafe {
		mut master_tc := &types.TypeChecker(voidptr(t.tc))
		master_tc.receiver_method_suffix_index = master_tc.receiver_method_suffix_index.clone()
	}
	t.tc.freeze_type_cache_for_forks()
	defer {
		t.tc.unfreeze_type_cache_after_forks()
	}
	decls := t.cached_generic_fn_decls()
	mut start := 0
	for start < specs.len && !t.generic_instantiation_limit_reported {
		end := if start + scoped_monomorph_batch_specs < specs.len {
			start + scoped_monomorph_batch_specs
		} else {
			specs.len
		}
		base_nodes := t.a.nodes.len
		base_children := t.a.children.len
		node_headroom := (end - start) * scoped_monomorph_spec_node_headroom +
			scoped_monomorph_base_node_headroom
		child_headroom := (end - start) * scoped_monomorph_spec_child_headroom +
			scoped_monomorph_base_child_headroom
		if t.a.nodes.cap < base_nodes + node_headroom
			|| t.a.children.cap < base_children + child_headroom {
			// The tree outlives this stage, so its storage grows in the arena that
			// holds it. Grown in the stage arena, the whole tree would have to be
			// copied out again before that arena is released.
			parent_state := transform_stage_scope_suspend(t.stage_scope)
			t.a.nodes.ensure_cap(base_nodes + node_headroom)
			t.a.children.ensure_cap(base_children + child_headroom)
			transform_stage_scope_resume(t.stage_scope, parent_state)
		}
		for spec in specs[start..end] {
			if !t.generic_specialization_registered(spec.decl, spec.args.ids) {
				value := specialized_generic_fn_value(spec.decl.node.value, spec.args.ids)
				t.register_specialized_fn_signature_value(spec.decl, value, spec.args.ids)
			}
		}
		if param_types_owned {
			// The batch's workers read the maps in place; a worker that has to
			// write them detaches its own copy first.
			t.call_param_types_decl_shared = true
		}
		// The batch reads this transformer's reflection index for the nodes below
		// it, instead of indexing the whole arena again in every batch.
		t.ensure_comptime_method_index()
		scope := t.begin_mono_batch_scratch()
		// The batch runs on this thread while this transformer is idle. Most
		// batches never look up a parent, so the base index is built on demand.
		mut wast := shared_region_view_lazy_parents(mut t.a, base_nodes, t.a.nodes.cap, base_children,
			t.a.children.cap)
		unsafe {
			// The reserve above is sized from the specializations' source, and what
			// one appends can be many times that. Nothing else uses this tree while
			// the batch runs, so a batch that outgrows it moves to a block of its own
			// and take_back_grown_batch_tree copies the result back.
			wast.nodes.flags.clear(.nogrow)
			wast.children.flags.clear(.nogrow)
		}
		wast.specialized_fn_nodes = map[int]bool{}
		mut wtc := t.tc.fork_for_parallel_transform(wast)
		wtc.ensure_private_transform_signatures()
		// The batch runs on this thread while this transformer is idle, so the
		// worker reads the used set in place through its parent instead of
		// copying it, and keeps only its own additions for the merge below.
		mut w := if t.retain_worker_results {
			t.fork_worker(wast, wtc)
		} else {
			// The worker also reads the recorded specialization arguments in place
			// through its parent, and logs its own additions for the merge below.
			// A transformer that is itself reading through a parent keeps the copy:
			// the lookups follow one parent only.
			t.fork_worker_with_state(wast, wtc, false, !isnil(t.generic_specialization_args_parent))
		}
		w.specialization_profile = t.specialization_profile.fork()
		// Log the worker's writes to the shared nodes below the batch, so that
		// publication after the batch can skip every node the batch left alone.
		w.scoped_base_nodes = base_nodes
		w.inherit_comptime_method_index(t)
		if param_types_owned && w.call_param_types_decl_shared {
			// Every specialization registers its declaration, so the worker detaches
			// the lent declaration parameter maps on its first write. Make that
			// private copy here, borrowing the keys of this transformer's maps: they
			// outlive the copy, which is released with `scope`.
			unsafe {
				map_clone_sharing_keys(&w.call_param_types_decl_index, &t.call_param_types_decl_index)
			}
			w.call_param_types_decl_cache = t.call_param_types_decl_cache.clone()
			w.call_param_types_decl_shared = false
		}
		// Lifted function literals and other synthesized symbols are named from
		// this counter. Batches run one after another, so let every batch continue
		// the master's sequence: with a per-batch counter the same `__anon_fn_N`
		// name would be reused for different closures, and the module-keyed
		// signature table would then give one of them the other's signature.
		w.global_temp_counter = t.global_temp_counter
		// The worker and its tables are released with `scope`, before the keys
		// of the tables it copies, so the copies borrow those keys.
		w.fn_ret_types = t.fn_ret_types.fork_sharing_keys()
		unsafe {
			map_clone_sharing_keys(&w.receiver_method_suffix_index, &t.receiver_method_suffix_index)
		}
		w.signature_maps_shared = false
		w.signature_keys_borrowed = false
		w.generic_fn_decls_cache = decls.clone()
		w.generic_fn_decls_ready = true
		w.generic_receiver_methods_by_name = t.generic_receiver_methods_by_name.clone()
		w.generic_decl_name_tails = t.generic_decl_name_tails.clone()
		w.generic_static_method_names = t.generic_static_method_names.clone()
		w.generic_decl_name_tails_count = t.generic_decl_name_tails_count
		w.parallel_monomorph_worker = true
		w.generic_signatures_pre_registered = false
		w.defer_nested_generic_emissions = true
		w.generic_clone_children.ensure_cap(65536)
		mut roots := []NodeId{cap: end - start}
		mut emitted_specs := []PendingGenericFnSpec{cap: end - start}
		mut generated_names := []string{}
		for spec in specs[start..end] {
			if t.generic_fn_spec_nodes.contains(spec.key) { continue }
			root := w.emit_generic_fn_specialization(spec.decl, spec.args.ids)
			generated_names << w.generated_fn_used_names(spec.decl, root, spec.args.ids)
			roots << root
			emitted_specs << spec
		}
		t.specialization_profile.merge(w.specialization_profile)
		// The emitted specs can carry worker-owned argument strings. Copy key and
		// arguments while the worker scope is still alive, but with that scope
		// suspended so the copies land in the arena the merge loops below use:
		// reading the worker strings after `transform_worker_scope_leave()` would
		// be a use-after-free (vlang/v#28489).
		mut owned_emitted_specs := []PendingGenericFnSpec{cap: emitted_specs.len}
		worker_scope_state := transform_stage_scope_suspend(scope)
		for spec in emitted_specs {
			owned_emitted_specs << PendingGenericFnSpec{
				decl: clone_monomorph_worker_decl(spec.decl)
				args: spec.args.clone()
				key:  spec.key.clone_owned()
			}
		}
		transform_stage_scope_resume(scope, worker_scope_state)
		w.worker_scope = scope
		transform_worker_scope_leave(scope)
		if param_types_owned {
			// The workers ran on this thread and are done: the maps that they read
			// belong to this transformer alone again. The declarations registered
			// below extend them in place instead of cloning them once per batch.
			t.call_param_types_decl_shared = false
		}
		// The batch consumed part of the synthesized-name sequence; keep numbering
		// the next batch (and the following materialization passes) after it.
		t.global_temp_counter = w.global_temp_counter

		t.take_back_grown_batch_tree(w, base_nodes, base_children)
		node_shift := t.a.nodes.len - base_nodes
		// The parent pre-registered the generic signatures, but the worker can
		// also lift function literals. Publish those additional signatures before
		// releasing its scope; the merge skips existing entries and owns its copies.
		t.merge_worker_used_fns(w)
		t.merge_worker(w, []FnWorkItem{}, base_nodes, base_children, false)
		// Interface conversions discovered in this batch drive method specialization
		// in later rounds. Source spelling pair IDs outlive the worker's arena.
		for key, boxed in w.interface_boxed_types {
			if boxed && key !in t.interface_boxed_types {
				t.interface_boxed_types[key] = true
			}
		}
		for key in w.generic_specialization_args_log {
			spec_args := w.generic_specialization_args.key_ids(key) or { continue }
			if !t.generic_specialization_args.contains_key(key) {
				t.generic_specialization_args.set_key_ids(key, spec_args)
			}
		}
		for pending in w.pending_generic_fn_specs {
			// The queue keeps this declaration past the batch, so publish a copy
			// the master arena owns (vlang/v#28489).
			t.request_generic_fn_specialization(clone_monomorph_worker_decl(pending.decl),
				pending.args.ids)
		}
		for idx, spec in owned_emitted_specs {
			root := NodeId(int(roots[idx]) + node_shift)
			// Re-record the spec from the master: `record_monomorph_cache_spec`
			// copies the numeric argument array into the arena that is current here
			// (the parent), while the worker's copies die with `scope`.
			t.record_monomorph_cache_spec(spec.key, spec.decl.key, spec.decl.module,
				spec.args.ids)
			if !t.generic_specialization_registered(spec.decl, spec.args.ids) {
				value := specialized_generic_fn_value(spec.decl.node.value, spec.args.ids)
				t.register_specialized_fn_signature_value(spec.decl, value, spec.args.ids)
			}
			t.generic_fn_spec_nodes.set(spec.key, root)
			t.a.specialized_fn_nodes[int(root)] = true
			t.mark_node_context(root, spec.decl.module, spec.decl.file)
			// The worker's declaration index is private and dies with its scope.
			name := t.a.node(root).value.clone()
			t.add_call_param_types_decl_key(name, int(root), spec.decl.file, spec.decl.module)
			t.add_call_param_types_decl_key(transform_qualified_fn_name(spec.decl.module, name),
				int(root), spec.decl.file, spec.decl.module)
			emitted.set(generic_fn_spec_key(spec.decl.key, spec.args.ids), true)
			t.pending_generic_fn_spec_keys.delete(spec.key)
		}
		for name in generated_names {
			generated << name.clone()
		}
		if t.stage_scope != unsafe { nil } {
			// The worker logged every node below `base_nodes` that it wrote (see
			// `w.scoped_base_nodes` above). A node the batch did not write cannot
			// name its arena, so only those nodes and the appended range need the
			// publication pass. Read the worker's log before its arena is released.
			restricted := w.scope_parallel_workers && w.scoped_base_nodes == base_nodes
			written_base := if restricted {
				sorted_unique_written_base_nodes(w.scoped_owned_base_log, base_nodes)
			} else {
				[]int{}
			}
			parent_state := transform_stage_scope_suspend(t.stage_scope)
			// A batch leaves its texts in a few nodes. A node without a payload
			// whose value text lies outside the addresses of the batch arena owns
			// nothing there. `node.typ` is an interned source-type ID, not a string,
			// and its spelling lives in the process-wide table, so it never needs
			// this check. (`node.typ.str` here would be a method value on the u32,
			// which allocated a closure per node.)
			scope_lo, scope_hi := transform_scope_address_range(scope)
			// The blocks of the batch arena are spread over the address space, so
			// about half of the AST falls between scope_lo and scope_hi. Remember the
			// last interval found to hold no block of the arena: neighbouring nodes
			// mostly point into the same source or text block.
			mut unowned := ScopedTextInterval{}
			if restricted {
				for idx in written_base {
					t.publish_scoped_batch_node(idx, scope, scope_lo, scope_hi, mut unowned)
				}
				for idx in base_nodes .. t.a.nodes.len {
					t.publish_scoped_batch_node(idx, scope, scope_lo, scope_hi, mut unowned)
				}
			} else {
				for idx in 0 .. t.a.nodes.len {
					t.publish_scoped_batch_node(idx, scope, scope_lo, scope_hi, mut unowned)
				}
			}
			transform_stage_scope_resume(t.stage_scope, parent_state)
		} else {
			for idx in 0 .. t.a.nodes.len {
				t.promote_scoped_node_to_current(idx, scope)
			}
		}
		start = end
	}
	return true
}

// begin_mono_batch_scratch makes the arena of a serial specialization batch
// current. The batches of a drain run one after another and publish everything
// that outlives them before the next one starts, so they rewind one arena
// instead of mapping and faulting in a new one each.
fn (mut t Transformer) begin_mono_batch_scratch() voidptr {
	if t.mono_batch_scratch != unsafe { nil }
		&& transform_worker_scope_reenter(t.mono_batch_scratch, monomorph_batch_arena_keep_bytes) {
		return t.mono_batch_scratch
	}
	transform_worker_scope_free(t.mono_batch_scratch)
	t.mono_batch_scratch = transform_worker_scope_begin(true)
	return t.mono_batch_scratch
}

// free_mono_batch_scratch releases the arena of the serial specialization batches.
fn (mut t Transformer) free_mono_batch_scratch() {
	transform_worker_scope_free(t.mono_batch_scratch)
	t.mono_batch_scratch = unsafe { nil }
}

// ScopedTextInterval caches the last address interval known to hold no block
// of the detached arenas being scanned.
struct ScopedTextInterval {
mut:
	lo uint
	hi uint
}

// sorted_unique_written_base_nodes returns the distinct logged node ids below
// `base_nodes` in ascending order, the order of a full AST publication pass.
fn sorted_unique_written_base_nodes(log []NodeId, base_nodes int) []int {
	mut ids := []int{cap: log.len}
	for id in log {
		idx := int(id)
		if idx >= 0 && idx < base_nodes {
			ids << idx
		}
	}
	if ids.len < 2 { return ids }
	ids.sort_with_compare(compare_scoped_node_ids)
	mut unique := []int{cap: ids.len}
	for idx in ids {
		if unique.len == 0 || unique[unique.len - 1] != idx {
			unique << idx
		}
	}
	return unique
}

fn compare_scoped_node_ids(a &int, b &int) int {
	if *a < *b { return -1 }
	if *a > *b { return 1 }
	return 0
}

// publish_scoped_batch_node re-homes the texts and payload of node `idx` that
// still live in the settled batch arena `scope`.
@[direct_array_access]
fn (mut t Transformer) publish_scoped_batch_node(idx int, scope voidptr, scope_lo uint, scope_hi uint, mut unowned ScopedTextInterval) {
	mut node := unsafe { &t.a.nodes[idx] }
	if node.payload != 0 {
		t.clone_scoped_worker_node(idx, scope)
		return
	}
	value_address := uint(node.value.str)
	if value_address < scope_lo || value_address >= scope_hi || node.value.len == 0 { return }
	// The rest of clone_scoped_worker_node for a node without a payload.
	// canonicalize_source_value only rewrites a node with an indexed type
	// operand; test that here instead of calling it for every node.
	if node.source_value != 0 || (u8(node.kind) < 64
		&& (flat.source_value_kinds >> u8(node.kind)) & 1 != 0) {
		node.canonicalize_source_value()
		if node.value.len == 0 { return }
	}
	if value_address >= unowned.lo && value_address < unowned.hi { return }
	lo, hi := transform_scope_unowned_interval(scope, node.value.str)
	if hi > lo {
		unowned.lo = lo
		unowned.hi = hi
		return
	}
	_, value := t.a.intern_text(node.value)
	node.value = value
}

fn monomorph_spec_worker(key GenericFnSpecKey, worker_count int) int {
	if worker_count <= 1 { return 0 }
	mut hash := u32(2166136261)
	for c in key.legacy_text().bytes() {
		hash = (hash ^ u32(c)) * u32(16777619)
	}
	return int(hash % u32(worker_count))
}

fn monomorph_job_count(n_runtime_jobs int, n_specs int) int {
	if n_runtime_jobs <= 0 || n_specs <= 0 { return 0 }
	mut n := n_runtime_jobs
	if n > max_parallel_monomorph_jobs {
		n = max_parallel_monomorph_jobs
	}
	if n > n_specs {
		n = n_specs
	}
	return n
}

fn monomorph_job_limit(available_jobs int, _node_count int, configured_jobs int) int {
	if available_jobs <= 1 { return 1 }
	if configured_jobs > 0 { return int_min(available_jobs, configured_jobs) }
	return int_min(available_jobs, default_bounded_monomorph_jobs)
}

// monomorph_regions_can_merge_in_place reports whether sequential leftward
// compaction can leave every not-yet-merged shared worker region untouched.
// Private fallback regions do not constrain the destination, but their output
// still counts toward the position at which the next region will be appended.
fn (t &Transformer) monomorph_regions_can_merge_in_place(args []MonomorphChunkArgs, node_starts []int, child_starts []int, original_nodes_data voidptr, original_children_data voidptr, original_nodes_cap int, original_children_cap int, base_nodes int, base_children int) bool {
	if t.a.nodes.data != original_nodes_data || t.a.children.data != original_children_data {
		return false
	}
	mut node_dest := base_nodes
	mut child_dest := base_children
	for ci in 0 .. args.len {
		w := unsafe { &Transformer(args[ci].worker) }
		node_dest += w.a.nodes.len - node_starts[ci]
		child_dest += w.a.children.len - child_starts[ci]
		if node_dest > original_nodes_cap || child_dest > original_children_cap { return false }
		for next in ci + 1 .. args.len {
			next_worker := unsafe { &Transformer(args[next].worker) }
			if next_worker.a.nodes.data == original_nodes_data {
				if node_dest > node_starts[next] { return false }
				break
			}
		}
		for next in ci + 1 .. args.len {
			next_worker := unsafe { &Transformer(args[next].worker) }
			if next_worker.a.children.data == original_children_data {
				if child_dest > child_starts[next] { return false }
				break
			}
		}
	}
	return true
}

fn (t &Transformer) monomorph_worker_has_headroom(spec PendingGenericFnSpec) bool {
	cost := i64(t.generic_decl_source_cost(spec.decl))
	node_headroom := i64(65536) + cost * 64
	child_headroom := i64(98304) + cost * 80
	return i64(t.a.nodes.len) + node_headroom <= i64(t.a.nodes.cap)
		&& i64(t.a.children.len) + child_headroom <= i64(t.a.children.cap)
}

fn (mut t Transformer) detach_monomorph_worker_region(base_nodes int, base_children int, node_start int, child_start int, spec PendingGenericFnSpec) {
	cost := i64(t.generic_decl_source_cost(spec.decl))
	node_headroom := int(i64(65536) + cost * 64)
	child_headroom := int(i64(98304) + cost * 80)
	node_cap := monomorph_private_region_cap(t.a.nodes.len, node_headroom)
	child_cap := monomorph_private_region_cap(t.a.children.len, child_headroom)
	mut nodes := clone_monomorph_node_region(t.a.nodes, base_nodes, node_start, node_cap)
	mut children := clone_monomorph_child_region(t.a.children, base_children, child_start, child_cap)
	unsafe {
		// These descriptors alias the master's allocation. Never release it when
		// replacing them; other workers can still be appending to their regions.
		t.a.nodes.flags.set(.nofree)
		t.a.children.flags.set(.nofree)
	}
	t.a.nodes = nodes
	t.a.file_node_ids = []i32{}
	t.a.children = children
}

fn monomorph_private_region_cap(current_len int, headroom int) int {
	required := current_len + headroom
	grown := current_len + current_len / 2
	return if grown > required { grown } else { required }
}

// take_back_grown_batch_tree handles a one-job batch whose tree outgrew the reserve
// and moved to a block of its own. The batch also writes nodes and children below
// `base_nodes` and `base_children`, and after the move those writes are only in its
// block, so they are copied back. This tree grows in the arena that holds it, so the
// merge that follows appends the new nodes without growing it in the batch arena.
fn (mut t Transformer) take_back_grown_batch_tree(w &Transformer, base_nodes int, base_children int) {
	nodes_moved := w.a.nodes.data != t.a.nodes.data
	children_moved := w.a.children.data != t.a.children.data
	if !nodes_moved && !children_moved { return }
	parent_state := transform_stage_scope_suspend(t.stage_scope)
	t.a.nodes.ensure_cap(w.a.nodes.len)
	t.a.children.ensure_cap(w.a.children.len)
	transform_stage_scope_resume(t.stage_scope, parent_state)
	unsafe {
		// Both copies hold the same number of shared entries: this tree is idle while
		// the batch runs, and the batch only appends after them.
		if nodes_moved && base_nodes > 0 {
			vmemcpy(t.a.nodes.data, w.a.nodes.data, base_nodes * int(sizeof(Node)))
		}
		if children_moved && base_children > 0 {
			vmemcpy(t.a.children.data, w.a.children.data, base_children * int(sizeof(NodeId)))
		}
	}
}

fn clone_monomorph_node_region(source []Node, base_count int, region_start int, new_cap int) []Node {
	// The gap between the immutable base and this worker's region belongs to
	// other workers in shared storage. Keep it empty in the private copy: some
	// generic helpers scan the full AST and must not observe uninitialized nodes.
	mut result := []Node{len: source.len, cap: new_cap}
	unsafe {
		if base_count > 0 {
			vmemcpy(result.data, source.data, base_count * int(sizeof(Node)))
		}
		own_count := source.len - region_start
		if own_count > 0 {
			vmemcpy(&result[region_start], &source[region_start], own_count * int(sizeof(Node)))
		}
	}
	return result
}

fn clone_monomorph_child_region(source []NodeId, base_count int, region_start int, new_cap int) []NodeId {
	mut result := []NodeId{len: source.len, cap: new_cap}
	unsafe {
		if base_count > 0 {
			vmemcpy(result.data, source.data, base_count * int(sizeof(NodeId)))
		}
		own_count := source.len - region_start
		if own_count > 0 {
			vmemcpy(&result[region_start], &source[region_start], own_count * int(sizeof(NodeId)))
		}
	}
	return result
}

fn (t &Transformer) generic_decl_source_cost(decl GenericFnDecl) int {
	idx := int(decl.id)
	if idx < 0 || isnil(t.tc) || t.tc.top_level_idx.len == 0 {
		return int(decl.node.children_count) + 1
	}
	mut low := 0
	mut high := t.tc.top_level_idx.len
	for low < high {
		mid := (low + high) / 2
		if t.tc.top_level_idx[mid] < idx {
			low = mid + 1
		} else {
			high = mid
		}
	}
	previous := if low > 0 { t.tc.top_level_idx[low - 1] } else { -1 }
	return if idx > previous { idx - previous } else { int(decl.node.children_count) + 1 }
}

// collect_interface_boxed_types_parallel scans independent AST ranges with
// private checker context, then publishes only the small boxed-type set.
fn (mut t Transformer) collect_interface_boxed_types_parallel() bool {
	if t.a.nodes.len < 4096 { return false }
	if isnil(t.a.worker_pool) {
		t.a.worker_pool = workers.new(runtime.nr_jobs() - 1)
	}
	mut n_jobs := t.a.worker_pool.size() + 1
	if n_jobs > max_shared_transform_jobs {
		n_jobs = max_shared_transform_jobs
	}
	if n_jobs <= 1 { return false }
	mut bounds := []int{len: n_jobs + 1}
	for i in 0 .. n_jobs + 1 {
		bounds[i] = t.a.nodes.len * i / n_jobs
	}
	mut files := []string{len: n_jobs}
	mut modules := []string{len: n_jobs}
	mut next_bound := 0
	mut file := ''
	mut module_name := ''
	for idx in 0 .. t.a.nodes.len {
		// Workers start after this scan, so the borrowed AST node stays valid.
		node := unsafe { &t.a.nodes[idx] }
		for next_bound < n_jobs && bounds[next_bound] == idx {
			files[next_bound] = file
			modules[next_bound] = module_name
			next_bound++
		}
		if node.kind == .file {
			file = node.value
			module_name = t.tc.file_modules[file] or { '' }
		} else if node.kind == .module_decl {
			module_name = node.value
		}
	}
	mut args := []InterfaceBoxScanArgs{len: n_jobs}
	mut tasks := []workers.Task{cap: n_jobs}
	fail := os.getenv('V3_TEST_PTHREAD_CREATE_FAIL')
	t.tc.freeze_type_cache_for_forks()
	for i in 0 .. n_jobs {
		args[i] = InterfaceBoxScanArgs{
			source: voidptr(t)
			start:  bounds[i]
			end:    bounds[i + 1]
			file:   files[i]
			module: modules[i]
		}
		tasks << workers.Task{
			run:        interface_box_scan_thread
			arg:        unsafe { voidptr(&args[i]) }
			force_sync: i == 0 || fail == 'transform:all' || fail == 'transform:interface:all'
				|| fail == 'transform:interface:${i - 1}'
		}
	}
	t.a.worker_pool.run(tasks)
	t.tc.unfreeze_type_cache_after_forks()
	mut boxed_types := map[u64]bool{}
	for arg in args {
		scan := unsafe { &Transformer(arg.worker) }
		for key, value in scan.interface_boxed_types {
			if value {
				boxed_types[key] = true
			}
		}
		transform_worker_scope_free(arg.scope)
	}
	t.interface_boxed_types = boxed_types.move()
	t.interface_boxed_types_done = true
	t.interface_boxed_types_frozen = true
	return true
}

// promote_scoped_node_to_current copies only fields owned by `scope`. The
// caller has already left the scratch scope, so clones land in its small result
// arena and survive until the master merges this worker.
@[direct_array_access]
fn (mut t Transformer) promote_scoped_node_to_current(idx int, scope voidptr) {
	if idx < 0 || idx >= t.a.nodes.len { return }
	mut node := unsafe { &t.a.nodes[idx] }
	if node.value.len > 0 && transform_scope_owns(scope, node.value.str) {
		node.value = t.promote_scoped_result_text(node.value)
	}
	if node.payload == 0 { return }
	// Resolve the payload once instead of once per metadata accessor.
	payload := unsafe { flat.node_payload_at(node.payload) }
	old_params := payload.generic_params
	call_args := payload.call_type_args.ids
	has_debugger_types := node.kind == .debugger_stmt && payload.debugger_value_types.ids.len > 0
	if old_params.len == 0 {
		if call_args.len > 0 && (transform_scope_owns(scope, payload)
			|| transform_scope_owns(scope, call_args.data)) {
			publication_state := transform_stage_scope_suspend(t.merge_scratch_scope)
			node.set_call_type_args(call_args)
			transform_stage_scope_resume(t.merge_scratch_scope, publication_state)
			return
		}
		enum_backing := if node.kind == .enum_decl { payload.enum_backing_type } else { u32(0) }
		has_lowered := payload.fn_value_type != 0 || payload.generated_variant_type != 0
			|| payload.mut_optional_arg_view_type != 0
		if (has_debugger_types && (transform_scope_owns(scope, payload)
			|| transform_scope_owns(scope, payload.debugger_value_types.ids.data)))
			|| ((enum_backing != 0 || has_lowered) && transform_scope_owns(scope, payload)) {
			publication_state := transform_stage_scope_suspend(t.merge_scratch_scope)
			if has_debugger_types {
				node.set_debugger_value_type_ids(payload.debugger_value_types.ids)
			} else if enum_backing != 0 {
				node.set_enum_backing_type_id(enum_backing)
			} else {
				node.set_generic_params_and_constraint_ids([]string{}, payload.generic_constraints.ids)
			}
			transform_stage_scope_resume(t.merge_scratch_scope, publication_state)
		}
		return
	}
	old_constraints := payload.generic_constraints.ids
	mut needs_owned_params := (has_debugger_types
		&& transform_scope_owns(scope, payload.debugger_value_types.ids.data))
		|| transform_scope_owns(scope, payload)
		|| transform_scope_owns(scope, old_params.data)
		|| (old_constraints.len > 0 && transform_scope_owns(scope, old_constraints.data))
		|| (call_args.len > 0 && transform_scope_owns(scope, call_args.data))
	if !needs_owned_params {
		for param in old_params {
			if param.len > 0 && transform_scope_owns(scope, param.str) {
				needs_owned_params = true
				break
			}
		}
	}
	if !needs_owned_params { return }
	publication_state := transform_stage_scope_suspend(t.merge_scratch_scope)
	mut params := []string{cap: old_params.len}
	for param in old_params {
		if param.len > 0 && transform_scope_owns(scope, param.str) {
			params << t.promote_scoped_result_text(param)
		} else {
			params << param
		}
	}
	node.set_generic_params(params)
	transform_stage_scope_resume(t.merge_scratch_scope, publication_state)
}

fn (mut t Transformer) promote_scoped_result_text(value string) string {
	if value == '' { return '' }
	// One batch promotes the same texts thousands of times; a content-keyed
	// probe is much cheaper than the hash-table lookups below.
	mut cache := t.promote_text_cache
	use_cache := !isnil(cache) && cache.active
	mut slot := 0
	if use_cache {
		slot = promote_text_cache_slot(value)
		if cache.generations[slot] == cache.generation && cache.results[slot] == value {
			return cache.results[slot]
		}
		// The first lookup of a text in a window: a table id remembered from an
		// earlier window still names the same content, so check it before hashing.
		table_id := int(cache.table_ids[slot])
		if table_id > 0 && table_id <= t.a.text_values.len {
			table_text := t.a.text_values[table_id - 1]
			if table_text == value {
				cache.generations[slot] = cache.generation
				cache.results[slot] = table_text
				return table_text
			}
		}
	}
	// Scoped workers only read the compilation text table. Reuse its canonical
	// strings before adding a worker-local entry; generic specialization clones
	// otherwise retain another copy of almost every source identifier and type.
	mut canonical := ''
	if id := t.a.text_ids[value] {
		canonical = t.a.text_values[int(id) - 1]
		if use_cache {
			cache.table_ids[slot] = id
		}
	} else if promoted := t.scoped_promoted_texts[value] {
		canonical = promoted
	} else {
		publication_state := transform_stage_scope_suspend(t.merge_scratch_scope)
		canonical = value.clone()
		transform_stage_scope_resume(t.merge_scratch_scope, publication_state)
		t.scoped_promoted_texts[canonical] = canonical
	}
	if use_cache {
		cache.generations[slot] = cache.generation
		cache.results[slot] = canonical
	}
	return canonical
}

// promote_scoped_ast_storage moves array backing that grew inside `scope` into
// the parent arena. Individual node payloads are promoted by absorb_scoped_batch;
// this preserves the flat containers themselves before the scratch arena dies.
fn (mut t Transformer) promote_scoped_ast_storage(scope voidptr) {
	owns_nodes := transform_scope_owns(scope, t.a.nodes.data)
	owns_children := transform_scope_owns(scope, t.a.children.data)
	if !isnil(t.tc) && t.tc.verbose {
		eprintln('  [leakcheck] pas: nodes ${u64(t.a.nodes.data)}/${t.a.nodes.len}/${t.a.nodes.cap} owned ${owns_nodes} children ${u64(t.a.children.data)}/${t.a.children.len}/${t.a.children.cap} owned ${owns_children}')
	}
	if owns_nodes {
		mut nodes := []Node{cap: t.a.nodes.len + t.a.nodes.len / 4 + 1024}
		nodes << t.a.nodes
		t.a.nodes = nodes
		t.a.file_node_ids = []i32{}
	}
	if owns_children {
		mut children := []NodeId{cap: t.a.children.len + t.a.children.len / 4 + 1024}
		children << t.a.children
		t.a.children = children
	}
}

// promote_scoped_specialization_maps rehomes the specialization tables when a
// batch added to them. Those inserts happen while the batch's scratch arena is
// the active one, so the map's storage grows inside an arena that is released at
// the end of the batch - while the entries themselves are read much later, by
// merge_worker, out of the helper the master is merging.
fn (mut t Transformer) promote_scoped_specialization_maps(scope voidptr, nodes_len int, modules_len int, files_len int) {
	if t.a.specialized_fn_nodes.len != nodes_len {
		t.a.specialized_fn_nodes = t.a.specialized_fn_nodes.clone()
	}
	if t.a.specialized_fn_modules.len != modules_len {
		t.a.specialized_fn_modules = promote_scoped_specialization_texts(t.a.specialized_fn_modules,
			scope)
	}
	if t.a.specialized_fn_files.len != files_len {
		t.a.specialized_fn_files = promote_scoped_specialization_texts(t.a.specialized_fn_files,
			scope)
	}
}

// promote_scoped_specialization_texts clones a specialization table and every
// module/file name in it that still lives in `scope`. `map.clone()` copies the
// string values bitwise, and a batch can record names from its own
// declaration-context table, which is rebuilt inside the scratch arena
// (vlang/v#28897).
fn promote_scoped_specialization_texts(values map[int]string, scope voidptr) map[int]string {
	mut promoted := values.clone()
	if scope == unsafe { nil } {
		return promoted
	}
	for idx, value in values {
		if value.len > 0 && transform_scope_owns(scope, value.str) {
			promoted[idx] = value.clone()
		}
	}
	return promoted
}

// absorb_scoped_batch publishes one batch's observable state into the helper's
// result arena before its large scratch arena is released.
fn (mut t Transformer) absorb_scoped_batch(batch &Transformer, scope voidptr, new_node_start int) {
	// The next batch must not reuse the names of the function literals that this one has lifted.
	t.global_temp_counter = int_max(t.global_temp_counter, batch.global_temp_counter)
	t.call_param_types_recent = unsafe { nil }
	t.clear_fn_return_name_cache()
	t.begin_promote_text_window()
	defer {
		t.end_promote_text_window()
		t.call_param_types_recent = unsafe { nil }
		t.clear_fn_return_name_cache()
	}
	t.merge_worker_signatures(batch)
	// Setters record writes to every pre-existing node, including nodes reached
	// indirectly by generic lowering. Publish those and the appended region;
	// scanning the growing AST after each batch makes publication quadratic.
	// A payload-less node whose value text lies outside the batch arena owns
	// nothing there, so it needs no promotion.
	scope_lo, scope_hi := transform_scope_address_range(scope)
	for idx in new_node_start .. batch.a.nodes.len {
		if idx >= 0 && idx < t.a.nodes.len {
			node := unsafe { &t.a.nodes[idx] }
			value_address := uint(node.value.str)
			if node.payload == 0 && (value_address < scope_lo || value_address >= scope_hi) {
				continue
			}
		}
		t.promote_scoped_node_to_current(idx, scope)
	}
	for idx in batch.scoped_owned_base_nodes.keys() {
		t.promote_scoped_node_to_current(idx, scope)
	}
	for idx in batch.scoped_owned_base_log {
		t.promote_scoped_node_to_current(int(idx), scope)
	}
	for idx in batch.scoped_owned_base_nodes.keys() {
		t.scoped_owned_base_log << NodeId(idx)
	}
	t.scoped_owned_base_log << batch.scoped_owned_base_log
	t.clone_base_write_log << batch.clone_base_write_log
	t.inplace_child_log << batch.inplace_child_log
	for name in batch.used_fns_log {
		t.mark_used_fn_key(t.promote_scoped_result_text(name))
	}
	for name, used in batch.used_struct_operator_fns {
		if used && name !in t.used_struct_operator_fns {
			t.used_struct_operator_fns[t.promote_scoped_result_text(name)] = true
		}
	}
	for name, req in batch.sum_eq_types {
		if name !in t.sum_eq_types {
			t.sum_eq_types[t.promote_scoped_result_text(name)] = SumEqRequest{
				sum_name:      req.sum_name
				struct_name:   req.struct_name
				module:        t.promote_scoped_result_text(req.module)
				file:          t.promote_scoped_result_text(req.file)
				helper_module: t.promote_scoped_result_text(req.helper_module)
			}
		}
	}
	for name, req in batch.auto_str_types {
		if name !in t.auto_str_types {
			t.auto_str_types[name] = AutoStrRequest{
				module:        t.promote_scoped_result_text(req.module)
				file:          t.promote_scoped_result_text(req.file)
				helper_module: t.promote_scoped_result_text(req.helper_module)
			}
		}
	}
	for name, req in batch.default_clone_types {
		if name !in t.default_clone_types {
			t.default_clone_types[name] = DefaultCloneRequest{
				module: t.promote_scoped_result_text(req.module)
				file:   t.promote_scoped_result_text(req.file)
			}
		}
	}
	for message in batch.monomorph_errors {
		t.monomorph_errors << t.promote_scoped_result_text(message)
	}
	if batch.generic_instantiation_limit_reported {
		t.generic_instantiation_limit_reported = true
	}
	for warning in batch.alloc_warnings {
		t.alloc_warnings << warning
	}
	for item in batch.unevaluated_comptime_ifs {
		t.unevaluated_comptime_ifs << item
	}
	// An error the batch's checker records, such as an unsupported `$for` source.
	// A batch appends to the master's arrays, so its nodes keep their ids. The
	// copies and the master's list outlive the merge scratch arena.
	if !isnil(t.tc) && !isnil(batch.tc) {
		mut mtc := unsafe { &types.TypeChecker(voidptr(t.tc)) }
		error_state := transform_stage_scope_suspend(t.merge_scratch_scope)
		mtc.adopt_transform_fork_errors(batch.tc, t.a.nodes.len, 0)
		transform_stage_scope_resume(t.merge_scratch_scope, error_state)
	}
	deferred_start := t.deferred_base_writes.len
	for write in batch.deferred_base_writes {
		t.deferred_base_writes << write
	}
	publication_state := transform_stage_scope_suspend(t.merge_scratch_scope)
	t.clone_deferred_worker_writes_from(deferred_start)
	transform_stage_scope_resume(t.merge_scratch_scope, publication_state)
	if !isnil(batch.tc.fork_overlay) {
		// Resolved calls are global symbol ids, which outlive the batch's arena.
		for idx, sym in batch.tc.fork_overlay.resolved_calls {
			if isnil(t.tc.fork_overlay) {
				t.set_resolved_call_sym(idx, sym)
			} else {
				t.tc.fork_overlay.resolved_calls[idx] = sym
			}
		}
		for idx, name in batch.tc.fork_overlay.resolved_fn_values {
			// Names borrowed from the parent or source tables already outlive this
			// batch. Only bytes in the retiring arena need promotion.
			owned_name := if transform_scope_owns(scope, name.str) {
				t.promote_scoped_result_text(name)
			} else {
				name
			}
			if isnil(t.tc.fork_overlay) {
				t.set_resolved_fn_value_entry(idx, owned_name)
			} else {
				t.tc.fork_overlay.resolved_fn_values[idx] = owned_name
			}
		}
		// Source-node fn-value entries the batch recorded or cleared (see
		// TypeChecker.fork_for_parallel_transform).
		for idx, name in batch.tc.fork_fn_value_writes {
			if !batch.tc.fork_fn_value_replays_source(idx) { continue }
			owned_name := if name.len > 0 { t.promote_scoped_result_text(name) } else { name }
			t.tc.apply_forked_fn_value(idx, owned_name)
		}
	}
	if batch.ignored_comptime_for_nodes.len > 0 {
		for idx, ignored in batch.ignored_comptime_for_nodes {
			if ignored {
				t.ignored_comptime_for_log << idx
			}
		}
	}
	t.ignored_comptime_for_log << batch.ignored_comptime_for_log
}

// reserve_for_remaining_batches grows the tree of a helper in one step to at least the size that its batches so
// far predict (`grow_cap` rounds up to a doubling).
// Growing by doubling would leave each smaller copy in the arena until the stage ends.
fn (mut t Transformer) reserve_for_remaining_batches(first_node int, first_child int, done_cost i64, total_cost i64) {
	nodes := predicted_growth(t.a.nodes.len, t.a.nodes.cap, first_node, done_cost, total_cost)
	if nodes > 0 {
		t.a.nodes.grow_cap(nodes)
	}
	children := predicted_growth(t.a.children.len, t.a.children.cap, first_child, done_cost, total_cost)
	if children > 0 {
		t.a.children.grow_cap(children)
	}
}

// predicted_growth returns how much capacity an array of `len` elements lacks for the rest of the
// work, or 0. `first` was its length before the work that cost `done_cost` of `total_cost`; the rest
// is taken to append as much per cost, plus an eighth. A growth at least doubles `capacity`, as an
// append does, so a prediction that rises with every batch does not copy the array every time.
fn predicted_growth(len int, capacity int, first int, done_cost i64, total_cost i64) int {
	if done_cost <= 0 || done_cost >= total_cost {
		return 0
	}
	rest := i64(len - first) * (total_cost - done_cost) / done_cost
	if rest >= max_i32 {
		return 0
	}
	needed := i64(len) + rest * 9 / 8
	if needed <= capacity || needed >= max_i32 {
		return 0
	}
	doubled := i64(capacity) * 2
	target := if needed > doubled || doubled >= max_i32 { needed } else { doubled }
	return int(target - capacity)
}

// transform_scoped_helper_batches keeps one worker-pool dispatch but bounds
// scratch lifetime within each helper. A fresh Transformer/TypeChecker fork per
// batch prevents caches from retaining pointers into the released arena.
// `alone` says that no other helper runs batches at the same time. It returns how
// many items it lowered; like transform_pure_items_serial it stops at the first
// item its fixed append region has no room for.
fn (mut t Transformer) transform_scoped_helper_batches(items []FnWorkItem, max_batches int, alone bool) int {
	_ = t.cached_generic_fn_decls()
	t.retain_current_worker_scope_all()
	// Only helper accumulators use this arena. The master continues using the
	// stage arena because its semantic results survive through code generation.
	if t.building_v && t.skip_generics && !isnil(t.tc.fork_overlay) && !t.merge_scratch_shared {
		t.merge_scratch_scope = transform_worker_scope_begin(true)
	}
	// NOTE (2026-08): a worker-persistent per-file normalize-result base shared
	// across batches was implemented and measured an exact wash — items are
	// sorted by fn_idx, so each file's work is contiguous within one worker and
	// almost never spans batches; there is no cross-batch refill churn to save.
	mut total_cost := i64(0)
	for item in items {
		total_cost += i64(item.cost) + 1
	}
	target_batches := scoped_transform_batch_count(items.len, total_cost, max_batches, t.building_v)
	target_cost := if target_batches > 0 {
		(total_cost + i64(target_batches) - 1) / i64(target_batches)
	} else {
		i64(1)
	}
	// Batches run one at a time on this thread, and neither the batch absorb
	// below nor this helper writes the prepared-signature cache in between.
	// Share this helper's copy with every batch copy-on-write (see
	// ensure_private_call_param_types_decl_cache): once it has been detached, a
	// batch fork would otherwise clone the whole map.
	t.call_param_types_decl_shared = true
	// The checker lists static methods afresh for the first batch; later batches
	// only add the signatures merged since the previous one.
	t.static_method_added_names.clear()
	// Batches reuse one scratch arena: each batch's results are published into
	// longer-lived storage before the next batch starts, so the arena is rewound
	// instead of being freed and faulted in again for every batch. With helpers
	// running beside this one only a floor stays mapped.
	keep_bytes := if alone {
		transform_sole_batch_arena_keep_bytes
	} else {
		transform_batch_arena_keep_bytes
	}
	mut scratch_scope := unsafe { nil }
	mut start := 0
	mut batch_idx := 0
	first_node := t.a.nodes.len
	first_child := t.a.children.len
	mut done_cost := i64(0)
	for start < items.len {
		mut end := start
		mut batch_cost := i64(0)
		for end < items.len && end - start < scoped_transform_max_batch_items
			&& (batch_cost < target_cost || end == start) {
			batch_cost += i64(items[end].cost) + 1
			end++
		}
		text_start := t.a.text_values.len
		spec_nodes_len := t.a.specialized_fn_nodes.len
		spec_modules_len := t.a.specialized_fn_modules.len
		spec_files_len := t.a.specialized_fn_files.len
		if t.merge_scratch_scope == unsafe { nil } {
			// The stage arena is current here and outlives every batch checker. An
			// earlier batch may have published signatures since the last list.
			t.tc.refresh_transform_static_method_names_added(t.static_method_added_names)
			t.static_method_added_names.clear()
			t.refresh_alias_receiver_fns()
		} else {
			t.keep_alias_receiver_fns_listed()
		}
		if scratch_scope == unsafe { nil }
			|| !transform_worker_scope_reenter(scratch_scope, keep_bytes) {
			transform_worker_scope_free(scratch_scope)
			scratch_scope = transform_worker_scope_begin(true)
		}
		batch_tc := t.tc.fork_for_parallel_transform(t.a)
		mut batch := t.fork_scoped_batch_worker(t.a, batch_tc)
		batch.used_fns_log_active = true
		batch.scoped_base_log_active = true
		batch.ignored_comptime_log_active = true
		new_node_start := t.a.nodes.len
		// Nodes appended by an earlier batch are base nodes for this batch too.
		// Record rewrites to them so their scratch-owned payloads are promoted.
		batch.scoped_base_nodes = new_node_start
		batch.clone_base_nodes = t.clone_base_nodes
		lowered := batch.transform_pure_items_serial(items[start..end])
		transform_worker_scope_leave(scratch_scope)
		publication_state := transform_stage_scope_suspend(t.merge_scratch_scope)
		t.a.promote_transform_texts_from(text_start, scratch_scope)
		transform_stage_scope_resume(t.merge_scratch_scope, publication_state)
		t.absorb_scoped_batch(batch, scratch_scope, new_node_start)
		storage_state := transform_stage_scope_suspend(t.merge_scratch_scope)
		t.promote_scoped_ast_storage(scratch_scope)
		t.promote_scoped_specialization_maps(scratch_scope, spec_nodes_len, spec_modules_len,
			spec_files_len)
		transform_stage_scope_resume(t.merge_scratch_scope, storage_state)
		for item in items[start..start + lowered] {
			if item.fn_idx >= 0 && item.fn_idx < t.transformed_fns.len {
				t.transformed_fns[item.fn_idx] = true
			}
		}
		// absorb_scoped_batch publishes every appended node and every base-node
		// mutation recorded by the batch. Avoid rescanning the continuously growing
		// AST after each small batch; that makes scoped transform quadratic.
		if lowered < end - start {
			// The fixed region had no room for the next item: the rest goes back.
			start += lowered
			break
		}
		start = end
		batch_idx++
		done_cost += batch_cost
		if !t.building_v {
			t.reserve_for_remaining_batches(first_node, first_child, done_cost, total_cost)
		}
	}
	transform_worker_scope_free(scratch_scope)
	// The checker outlives the stage arena that holds its list of static methods.
	t.tc.forget_transform_static_method_names()
	// AST payloads outlive the helper. Merge bookkeeping is released after join.
	if !t.merge_scratch_shared {
		transform_worker_scope_leave(t.merge_scratch_scope)
	}
	t.worker_scope = unsafe { nil }
	return start
}

// keep_alias_receiver_fns_listed keeps the inherited list of alias receiver signatures
// current in a helper whose batches merge into its own checker: the signatures a
// batch registered are logged, and as long as none of them has an alias receiver the
// list already is what a scan of all signatures would build. Only a signature with an
// alias receiver extends a copy of the list (refresh_alias_receiver_fns); a helper
// never scans every signature for it.
fn (mut t Transformer) keep_alias_receiver_fns_listed() {
	if isnil(t.tc) || t.alias_receiver_fns_signatures < 0
		|| t.alias_receiver_fns_aliases != t.tc.type_aliases.ids.len {
		return
	}
	added := t.alias_receiver_added_names.len
	if added == 0 || t.alias_receiver_fns_signatures + added != t.tc.fn_param_types.len { return }
	for name in t.alias_receiver_added_names {
		dot := name.last_index_u8(`.`)
		if dot <= 0 { continue }
		// The receiver view is only probed while `name` owns its backing bytes.
		receiver_id := flat.source_type_existing_id(unsafe { name.substr_unsafe(0, dot) }) or {
			continue
		}
		if receiver_id in t.tc.type_aliases.ids {
			t.refresh_alias_receiver_fns()
			return
		}
	}
	t.alias_receiver_fns_signatures = t.tc.fn_param_types.len
	t.alias_receiver_added_names.clear()
}

// transform_late_candidates_scoped lowers dynamically discovered function bodies in bounded
// scratch arenas. The dependency queue and candidate index stay in the parent arena; only the
// allocation-heavy per-function transformer forks are discarded after each batch.
fn (mut t Transformer) transform_late_candidates_scoped(candidate_index map[string][]int, mut candidates []LateFnCandidate, mut late map[string]bool, mut pending []string, mut queued map[string]bool) {
	for pending.len > 0 {
		mut selected := []int{cap: scoped_transform_max_batch_items}
		for pending.len > 0 && selected.len < scoped_transform_max_batch_items {
			name := pending.pop()
			spellings := [name, c_name(name)]
			mut retry_name := false
			for key in spellings {
				for ci in candidate_index[key] {
					if candidates[ci].processed { continue }
					node := t.a.nodes[candidates[ci].idx]
					if !late_used_fn_matches(late, node, candidates[ci].module) { continue }
					candidates[ci].processed = true
					selected << ci
					if selected.len == scoped_transform_max_batch_items {
						retry_name = true
						break
					}
				}
				if retry_name { break }
			}
			if retry_name {
				pending << name
			}
		}
		if selected.len == 0 { continue }
		log_start := t.used_fns_log.len
		mut node_starts := []int{len: selected.len + 1}
		text_start := t.a.text_values.len
		spec_nodes_len := t.a.specialized_fn_nodes.len
		spec_modules_len := t.a.specialized_fn_modules.len
		spec_files_len := t.a.specialized_fn_files.len
		scratch_scope := transform_worker_scope_begin(true)
		batch_tc := t.tc.fork_for_parallel_transform(t.a)
		mut batch := t.fork_scoped_batch_worker(t.a, batch_tc)
		batch.used_fns_log_active = true
		batch.scoped_base_log_active = true
		batch.ignored_comptime_log_active = true
		new_node_start := t.a.nodes.len
		batch.scoped_base_nodes = new_node_start
		batch.specialization_profile = t.specialization_profile.fork()
		for si, ci in selected {
			node_starts[si] = t.a.nodes.len
			batch.cur_file = candidates[ci].file
			batch.cur_module = candidates[ci].module
			started := batch.specialization_profile.start()
			batch.transform_fn_body(candidates[ci].idx)
			batch.specialization_profile.record(.late_body_lowering, started)
		}
		t.specialization_profile.merge(batch.specialization_profile)
		node_starts[selected.len] = t.a.nodes.len
		transform_worker_scope_leave(scratch_scope)
		t.a.promote_transform_texts_from(text_start, scratch_scope)
		t.absorb_scoped_batch(batch, scratch_scope, new_node_start)
		t.promote_scoped_ast_storage(scratch_scope)
		t.promote_scoped_specialization_maps(scratch_scope, spec_nodes_len, spec_modules_len,
			spec_files_len)
		transform_worker_scope_free(scratch_scope)
		for si, ci in selected {
			idx := candidates[ci].idx
			if idx >= 0 && idx < t.transformed_fns.len {
				t.transformed_fns[idx] = true
			}
			if idx >= 0 && idx < t.lowered_fn_bodies.len {
				t.lowered_fn_bodies[idx] = true
			}
			t.cur_file = candidates[ci].file
			t.cur_module = candidates[ci].module
			for call_name in t.generated_fn_body_call_names(NodeId(idx)) {
				t.enqueue_late_used_call_name(call_name, log_start, mut late, mut pending, mut queued)
			}
			for j in node_starts[si] .. node_starts[si + 1] {
				generated := t.a.nodes[j]
				if generated.kind != .fn_decl
					|| !transform_is_generated_fn_after_markused(generated.value) {
					continue
				}
				for call_name in t.generated_fn_body_call_names(NodeId(j)) {
					t.enqueue_late_used_call_name(call_name, log_start, mut late, mut pending, mut queued)
				}
			}
		}
	}
}

// clone_deferred_worker_writes_from moves writes queued by merge_worker out of
// a helper arena before that arena is released. In the shared-base path the
// rewritten top-level fn node is deferred until every worker has joined, so
// cloning the current master slot alone does not preserve its owned strings.
fn (mut t Transformer) clone_deferred_worker_writes_from(start int) {
	for i in start .. t.deferred_base_writes.len {
		write := t.deferred_base_writes[i]
		t.deferred_base_writes[i] = match write.kind {
			0, 4 {
				write
			}
			1 {
				DeferredBaseWrite{
					idx:  write.idx
					kind: write.kind
					str:  t.promote_scoped_result_text(write.str)
				}
			}
			2 {
				mut params := []string{cap: write.node.generic_params().len}
				for param in write.node.generic_params() {
					params << t.promote_scoped_result_text(param)
				}
				mut promoted_node := write.node.clone_owned()
				promoted_node.set_generic_params(params)
				DeferredBaseWrite{
					idx:  write.idx
					kind: write.kind
					node: Node{
						value:          t.promote_scoped_result_text(write.node.value)
						source_value:   write.node.source_value
						typ:            write.node.typ
						payload:        promoted_node.payload
						pos:            write.node.pos
						children_start: write.node.children_start
						children_count: write.node.children_count
						kind:           write.node.kind
						op:             write.node.op
						is_mut:         write.node.is_mut
						flags:          write.node.flags
					}
				}
			}
			else {
				mut params := []string{cap: write.gparams.len}
				for param in write.gparams {
					params << t.promote_scoped_result_text(param)
				}
				DeferredBaseWrite{
					idx:     write.idx
					kind:    write.kind
					gparams: params
				}
			}
		}
	}
}

// run_parallel_transform transforms the closure-free function bodies across
// threads when there is enough work, otherwise serially. Returns whether threads
// were actually used.
fn (mut t Transformer) run_parallel_transform(items []FnWorkItem, base_nodes int, base_children int) bool {
	_ = t.cached_generic_fn_decls()

	// Generic body lowering can discover signatures, so generic builds use the
	// cloned-worker path below. Other programs use it too; only a build of the compiler
	// can use the fixed shared regions. Each worker owns its signature maps, and
	// the deterministic merge publishes additions after all body work has joined.
	if isnil(t.a.worker_pool) {
		t.a.worker_pool = workers.new(runtime.nr_jobs() - 1)
	}
	mut n_jobs := transform_job_count(t.a.worker_pool.size() + 1, items.len, t.building_v && t.scope_parallel_workers)
	n_jobs = clamp_transform_jobs_to_clone_budget(n_jobs, base_nodes, base_children, t.a)
	if items.len < min_parallel_transform_items || n_jobs <= 1 {
		// A single-job pool still needs bounded scratch arenas, just like an
		// explicit -no-parallel build. Otherwise self-host transforms retain every
		// function's temporary allocations until the entire stage finishes.
		if t.scope_parallel_workers && t.retain_worker_results {
			t.prepare_parallel_call_param_types()
			t.transform_scoped_helper_batches(items, scoped_transform_batches, true)
		} else {
			t.transform_pure_items_serial(items)
		}
		return false
	}
	// Workers need declaration signatures while lowering calls. Snapshot them
	// before any worker can rewrite a shared-base fn_decl; lazily scanning or
	// reading declarations inside workers can otherwise observe a torn node.
	mut prep_sw := time.new_stopwatch()
	t.prepare_parallel_call_param_types()
	t.timing_profile('  [ttime]   prep param types ${f64(prep_sw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	// Clone-free shared-base path: needs the checker's top-level index for
	// exact per-item subtree ranges, and skip_generics (the generic passes
	// scan and mutate arbitrary AST regions, which the shared design forbids).
	// Its append regions cannot grow, and what a function appends can be many times
	// its cost: a `match` branch is lowered once for each type it lists, and code for an
	// interface value once for each type behind the interface. So only a build of the
	// compiler takes this path: no function of the compiler appends more than its region
	// keeps free for it (shared_region_item_room), and a worker hands back a function
	// its region has no room for.
	if t.building_v && t.skip_generics && !isnil(t.tc) && t.tc.top_level_idx.len > 0 {
		shared_jobs := shared_transform_job_count(t.a.worker_pool.size() + 1, items.len)
		if shared_jobs > 1 {
			return t.run_parallel_transform_shared(items, base_nodes, base_children, shared_jobs)
		}
	}
	// Freeze the checker's warm type cache (fully populated by the check
	// phase) as the shared read-only base for every worker fork, so workers
	// do not re-parse every type text from a cold cache; the master itself
	// writes through a private overlay for the duration of the region.
	t.tc.freeze_type_cache_for_forks()
	// Every clone is ready before dispatch. Equal loads avoid the old spawn
	// chain's startup bias leaving early workers with much more body work.
	mut chunks := if t.building_v && t.scope_parallel_workers {
		split_work_items_by_source(items, n_jobs)
	} else {
		split_work_items(items, n_jobs)
	}
	chunk_count := chunks.len

	// The caller transforms chunk[0] directly in the master AST. Helpers own
	// private base containers, released after their results have been merged.
	thread_count := chunk_count - 1
	mut transform_workers := []voidptr{cap: thread_count}
	mut args := []TransformChunkArgs{cap: chunk_count}
	args << TransformChunkArgs{
		worker:    voidptr(t)
		items_ptr: unsafe { voidptr(&chunks[0]) }
	}
	mut worker_asts := []&flat.FlatAst{cap: thread_count}
	mut clone_storage := []TransformCloneStorage{cap: thread_count}
	mut copies := []TransformByteCopy{cap: thread_count * 2}
	for _ in 0 .. thread_count {
		if t.scope_parallel_workers && t.building_v {
			if wast, storage := t.snapshot_ast_base(base_nodes, base_children) {
				worker_asts << wast
				clone_storage << storage
				continue
			}
		}
		// Base containers are temporary. Worker payloads are allocated and
		// promoted outside this arena and survive after merge releases it.
		clone_scope := transform_worker_scope_begin(t.scope_parallel_workers)
		wast := t.allocate_ast_base_clone(base_nodes, base_children)
		transform_worker_scope_leave(clone_scope)
		clone_storage << TransformCloneStorage{ scope: clone_scope }
		worker_asts << wast
		copies << TransformByteCopy{
			dst:   wast.nodes.data
			src:   t.a.nodes.data
			bytes: u64(base_nodes) * u64(t.a.nodes.element_size)
		}
		copies << TransformByteCopy{
			dst:   wast.children.data
			src:   t.a.children.data
			bytes: u64(base_children) * u64(t.a.children.element_size)
		}
	}
	mut copy_tasks := []workers.Task{cap: copies.len}
	for ci in 0 .. copies.len {
		copy_tasks << workers.Task{
			run:        transform_byte_copy_thread
			arg:        unsafe { voidptr(&copies[ci]) }
			force_sync: ci == 0
		}
	}
	// No body can mutate the source until every base copy has completed.
	t.a.worker_pool.run(copy_tasks)
	// The caller transforms chunk 0 while helpers run, and its used set can
	// rehash under them. Helpers that do not copy that set read this snapshot.
	mut helper_used_fns := map[string]bool{}
	if t.retain_worker_results {
		helper_used_fns = t.used_fns.clone()
		t.used_fns_helper_snapshot = unsafe { &helper_used_fns }
	}
	for ci, wast in worker_asts {
		mut wtc := t.tc.fork_for_parallel_transform(wast)
		wtc.detach_resolved_calls()
		mut ww := t.fork_worker(wast, wtc)
		ww.clone_base_nodes = base_nodes
		// The names of lifted function literals must differ, see fork_shared_pieces. A helper
		// lifts far fewer of them than the tree has nodes.
		ww.global_temp_counter = t.global_temp_counter + base_nodes * (ci + 1)
		transform_workers << voidptr(ww)
		args << TransformChunkArgs{
			worker:    voidptr(ww)
			items_ptr: unsafe { voidptr(&chunks[ci + 1]) }
		}
	}
	// Helper forks share the current signature and struct-map backing arrays.
	// The master participates as chunk 0, so make its next metadata write detach
	// instead of reallocating storage while helpers are reading it.
	t.mark_parallel_worker_maps_shared()
	t.temp_counter = 0
	fail := os.getenv('V3_TEST_PTHREAD_CREATE_FAIL')
	mut tasks := []workers.Task{cap: chunk_count}
	for ci in 0 .. chunk_count {
		helper_idx := ci - 1
		tasks << workers.Task{
			run:        transform_chunk_thread
			arg:        unsafe { voidptr(&args[ci]) }
			force_sync: ci == 0 || fail == 'transform:all' || fail == 'transform:${helper_idx}'
		}
	}
	any_started := t.a.worker_pool.run(tasks)
	t.used_fns_helper_snapshot = unsafe { nil }
	mut absorbed := []RegionAbsorbArgs{}
	if t.building_v && t.scope_parallel_workers && t.retain_worker_results
		&& os.getenv('V3_NO_MERGE_RELOC').len == 0 {
		absorbed = t.absorb_worker_regions(transform_workers, base_nodes, base_children)
	}
	if !t.building_v {
		mut new_nodes := t.a.nodes.len
		mut new_children := t.a.children.len
		for worker in transform_workers {
			ww := unsafe { &Transformer(worker) }
			new_nodes += ww.a.nodes.len - base_nodes
			new_children += ww.a.children.len - base_children
		}
		if new_nodes > t.a.nodes.cap {
			t.a.nodes.grow_cap(new_nodes - t.a.nodes.cap)
		}
		if new_children > t.a.children.cap {
			t.a.children.grow_cap(new_children - t.a.children.cap)
		}
	}
	// Merge each helper in fixed chunk order for deterministic node ids.
	for ci in 0 .. thread_count {
		ww := unsafe { &Transformer(transform_workers[ci]) }
		t.merge_worker_used_fns(ww)
		if t.merge_regions_absorbed {
			t.merge_absorbed_node_shift = absorbed[ci].node_shift
			t.merge_absorbed_child_shift = absorbed[ci].child_shift
		}
		// Helpers append into fresh master IDs; their private caches cannot have
		// populated this range. Publish only the relocated worker annotations.
		t.merge_worker(ww, chunks[ci + 1], base_nodes, base_children, false)
	}
	mut free_tasks := []workers.Task{cap: clone_storage.len}
	for ci, storage in clone_storage {
		if storage.scope != unsafe { nil } || storage.nodes.bytes > 0 {
			free_tasks << workers.Task{
				run:        transform_clone_storage_free_thread
				arg:        unsafe { voidptr(&clone_storage[ci]) }
				force_sync: ci == 0
			}
		}
	}
	t.a.worker_pool.run(free_tasks)
	t.merge_regions_absorbed = false
	t.merge_regions_relocated = false
	t.tc.unfreeze_type_cache_after_forks()
	return any_started
}

// SharedTableFlags holds the master's detach-on-write flags for the tables
// that shared-base helpers read while the master keeps transforming.
struct SharedTableFlags {
	signature    bool
	structs      bool
	tc_signature bool
	tc_structs   bool
}

// mark_shared_tables_for_helpers makes the master copy its signature and struct
// tables before writing them while helpers still read the originals, and
// returns the previous flags for end_shared_tables_for_helpers.
fn (mut t Transformer) mark_shared_tables_for_helpers() SharedTableFlags {
	mut tc_signature := false
	mut tc_structs := false
	if !isnil(t.tc) {
		mut master_tc := unsafe { &types.TypeChecker(voidptr(t.tc)) }
		tc_signature = master_tc.transform_signature_maps_shared
		tc_structs = master_tc.transform_struct_maps_shared
		master_tc.transform_signature_maps_shared = true
		master_tc.transform_struct_maps_shared = true
	}
	prev := SharedTableFlags{
		signature:    t.signature_maps_shared
		structs:      t.struct_maps_shared
		tc_signature: tc_signature
		tc_structs:   tc_structs
	}
	t.signature_maps_shared = true
	t.struct_maps_shared = true
	return prev
}

// end_shared_tables_for_helpers runs after the helpers have joined. A table the
// master never wrote has no concurrent readers any more, so it goes back to its
// previous flag instead of being copied by a later serial write; a table the
// master already detached stays private.
fn (mut t Transformer) end_shared_tables_for_helpers(prev SharedTableFlags) {
	if t.signature_maps_shared {
		t.signature_maps_shared = prev.signature
	}
	if t.struct_maps_shared {
		t.struct_maps_shared = prev.structs
	}
	if !isnil(t.tc) {
		mut master_tc := unsafe { &types.TypeChecker(voidptr(t.tc)) }
		if master_tc.transform_signature_maps_shared {
			master_tc.transform_signature_maps_shared = prev.tc_signature
		}
		if master_tc.transform_struct_maps_shared {
			master_tc.transform_struct_maps_shared = prev.tc_structs
		}
	}
}

fn (mut t Transformer) mark_parallel_worker_maps_shared() {
	t.signature_maps_shared = true
	t.struct_maps_shared = true
	t.call_param_types_decl_shared = true
	if !isnil(t.tc) {
		mut master_tc := unsafe { &types.TypeChecker(voidptr(t.tc)) }
		master_tc.transform_signature_maps_shared = true
		master_tc.transform_struct_maps_shared = true
	}
}

// shared_transform_job_count caps the shared-base worker count: no clones, so
// only core count and item count matter.
fn shared_transform_job_count(n_runtime_jobs int, n_items int) int {
	if n_runtime_jobs <= 0 || n_items <= 0 { return 0 }
	mut n := n_runtime_jobs
	if n > max_shared_selfhost_transform_jobs {
		n = max_shared_selfhost_transform_jobs
	}
	if n > n_items {
		n = n_items
	}
	return n
}

// shared_region_test_percent returns the percentage of its size that every append region of a
// shared transform keeps: the number in `V3_TEST_SHARED_REGION_PERCENT` when it is 0 to 99, which
// tests set to make the regions run out of room, and 100 when it is unset or anything else.
fn shared_region_test_percent() int {
	text := os.getenv('V3_TEST_SHARED_REGION_PERCENT')
	if text.len == 0 || text.len > 2 || !text.bytes().all(it.is_digit()) {
		return 100
	}
	return text.int()
}

// shared_region_view builds a FlatAst whose arrays alias the master's data but
// whose len/cap bound this worker's private append region [nstart, nend) /
// [cstart, cend). Base reads (ids below nstart) see the shared immutable base;
// appends land in the region, so the new node ids are already master-global.
// .nogrow turns a region overflow into a loud panic instead of a realloc that
// would free the master's live block.
fn shared_region_view(mut a flat.FlatAst, nstart int, nend int, cstart int, cend int) &flat.FlatAst {
	mut view := shared_region_view_without_parents(a, nstart, nend, cstart, cend)
	a.fork_parents_to(mut view, nstart)
	return view
}

// shared_region_view_lazy_parents is shared_region_view for a view that is used on
// this thread while `a` is idle, so it can take the parent snapshot when it needs it.
fn shared_region_view_lazy_parents(mut a flat.FlatAst, nstart int, nend int, cstart int, cend int) &flat.FlatAst {
	mut view := shared_region_view_without_parents(a, nstart, nend, cstart, cend)
	a.fork_parents_lazily_to(mut view, nstart)
	return view
}

fn shared_region_view_without_parents(a &flat.FlatAst, nstart int, nend int, cstart int, cend int) &flat.FlatAst {
	mut nodes := []Node{}
	mut children := []NodeId{}
	unsafe {
		nodes.data = a.nodes.data
		nodes.len = nstart
		nodes.cap = nend
		nodes.flags.set(.nogrow)
		children.data = a.children.data
		children.len = cstart
		children.cap = cend
		children.flags.set(.nogrow)
	}
	mut view := &flat.FlatAst{
		nodes:                         nodes
		children:                      children
		guard_exhaustive_match:        a.guard_exhaustive_match
		batch_renamed_types:           a.batch_renamed_types
		user_code_start:               a.user_code_start
		parsed_node_count:             a.parsed_node_count
		disabled_fns:                  a.disabled_fns
		noreturn_fns:                  a.noreturn_fns
		contextual_anon_struct_types:  a.contextual_anon_struct_types
		synthesized_anon_struct_types: a.synthesized_anon_struct_types
		source_files:                  a.source_files
		cached_header_sources:         a.cached_header_sources
		shared_import_names:           a.shared_import_names
		full_import_types:             a.full_import_types
		template_call_sites:           a.template_call_sites
		template_actions:              a.template_actions
		source_buffers:                a.source_buffers
		text_values:                   a.text_values
		text_ids:                      a.text_ids
		worker_pool:                   a.worker_pool
		specialized_fn_nodes:          a.specialized_fn_nodes.clone()
		specialized_fn_modules:        a.specialized_fn_modules.clone()
		specialized_fn_files:          a.specialized_fn_files.clone()
	}
	return view
}

// handed_back_items_in_source_order returns the items of each chunk after the
// first `lowered[ci]`, which its fixed region had no room for, sorted by
// fn_idx. The chunks are not contiguous ranges of the source, so the sort makes
// the serial pass after the join lower them in the order a one-job build does.
fn handed_back_items_in_source_order(chunks [][]FnWorkItem, lowered []int) []FnWorkItem {
	mut items := []FnWorkItem{}
	for ci, chunk in chunks {
		if lowered[ci] < chunk.len {
			items << chunk[lowered[ci]..]
		}
	}
	items.sort(a.fn_idx < b.fn_idx)
	return items
}

// run_parallel_transform_shared is the clone-free variant of the parallel
// transform: all threads (master included) work directly on the master arrays.
// Fn subtrees are disjoint node ranges, transform only rewrites nodes inside
// the fn currently being lowered (plus appends), and stray out-of-range writes
// are intercepted (see base_write_allowed), so threads never touch each
// other's slots. Each thread appends into its own pre-partitioned capacity
// region; the master then compacts the regions into the final sequential
// layout with the same shift arithmetic merge_worker always used (a region
// start plays the role the clone base played). A thread lowers the functions
// of its chunk until one has no room left in its region; the functions it did
// not lower are added after the join to handed_back_items, and
// transform_handed_back_items lowers them on the growable arrays.
fn (mut t Transformer) run_parallel_transform_shared(items []FnWorkItem, base_nodes int, base_children int, n_jobs int) bool {
	mut ttsw := time.new_stopwatch()
	// The tail reserved for monomorphization is not this pool's.
	node_pool := t.a.nodes.cap - t.a.monomorph_tail_nodes - base_nodes
	child_pool := t.a.children.cap - t.a.monomorph_tail_children - base_children
	if node_pool <= 0 || child_pool <= 0 || items.len < min_parallel_transform_items {
		t.transform_pure_items_serial(items)
		return false
	}
	// A test can shrink every append region (see shared_region_test_percent).
	region_percent := i64(shared_region_test_percent())
	region_node_pool := int(i64(node_pool) * region_percent / 100)
	region_child_pool := int(i64(child_pool) * region_percent / 100)
	t.tc.freeze_type_cache_for_forks()
	// Worker call resolutions for appended nodes land in the master's sparse
	// call-name map as each helper is merged, most of them while the pool is
	// still running. Size it before the first merge: grown through every
	// doubling, it left several times its final size behind in the stage arena.
	if t.tc.parallel_check_sparse {
		t.tc.sparse_resolved_calls.reserve(u32(t.tc.sparse_resolved_calls.len +
			base_nodes / shared_sparse_call_names_per_base_nodes))
	}
	// The same holds for the log of rewritten base nodes that every merge extends.
	if t.scope_parallel_workers && t.retain_worker_results {
		t.scoped_owned_base_log.ensure_cap(t.scoped_owned_base_log.len +
			base_nodes / shared_owned_base_log_per_base_nodes)
	}
	// Every helper inherits the list of alias receiver signatures with the number of
	// signatures it covers. A prepared transformer listed them from another checker:
	// list them again while the stage arena is current, before the first fork.
	t.refresh_alias_receiver_fns()
	// The chunk partition, its cost tables and the helper forks below are
	// only read until the join; keep them out of the retained stage arena.
	setup_scope := transform_worker_scope_begin(t.scope_parallel_workers)
	mut chunk_target := n_jobs * shared_transform_chunks_per_job
	if chunk_target > items.len {
		chunk_target = items.len
	}
	job_chunks := split_work_items_by_file_runs(items, chunk_target, shared_master_chunk_share_percent)
	// Helpers that only run scoped batches can be forked cheaply and in any
	// number, so their chunks are cut into pieces for a queue. The pieces keep the
	// order of the chunks: node numbering and merge order stay those of one chunk
	// per job.
	pull_pieces := t.building_v && t.scope_parallel_workers && job_chunks.len > 1
		&& os.getenv('V3_NO_TRANSFORM_PIECES') == ''
	chunks := if pull_pieces {
		split_chunks_into_pieces(job_chunks, n_jobs)
	} else {
		job_chunks
	}
	chunk_count := chunks.len
	thread_count := chunk_count - 1
	// Pool.run queues asynchronous work before running synchronous tasks. Give
	// the caller the same number of chunks as every persistent worker so its
	// core remains useful across both scheduling waves.
	mut sync_chunk_count := chunk_count - (n_jobs - 1) * shared_transform_chunks_per_job
	if sync_chunk_count < 1 {
		sync_chunk_count = 1
	}
	// The reserved capacity is cut into per-chunk append regions by
	// shared_region_starts, from each piece's cost and the room of its largest
	// function.
	mut costs := []i64{len: chunk_count}
	mut margins := []i64{len: chunk_count}
	for ci in 0 .. chunk_count {
		mut largest := 0
		for it in chunks[ci] {
			costs[ci] += i64(it.cost) + 1
			if it.cost > largest {
				largest = it.cost
			}
		}
		if chunks[ci].len > 0 {
			margins[ci] = shared_region_item_room(largest) * region_percent / 100
		}
	}
	region_floor := if pull_pieces { i64(shared_piece_region_floor_cost) } else { i64(0) }
	node_starts := shared_region_starts(base_nodes, region_node_pool, costs, margins, region_floor)
	child_starts := shared_region_starts(base_children, region_child_pool, costs, margins,
		region_floor)
	t.base_write_intercept = true
	t.defer_oor_writes = true
	t.shared_base_nodes = base_nodes
	t.shared_base_children = base_children
	t.node_context_read_only = true
	// The caller transforms the first chunk while helpers run. Give every helper
	// an immutable used-function snapshot instead of making it read the caller's map
	// while the caller records newly discovered helpers in that map.
	shared_used_fns := t.used_fns.clone()
	t.used_fns_helper_snapshot = unsafe { &shared_used_fns }
	t.timing_profile('  [ttime]     ss split+part  ${f64(ttsw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	mut args := []SharedChunkArgs{len: chunk_count}
	args[0] = SharedChunkArgs{
		worker:    voidptr(t)
		items_ptr: unsafe { voidptr(&chunks[0]) }
		is_master: true
		batches:   if pull_pieces { shared_piece_batch_count(chunks[0]) } else { 0 }
	}
	mut sfsw := time.new_stopwatch()
	for ci in 0 .. thread_count {
		if pull_pieces {
			// fork_shared_pieces forks this helper once the pool is running.
			args[ci + 1] = SharedChunkArgs{
				items_ptr: unsafe { voidptr(&chunks[ci + 1]) }
				batches:   shared_piece_batch_count(chunks[ci + 1])
			}
			continue
		}
		view := shared_region_view(mut t.a, node_starts[ci + 1], node_starts[ci + 2], child_starts[ci + 1], child_starts[ci + 2])
		view_ms := f64(sfsw.elapsed().microseconds()) / 1000.0
		wtc := t.tc.fork_for_parallel_transform(view)
		tc_ms := f64(sfsw.elapsed().microseconds()) / 1000.0
		// Helpers read the immutable used-function snapshot installed above and
		// record only their own discoveries, so they need no private copy of the
		// whole used set (one clone per helper, and the merge re-inserted every
		// entry of every copy).
		mut ww := t.fork_worker_config(view, wtc, false)
		ww.defer_oor_writes = false
		ww.global_temp_counter = node_starts[ci + 1] // see fork_shared_pieces
		args[ci + 1] = SharedChunkArgs{
			worker:    voidptr(ww)
			items_ptr: unsafe { voidptr(&chunks[ci + 1]) }
		}
		t.timing_profile('  [ttime]     ss fork ${ci} view ${view_ms:.2f} tc ${tc_ms - view_ms:.2f} wk ${f64(sfsw.elapsed().microseconds()) / 1000.0 - tc_ms:.2f} ms')
		sfsw.restart()
	}
	// The master takes region 0, which is [base, node_starts[1]) — exactly
	// where compaction wants its output, so its appends need no shifting
	// and its checker-cache writes use final node ids. Bound its arrays so
	// an overflow panics instead of reallocating the shared block away
	// from under the workers.
	orig_nodes_cap := t.a.nodes.cap
	orig_children_cap := t.a.children.cap
	unsafe {
		t.a.nodes.cap = node_starts[1]
		t.a.nodes.flags.set(.nogrow)
		t.a.children.cap = child_starts[1]
		t.a.children.flags.set(.nogrow)
	}
	t.temp_counter = 0
	fail := os.getenv('V3_TEST_PTHREAD_CREATE_FAIL')
	mut tasks := []workers.Task{cap: chunk_count}
	mut pull_args := []SharedPullArgs{}
	if pull_pieces {
		queue := chan int{cap: thread_count}
		done := chan int{cap: thread_count}
		// An early merge counts on the regions being relocated and moved in place
		// after the join (see merge_and_pull_shared_pieces).
		merges_early := (t.retain_worker_results || t.stage_scope != unsafe { nil })
			&& os.getenv('V3_NO_MERGE_RELOC').len == 0
			&& os.getenv('V3_NO_EARLY_MERGE').len == 0
		pull_count := if n_jobs < chunk_count { n_jobs } else { chunk_count }
		pull_args = []SharedPullArgs{cap: pull_count}
		for pi in 0 .. pull_count {
			pull_args << SharedPullArgs{
				master:       voidptr(t)
				pieces:       unsafe { voidptr(&args) }
				chunks:       unsafe { voidptr(&chunks) }
				queue:        queue
				done:         done
				node_starts:  node_starts
				child_starts: child_starts
				is_caller:    pi == 0
				merges_early: merges_early
			}
		}
		// The caller's task comes first: when every task runs on the caller, it has
		// to fork and queue the helpers before another task waits for the queue.
		for pi in 0 .. pull_count {
			helper_idx := pi - 1
			tasks << workers.Task{
				run:        shared_pull_thread
				arg:        unsafe { voidptr(&pull_args[pi]) }
				force_sync: pi == 0 || fail == 'transform:all' || fail == 'transform:${helper_idx}'
			}
		}
	} else {
		for ci in 0 .. chunk_count {
			helper_idx := ci - 1
			tasks << workers.Task{
				run:        shared_chunk_thread
				arg:        unsafe { voidptr(&args[ci]) }
				force_sync: ci < sync_chunk_count || fail == 'transform:all'
					|| fail == 'transform:${helper_idx}'
			}
		}
	}
	transform_worker_scope_leave(setup_scope)
	t.timing_profile('  [ttime]   shared setup     ${f64(ttsw.elapsed().microseconds()) / 1000.0:7.2f} ms (chunks: ${chunk_count}, jobs: ${n_jobs})')
	ttsw.restart()
	// The helpers read the master's signature and struct tables through their
	// forks while the master transforms chunk 0 and absorbs its own batches, so
	// the master must detach a table before its first write instead of
	// rehashing it under the helpers.
	share_flags := t.mark_shared_tables_for_helpers()
	any_started := t.a.worker_pool.run(tasks)
	t.end_shared_tables_for_helpers(share_flags)
	t.node_context_read_only = false
	t.timing_profile('  [ttime]   shared pool.run  ${f64(ttsw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	$if v_ttime ? {
		for ci, arg in args {
			items_arg := unsafe { &[]FnWorkItem(arg.items_ptr) }
			t.timing_profile('  [ttime]     chunk ${ci:2} items=${items_arg.len:4} cost=${arg.cost:8} master=${arg.is_master} ${f64(arg.elapsed_us) / 1000.0:7.2f} ms')
		}
	}
	ttsw.restart()
	unsafe {
		t.a.nodes.cap = orig_nodes_cap
		t.a.nodes.flags.clear(.nogrow)
		t.a.children.cap = orig_children_cap
		t.a.children.flags.clear(.nogrow)
	}
	// The master chunk can publish its scoped batches eagerly, which clears
	// worker_scope before this merge. Its bodies were still transformed and
	// must be excluded from the late-use pass just like helper chunks.
	for item in chunks[0][..args[0].lowered] {
		if item.fn_idx >= 0 && item.fn_idx < t.transformed_fns.len {
			t.transformed_fns[item.fn_idx] = true
		}
	}
	// The functions a fixed region had no room for are lowered after the join,
	// against the growable arrays.
	t.handed_back_items << handed_back_items_in_source_order(chunks, args.map(it.lowered))
	if t.retain_worker_results && t.worker_scope != unsafe { nil } {
		mut master_base_nodes := t.scoped_owned_base_node_ids()
		for write in t.deferred_base_writes {
			master_base_nodes << write.idx
		}
		t.retained_worker_regions << ScopedTransformRegion{
			scope:      t.worker_scope
			new_start:  base_nodes
			new_end:    t.a.nodes.len
			base_nodes: master_base_nodes
		}
	}
	// Relocate every worker region's appended ids in place first, in
	// parallel: the shifts derive from the deterministic region content
	// lengths, so the serial compaction below degrades to plain memmoves.
	// Only valid when compaction will not re-clone nodes (clone_worker_nodes
	// in merge_worker re-reads children_start values).
	// The helpers the caller merged while the pool was running (see
	// merge_and_pull_shared_pieces) are in place already; the join only has the
	// helpers after them left.
	mut merged_count := 0
	if pull_args.len > 0 && pull_args[0].merged_count > 0 {
		merged_count = pull_args[0].merged_count
		unsafe {
			t.a.nodes.grow_len(pull_args[0].merged_nodes)
			t.a.children.grow_len(pull_args[0].merged_children)
		}
	}
	unmerged_workers := args[1 + merged_count..].map(it.worker)
	unmerged_node_starts := node_starts[1 + merged_count..chunk_count]
	unmerged_child_starts := child_starts[1 + merged_count..chunk_count]
	if unmerged_workers.len > 0 && (t.retain_worker_results || t.stage_scope != unsafe { nil })
		&& os.getenv('V3_NO_MERGE_RELOC').len == 0 {
		t.relocate_worker_regions(unmerged_workers, unmerged_node_starts, unmerged_child_starts)
	}
	// Worker call resolutions for appended nodes land in the master's sparse
	// call-name map. Size it once for every region instead of rehashing through
	// each doubling while merging (prealloc keeps the outgrown entry arrays).
	if t.tc.parallel_check_sparse {
		mut worker_calls := 0
		for worker in unmerged_workers {
			ww := unsafe { &Transformer(worker) }
			if !isnil(ww.tc.fork_overlay) {
				worker_calls += ww.tc.fork_overlay.resolved_calls.len
			}
		}
		if worker_calls > 0 {
			t.tc.sparse_resolved_calls.reserve(u32(t.tc.sparse_resolved_calls.len +
				worker_calls))
		}
	}
	// Compact each worker region in fixed order (deterministic
	// node numbering). merge_worker treats the region start exactly like a
	// clone's base offset; compaction always moves content left, so the
	// copies never collide with unmerged regions.
	mut merge_used_ms := f64(0)
	mut merge_core_ms := f64(0)
	mut mwsw := time.new_stopwatch()
	// Relocated regions are plain moves: do them all up front on the pool, so
	// the serial loop below only publishes each worker's annotations.
	compactions := if t.merge_regions_relocated && unmerged_workers.len > 0
		&& os.getenv('V3_NO_PARALLEL_COMPACT').len == 0 {
		t.compact_worker_regions_parallel(unmerged_workers, unmerged_node_starts, unmerged_child_starts)
	} else {
		[]RegionCompaction{}
	}
	if merged_count > 0 && unmerged_workers.len == 0 {
		// No region was left for the compaction, which releases the storage the
		// regions were moved out of.
		unsafe { t.a.discard_unused_capacity() }
	}
	t.timing_profile('  [ttime]     mg compact     ${f64(mwsw.elapsed().microseconds()) / 1000.0:7.2f} ms (regions: ${compactions.len})')
	$if v_ttime ? {
		for ci in 0 .. thread_count {
			ww := unsafe { &Transformer(args[ci + 1].worker) }
			t.timing_profile('  [ttime]     mg region ${ci}: nodes [${node_starts[ci + 1]}, ${ww.a.nodes.len}) cap ${node_starts[ci + 2]} children [${child_starts[ci + 1]}, ${ww.a.children.len}) cap ${child_starts[ci + 2]} merged ${args[ci + 1].merged}')
		}
	}
	for ci in merged_count .. thread_count {
		ww := unsafe { &Transformer(args[ci + 1].worker) }
		mwsw.restart()
		t.merge_worker_used_fns(ww)
		merge_used_ms += f64(mwsw.elapsed().microseconds()) / 1000.0
		deferred_start := t.deferred_base_writes.len
		mut merged_node_start := t.a.nodes.len
		if compactions.len > 0 {
			move := compactions[ci - merged_count]
			t.merge_regions_absorbed = true
			t.merge_absorbed_node_shift = i32(move.node_dst - move.node_src)
			t.merge_absorbed_child_shift = i32(move.child_dst - move.child_src)
			merged_node_start = move.node_dst
		}
		mwsw.restart()
		// Compaction appends each worker at the current master end. Sparse cache
		// entries from the master and earlier workers end before that fresh range,
		// so clearing every new id would only hash absent keys. Only the functions
		// the helper lowered are merged; the rest were handed back above.
		lowered_items := chunks[ci + 1][..args[ci + 1].lowered].clone()
		t.merge_worker(ww, lowered_items, node_starts[ci + 1], child_starts[ci + 1], false)
		merged_node_end := if compactions.len > 0 {
			compactions[ci - merged_count].node_dst + compactions[ci - merged_count].node_len
		} else {
			t.a.nodes.len
		}
		merge_core_ms += f64(mwsw.elapsed().microseconds()) / 1000.0
		if ww.worker_scope != unsafe { nil } && !t.retain_worker_results {
			t.clone_deferred_worker_writes_from(deferred_start)
			transform_worker_scope_free(ww.worker_scope)
		} else if ww.worker_scope != unsafe { nil } {
			mut worker_base_nodes := ww.scoped_owned_base_node_ids()
			for item in lowered_items {
				worker_base_nodes << item.fn_idx
			}
			for write in ww.deferred_base_writes {
				worker_base_nodes << write.idx
			}
			t.retained_worker_regions << ScopedTransformRegion{
				scope:      ww.worker_scope
				new_start:  merged_node_start
				new_end:    merged_node_end
				base_nodes: worker_base_nodes
			}
		}
	}
	t.merge_regions_absorbed = false
	t.merge_regions_relocated = false
	t.timing_profile('  [ttime]   shared merge     ${f64(ttsw.elapsed().microseconds()) / 1000.0:7.2f} ms (used: ${merge_used_ms:.2f}, core: ${merge_core_ms:.2f})')
	ttsw.restart()
	if t.retain_worker_results {
		t.clone_sum_eq_types_owned()
		t.clone_auto_str_types_owned()
		t.clone_default_clone_types_owned()
	}
	t.base_write_intercept = false
	t.defer_oor_writes = false
	t.shared_base_nodes = -1
	t.shared_base_children = -1
	t.used_fns_helper_snapshot = unsafe { nil }
	t.flush_deferred_base_writes()
	if t.ignored_comptime_for_log.len > 0 {
		t.grow_ignored_comptime_for_nodes()
		for idx in t.ignored_comptime_for_log {
			if idx >= 0 && idx < t.ignored_comptime_for_nodes.len {
				t.ignored_comptime_for_nodes[idx] = true
			}
		}
	}
	t.tc.unfreeze_type_cache_after_forks()
	if pull_args.len > 0 {
		transform_worker_scope_free(pull_args[0].fork_scope)
		for pull_arg in pull_args {
			transform_worker_scope_free(pull_arg.merge_scope)
		}
	}
	transform_worker_scope_free(setup_scope)
	t.timing_profile('  [ttime]   shared tail      ${f64(ttsw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	return any_started
}

// shared_region_starts cuts `pool` slots of one array, from `base`, into one
// append region per piece and returns the start of each region and the end of
// the last. Region i gets margins[i], then a share of the rest of the pool
// proportional to costs[i] + floor. When the margins add up to more than half
// the pool, or the pool is not positive, they are left out and the whole pool
// is shared by cost. When the costs and floors add up to more than zero, the
// last region ends at base + pool. `margins` has one entry per entry of `costs`.
fn shared_region_starts(base int, pool int, costs []i64, margins []i64, floor i64) []int {
	mut margin_sum := i64(0)
	for m in margins {
		margin_sum += m
	}
	use_margins := pool > 0 && margin_sum <= i64(pool) / 2
	rest := if use_margins { i64(pool) - margin_sum } else { i64(pool) }
	mut total := i64(0)
	for c in costs {
		total += c + floor
	}
	if total <= 0 {
		total = 1
	}
	mut starts := []int{len: costs.len + 1}
	starts[0] = base
	mut acc_cost := i64(0)
	mut acc_margin := i64(0)
	for i, c in costs {
		acc_cost += c + floor
		if use_margins {
			acc_margin += margins[i]
		}
		starts[i + 1] = base + int(acc_margin + rest * acc_cost / total)
	}
	return starts
}

// The borrow-summary body analyses of a compiler-sized program take most of
// the transform preparation. Below this many candidates a serial pass is cheap.
const min_borrow_prescan_candidates = 512
// Each helper forks the checker and the transformer, ~0.5 ms, while a serial
// pass walks the candidates' declarations at 15-100 ns a node: 0.65 ms for the
// 44K nodes of regex_test, ~150 ms for the 1.6M of the compiler. Helpers start
// from this many nodes, and one more for each further share of them.
const min_borrow_prescan_body_nodes = 131072
const borrow_prescan_body_nodes_per_job = 65536
// An appended declaration, which the checker's top-level index does not cover,
// counts as this many nodes.
const borrow_prescan_appended_decl_nodes = 64
// The preparation thread has to finish before markused does, and by the time
// it gets here the pool phase of markused has ended: the helpers have most of
// the cores to themselves, and they pull their work from one queue.
const max_borrow_prescan_jobs = 12
// The helper threads pull declarations in blocks of this many from one queue, so
// no thread is left with a long share when the others have finished.
const borrow_prescan_block_items = 32

// BorrowPrescanArgs is the payload of one borrow-summary prescan thread.
struct BorrowPrescanArgs {
	worker     voidptr // &Transformer
	candidates voidptr // &[]BorrowCandidate
	items      voidptr // &[]BorrowDeclItem
	results    voidptr // &[]BorrowBodyResult
	provenance voidptr // &[]CallProvenanceDeclSummary
	queue      chan int
mut:
	scope voidptr
}

// borrow_prescan_thread summarises queued blocks of declarations on a private
// transformer: the borrow analysis of every candidate parameter and the
// call-provenance summary. The results stay in the thread's arena until the
// fixed point has read them (see BorrowPrescan.release).
fn borrow_prescan_thread(arg voidptr) voidptr {
	mut a := unsafe { &BorrowPrescanArgs(arg) }
	mut w := unsafe { &Transformer(a.worker) }
	candidates := unsafe { &[]BorrowCandidate(a.candidates) }
	items := unsafe { &[]BorrowDeclItem(a.items) }
	mut results := unsafe { &[]BorrowBodyResult(a.results) }
	mut provenance := unsafe { &[]CallProvenanceDeclSummary(a.provenance) }
	scope := transform_worker_scope_begin(true)
	w.borrow_param_mentions = &BorrowParamMentions{}
	for {
		block := <-a.queue or { break }
		start := block * borrow_prescan_block_items
		end := int_min(items.len, start + borrow_prescan_block_items)
		for i in start .. end {
			item := unsafe { &(*items)[i] }
			for ci in item.cand_start .. item.cand_end {
				result := w.prescan_fixed_array_borrow_body(unsafe { (*candidates)[ci] })
				unsafe {
					(*results)[ci] = result
				}
			}
			summary := w.call_provenance_decl_summary(*item)
			unsafe {
				(*provenance)[i] = summary
			}
		}
	}
	transform_worker_scope_leave(scope)
	a.scope = scope
	return unsafe { nil }
}

// prescan_fixed_array_borrow_bodies summarises the declarations on helper
// threads before the serial fixed point, with no borrow summary proven: the
// fixed point reads off each body analysis what the serial one would find (see
// BorrowBodyResult), and a call-provenance summary reads no other summary.
// borrow_prescan_body_nodes estimates how many nodes a serial borrow analysis of
// `candidates` walks: the sizes of their declarations, which own the contiguous
// node range after the previous top-level node.
fn (t &Transformer) borrow_prescan_body_nodes(candidates []BorrowCandidate) int {
	top := t.tc.top_level_idx
	indexed_end := t.tc.top_level_idx_nodes_len
	mut nodes := 0
	mut last_decl := -1
	for c in candidates {
		// The candidates of one declaration are listed together.
		if c.decl == last_decl { continue }
		last_decl = c.decl
		if top.len == 0 || c.decl >= indexed_end {
			nodes += borrow_prescan_appended_decl_nodes
			continue
		}
		mut lo := 0
		mut hi := top.len
		for lo < hi {
			mid := lo + (hi - lo) / 2
			if int(top[mid]) < c.decl {
				lo = mid + 1
			} else {
				hi = mid
			}
		}
		previous := if lo > 0 { int(top[lo - 1]) } else { -1 }
		nodes += c.decl - previous
	}
	return nodes
}

fn (mut t Transformer) prescan_fixed_array_borrow_bodies(candidates []BorrowCandidate, items []BorrowDeclItem) BorrowPrescan {
	if candidates.len < min_borrow_prescan_candidates || isnil(t.tc) || !t.parallel_enabled
		|| t.var_types.len > 0 || t.smartcast_stack.len > 0 {
		return BorrowPrescan{}
	}
	mut n_jobs := int_min(runtime.nr_jobs(), max_borrow_prescan_jobs)
	if !t.force_borrow_prescan {
		body_nodes := t.borrow_prescan_body_nodes(candidates)
		if body_nodes < min_borrow_prescan_body_nodes {
			return BorrowPrescan{}
		}
		n_jobs = int_min(n_jobs, body_nodes / borrow_prescan_body_nodes_per_job)
	}
	if n_jobs < 2 {
		return BorrowPrescan{}
	}
	t.tc.freeze_type_cache_for_forks()
	// The result arrays, the queue and the helper forks are read until the fixed
	// point has finished: they live in an arena that is released with the
	// helpers' own (see BorrowPrescan.release), not in the caller's.
	master_scope := transform_worker_scope_begin(true)
	mut results := []BorrowBodyResult{len: candidates.len}
	mut provenance := []CallProvenanceDeclSummary{len: items.len}
	n_blocks := (items.len + borrow_prescan_block_items - 1) / borrow_prescan_block_items
	queue := chan int{cap: n_blocks}
	for block in 0 .. n_blocks {
		queue <- block
	}
	queue.close()
	mut args := []BorrowPrescanArgs{cap: n_jobs}
	for _ in 0 .. n_jobs {
		wtc := t.tc.fork_for_parallel_transform(t.a)
		mut w := t.fork_scan_worker(wtc)
		// The analysis reads the transformer's current declaration context.
		w.cur_file = t.cur_file
		w.cur_module = t.cur_module
		w.cur_fn_name = t.cur_fn_name
		w.cur_fn_source_file = t.cur_fn_source_file
		w.cur_fn_source_module = t.cur_fn_source_module
		w.cur_fn_receiver_name = t.cur_fn_receiver_name
		w.set_cur_fn_ret_type(t.cur_fn_ret_type)
		w.in_call_callee = t.in_call_callee
		w.in_const_init = t.in_const_init
		w.in_return_expr = t.in_return_expr
		w.expected_expr_node = t.expected_expr_node
		w.set_expected_expr_type(t.expected_expr_type)
		// Helpers analyse against no proven summaries (see BorrowBodyResult).
		w.fixed_array_borrow_params = map[int][]bool{}
		w.call_provenance_borrow_params = map[int][]bool{}
		args << BorrowPrescanArgs{
			worker:     voidptr(w)
			candidates: unsafe { voidptr(&candidates) }
			items:      unsafe { voidptr(&items) }
			results:    unsafe { voidptr(&results) }
			provenance: unsafe { voidptr(&provenance) }
			queue:      queue
		}
	}
	// The self-host preparation gives the master the closure-return scan instead
	// of a share. It reads only the AST and the checker, whose type cache is
	// frozen for the helpers; the helpers forked the map it fills.
	scan_closures := t.closure_scan_beside_borrow_prescan && !t.exclusive_closure_returns_done
	first_helper := if scan_closures { 0 } else { 1 }
	mut threads := []thread voidptr{cap: n_jobs}
	for ci in first_helper .. n_jobs {
		threads << spawn borrow_prescan_thread(unsafe { voidptr(&args[ci]) })
	}
	// What the caller builds from here on outlives the prescan.
	transform_worker_scope_leave(master_scope)
	if scan_closures {
		sw := time.new_stopwatch()
		t.exclusive_closure_return_fns = map[string]bool{}
		t.owned_capture_closure_return_fns = map[string]bool{}
		t.collect_exclusive_closure_return_fns()
		t.prepare_times.closure_scans = f64(sw.elapsed().microseconds()) / 1000.0
	} else {
		borrow_prescan_thread(unsafe { voidptr(&args[0]) })
	}
	threads.wait()
	t.tc.unfreeze_type_cache_after_forks()
	mut scopes := []voidptr{cap: n_jobs + 1}
	for arg in args {
		if arg.scope != unsafe { nil } {
			scopes << arg.scope
		}
	}
	// Last: the helpers' arenas are listed in an array of this one.
	if master_scope != unsafe { nil } {
		scopes << master_scope
	}
	return BorrowPrescan{
		results:    results
		provenance: provenance
		scopes:     scopes
	}
}

// LateScanChunkArgs is the payload handed to each late-name-scan worker.
struct LateScanChunkArgs {
	worker          voidptr          = unsafe { nil } // &Transformer
	cands_ptr       voidptr          = unsafe { nil } // &[]LateFnCandidate
	used            &map[string]bool = unsafe { nil }
	candidate_names &map[string]bool = unsafe { nil }
	gate            &LateScanGate    = unsafe { nil }
	results_ptr     voidptr          = unsafe { nil } // &[][]string
	index           int
	start           int
	end             int
}

// late_scan_chunk_thread runs one worker's candidate range of the late-name scan.
fn late_scan_chunk_thread(arg voidptr) voidptr {
	args := unsafe { &LateScanChunkArgs(arg) }
	mut w := unsafe { &Transformer(args.worker) }
	cands := unsafe { &[]LateFnCandidate(args.cands_ptr) }
	mut results := unsafe { &[][]string(args.results_ptr) }
	res := w.scan_late_call_names_range(*cands, args.used, args.candidate_names, args.gate, args.start, args.end)
	unsafe {
		(*results)[args.index] = res
	}
	return unsafe { nil }
}

// scan_late_call_names_dispatch runs the late-name scan across threads when
// there is enough work. The scan is read-only over the merged AST (each worker
// gets a forked TypeChecker for its private memoization), and the per-range
// results are concatenated in range order. The downstream late-work queue
// deduplicates matching names.
fn (mut t Transformer) scan_late_call_names_dispatch(cands []LateFnCandidate, used &map[string]bool, candidate_names &map[string]bool) []string {
	gate := t.new_late_scan_gate(candidate_names)
	if !t.parallel_enabled {
		return t.scan_late_call_names_range(cands, used, candidate_names, gate, 0, cands.len)
	}
	// The scan clones no ASTs (workers share the merged AST read-only), so it
	// is not bound by the clone-memory ceiling of the transform workers.
	if isnil(t.a.worker_pool) {
		t.a.worker_pool = workers.new(runtime.nr_jobs() - 1)
	}
	mut n_jobs := t.a.worker_pool.size() + 1
	if n_jobs > 10 {
		n_jobs = 10
	}
	if n_jobs > cands.len {
		n_jobs = cands.len
	}
	if cands.len < 256 || n_jobs <= 1 {
		return t.scan_late_call_names_range(cands, used, candidate_names, gate, 0, cands.len)
	}
	t.tc.freeze_type_cache_for_forks()
	bounds := late_scan_chunk_bounds(t.a, cands, n_jobs)
	thread_count := n_jobs - 1
	mut results := [][]string{len: n_jobs, init: []string{}}
	mut scan_workers := []voidptr{len: thread_count, init: unsafe { nil }}
	mut args := []LateScanChunkArgs{len: n_jobs}
	args[0] = LateScanChunkArgs{
		worker:          voidptr(t)
		cands_ptr:       unsafe { voidptr(&cands) }
		used:            unsafe { used }
		candidate_names: unsafe { candidate_names }
		gate:            gate
		results_ptr:     unsafe { voidptr(&results) }
		index:           0
		start:           bounds[0]
		end:             bounds[1]
	}
	for ci in 0 .. thread_count {
		// No AST clone: the scan never appends nodes. Only the checker is
		// forked (private type_cache) and the Transformer's per-function
		// context is private to the fork.
		ww := t.fork_scan_worker(t.tc.fork_for_parallel_transform(t.a))
		scan_workers[ci] = voidptr(ww)
		args[ci + 1] = LateScanChunkArgs{
			worker:          scan_workers[ci]
			cands_ptr:       unsafe { voidptr(&cands) }
			used:            unsafe { used }
			candidate_names: unsafe { candidate_names }
			gate:            gate
			results_ptr:     unsafe { voidptr(&results) }
			index:           ci + 1
			start:           bounds[ci + 1]
			end:             bounds[ci + 2]
		}
	}
	fail := os.getenv('V3_TEST_PTHREAD_CREATE_FAIL')
	mut tasks := []workers.Task{cap: n_jobs}
	for ci in 0 .. n_jobs {
		helper_idx := ci - 1
		tasks << workers.Task{
			run:        late_scan_chunk_thread
			arg:        unsafe { voidptr(&args[ci]) }
			force_sync: ci == 0 || fail == 'transform:all' || fail == 'transform:${helper_idx}'
		}
	}
	t.a.worker_pool.run(tasks)
	t.tc.unfreeze_type_cache_after_forks()
	mut names := []string{}
	for res in results {
		for name in res {
			names << name
		}
	}
	return names
}

// late_scan_chunk_bounds splits the candidate list into n contiguous ranges of
// roughly equal node count (the span to the next candidate approximates each
// body's subtree size).
fn late_scan_chunk_bounds(a &flat.FlatAst, cands []LateFnCandidate, n int) []int {
	mut total := i64(0)
	mut costs := []i64{cap: cands.len}
	for i, cand in cands {
		next := if i + 1 < cands.len { cands[i + 1].idx } else { a.nodes.len }
		cost := i64(next - cand.idx)
		costs << if cost > 0 { cost } else { i64(1) }
		total += costs[i]
	}
	mut bounds := []int{cap: n + 1}
	bounds << 0
	mut acc := i64(0)
	mut chunk := 1
	for i in 0 .. cands.len {
		acc += costs[i]
		if chunk < n && acc >= total * i64(chunk) / i64(n) {
			bounds << i + 1
			chunk++
		}
	}
	for bounds.len < n + 1 {
		bounds << cands.len
	}
	return bounds
}

// clamp_transform_jobs_to_clone_budget lowers the lane count until the private
// base-AST clones fit selfhost_transform_clone_budget_bytes. The master works on
// the shared base, so only the n-1 helper lanes clone.
fn clamp_transform_jobs_to_clone_budget(n_jobs int, base_nodes int, base_children int, a &flat.FlatAst) int {
	clone_bytes := u64(base_nodes) * u64(a.nodes.element_size) + u64(base_children) * u64(a.children.element_size)
	return transform_clone_budget_jobs(n_jobs, clone_bytes)
}

// transform_clone_budget_jobs is the lane arithmetic behind
// clamp_transform_jobs_to_clone_budget, split out so it can be checked without
// building an AST.
fn transform_clone_budget_jobs(n_jobs int, clone_bytes u64) int {
	if n_jobs <= 1 || clone_bytes == 0 { return n_jobs }
	affordable := selfhost_transform_clone_budget_bytes / clone_bytes
	if affordable >= u64(n_jobs - 1) { return n_jobs }
	// Only convert after bounding by the requested number of helper lanes.
	return int(affordable) + 1
}

// transform_job_count caps workers by the runtime job count and clone limit.
fn transform_job_count(n_runtime_jobs int, n_items int, scoped_selfhost bool) int {
	if n_runtime_jobs <= 0 || n_items <= 0 { return 0 }
	mut n := n_runtime_jobs
	limit := if scoped_selfhost {
		if ast_snapshots_supported() {
			// A copy-on-write lane shares the base AST's pages until it rewrites
			// them, so it costs the pages it touches rather than a whole clone and
			// the count can follow the core count. Going from 7 lanes to one per
			// core took the transform phase of the self-host from 235 ms to 148 ms
			// for 23 MiB of extra peak RSS. clamp_transform_jobs_to_clone_budget
			// still bounds it by the size of the base AST, which also covers a
			// snapshot that fails at runtime and falls back to a real copy.
			n_runtime_jobs
		} else {
			max_selfhost_transform_jobs
		}
	} else {
		max_parallel_transform_jobs
	}
	if n > limit {
		n = limit
	}
	if n > n_items {
		n = n_items
	}
	return n
}

// prepare_with_pre_scans runs prepare() while the const-array fixed-storage
// classification (a full post-markused AST pass) proceeds on a helper thread.
// The scan publishes into the master cache before this function returns, so
// transform_all_dispatch's precompute call becomes a no-op.
fn (mut t Transformer) prepare_with_pre_scans() {
	if !t.parallel_enabled || !t.skip_generics || !t.scope_parallel_workers || isnil(t.tc) {
		t.prepare()
		return
	}
	// The scan worker shares only immutable state: the AST (stable while the
	// master builds its indexes; any reserve/grow runs after this returns)
	// and the checker's post-check const/import tables. Its suffix map and
	// result cache are private and cloned out below.
	mut w := &Transformer{
		a:                               t.a
		tc:                              t.tc
		skip_generics:                   t.skip_generics
		building_v:                      t.building_v
		scope_parallel_workers:          t.scope_parallel_workers
		const_suffixes:                  map[string]string{}
		const_array_fixed_storage_cache: map[string]i8{}
	}
	scan_thread := spawn transform_const_fixed_scan_thread(voidptr(w))
	// The index builders below only read the AST and post-check tc tables
	// and write master fields prepare() never touches while they run; their
	// results are allocated in the helper's permanent thread arena. The
	// alias-suffix indexes must stay on the master: collect_types consults
	// them in declaration order.
	if os.getenv('V3_NO_PAR_TRANSFORM_PARAM_PREP') == '' {
		param_tc := t.tc.fork_for_parallel_transform(t.a)
		mut param_w := &Transformer{
			a:                           t.a
			tc:                          param_tc
			prefix_param_scan:           t.prefix_param_scan
			retain_prescan_scopes:       t.retain_prescan_scopes
			lists_borrow_decl_items:     true
			call_param_types_decl_cache: map[int][]types.Type{}
			call_param_types_decl_index: map[string]FnParamDeclRef{}
		}
		param_thread := spawn transform_param_prep_thread(voidptr(param_w))
		t.defer_pre_scan_indexes = true
		t.defer_fixed_array_borrow_prep = true
		t.receiver_suffix_index_beside_prepare = t.building_v
		index_thread := spawn transform_pre_scan_index_thread(voidptr(t))
		mut sw := time.new_stopwatch()
		t.prepare()
		t.receiver_suffix_index_beside_prepare = false
		t.prepare_times.indexes = f64(sw.elapsed().microseconds()) / 1000.0
		sw.restart()
		t.add_prescan_scope(param_thread.wait())
		t.add_prescan_scope(index_thread.wait())
		t.prepare_times.joins = f64(sw.elapsed().microseconds()) / 1000.0
		t.call_param_types_recent = unsafe { nil }
		t.clear_fn_return_name_cache()
		t.call_param_types_decl_cache = param_w.call_param_types_decl_cache.move()
		t.call_param_types_decl_shared = true
		t.call_param_types_decl_index = param_w.call_param_types_decl_index.move()
		t.call_param_types_index_ready = param_w.call_param_types_index_ready
		t.call_param_types_prepared = param_w.call_param_types_prepared
		t.borrow_decl_items_listed = param_w.borrow_decl_items_listed
		t.listed_borrow_candidates = param_w.listed_borrow_candidates
		t.listed_borrow_decl_items = param_w.listed_borrow_decl_items
		t.unresolved_borrow_decls = param_w.unresolved_borrow_decls
		t.defer_fixed_array_borrow_prep = false
		t.prepare_fixed_array_borrow_params()
	} else {
		t.defer_pre_scan_indexes = true
		index_thread := spawn transform_pre_scan_index_thread(voidptr(t))
		t.prepare()
		t.add_prescan_scope(index_thread.wait())
	}
	_ = scan_thread.wait()
	t.defer_pre_scan_indexes = false
	for key, val in w.const_array_fixed_storage_cache {
		t.const_array_fixed_storage_cache[key.clone()] = val
	}
	t.const_array_fixed_storage_ready = true
	if w.worker_scope != unsafe { nil } {
		transform_worker_scope_free(w.worker_scope)
		w.worker_scope = unsafe { nil }
	}
}
