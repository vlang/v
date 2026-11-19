module types

import os
import runtime
import time
import v.flat
import v.gen.c.naming
import v.token
import v.workers

const parallel_source_type_c_variadic = flat.source_type_id('...')

const min_parallel_check_items = 256
const max_parallel_check_jobs = 26
// Scoped workers use bounded arena batches, so let self-host checks occupy all
// of the worker pool's cores without retaining one large arena per core.
const max_scoped_check_jobs = 18
// min_parallel_check_job_cost is the work, in CheckWorkItem.cost, that pays for
// a worker of the parallel check (see parallel_check_jobs_for_cost): a program
// of 11 small functions costs 216, one of 201 costs 4,282.
const min_parallel_check_job_cost = 256
// The historical 96-batch limit remains the low-memory fallback. Prealloc
// self-host checks default to one twelfth as many batches below, amortizing
// checker fork/promotion setup while keeping each worker's scratch bounded.
const scoped_check_worker_batches = 96
// A serial checker owns the whole import graph instead of one worker shard, so
// use finer arena batches to keep compiler-module checks below the memory cap.
const scoped_check_serial_batches = 64
// A batch forks the checker and promotes its results back, ~0.3 ms each, which
// a few small functions do not pay back: 64 batches of a 200-function program
// took 43 ms of a check, one batch 24 ms. A batch checks at least this many
// nodes (item costs), a few ms of work.
const min_scoped_check_batch_cost = 2048
// Keep one scheduled chunk per scoped worker. Finer arena batches within each
// chunk release transient checker allocations without retaining extra shards.
// (Re-verified 2026-08: oversubscribe=2 costs ~3-5ms here — the extra per-chunk
// fork/promote overhead outweighs the straggler absorption.)
const check_chunk_oversubscribe = 1
// Self-host checking keeps one accumulator per worker, but feeds each one
// several smaller chunks dynamically so an underestimated function does not
// leave the rest of the pool idle at the end of the stage.
const dynamic_check_chunks_per_job = 8
// The caller also runs the top-level signature pass while workers check bodies.
// Give its body bucket one fifth less work so it does not become the pool tail.
const check_master_bias_pct = i64(-20)

struct CheckWorkItem {
	fn_idx   int
	range_lo int // first node id owned by this fn (fn subtree = [range_lo, fn_idx])
	file     string
	module   string
	cost     int
	rank     i64
}

struct InterfaceImplSliceArgs {
	checker     voidptr
	iface_names voidptr // &[]u32
	// The implementers a slice found for an interface, by
	// `interface * n_slices + slice`; the job after the last slice fills, by
	// interface, those among the candidates that depend on the interface.
	results  voidptr // &[][]u32
	slice    int
	n_slices int
	scoped   bool
	// The master's method-receiver index (see memo_index_method_receivers) and
	// sorted base candidates, shared read-only by every job's memo.
	shared_memo voidptr
	// This job's slice of the shared memo's sorted base candidates and of the
	// sorted candidates of the builtin `IError` (ierror_impl_candidates). The
	// master cuts them before the pool starts: slicing an array marks its buffer,
	// which the jobs must not do to a buffer they share.
	base_candidates   []u32
	ierror_candidates []u32
mut:
	scope voidptr
}

// interface_impl_slice_thread tests one slice of the candidate types against
// every interface. A type is looked up by the same receivers whatever the
// interface (memo_receiver_method_lookup), and working that out is most of a
// test: a job that owns a range of types does it once per type, where a job
// that owned a set of interfaces did it again for every type of the program.
// Equal slices also leave no single long task, as the `IError` scan was.
fn interface_impl_slice_thread(arg voidptr) voidptr {
	mut a := unsafe { &InterfaceImplSliceArgs(arg) }
	if a.scoped {
		// A forked checker only writes its private caches, so the whole index
		// scratch can live in a disposable arena; the master publishes copies of
		// the names before releasing it.
		a.scope = check_worker_scope_begin(true)
	}
	tc := unsafe { &TypeChecker(a.checker) }
	// Declarations and context stay fixed while this job runs. Match the serial
	// preparation path: reuse receiver and candidate queries across interfaces,
	// with one private memo per checker.
	shared_memo := unsafe { &InterfaceImplMemo(a.shared_memo) }
	opened := tc.begin_interface_impl_queries_sharing(shared_memo)
	defer { tc.end_interface_impl_queries(opened) }
	iface_names := unsafe { *(&[]u32(a.iface_names)) }
	mut results := unsafe { &[][]u32(a.results) }
	if a.slice == a.n_slices {
		for i, iface_name in iface_names {
			if is_builtin_ierror_name(iface_name) {
				continue
			}
			extra_set := tc.memo_interface_impl_extra_candidates(iface_name)
			if extra_set.len == 0 {
				continue
			}
			mut extras := extra_set.keys()
			extras.sort_with_compare(compare_interface_impl_spelling_ids)
			unsafe {
				results[iface_names.len * a.n_slices + i] = tc.interface_impls_among(iface_name, extras)
			}
		}
	} else {
		for i, iface_name in iface_names {
			impls := if is_builtin_ierror_name(iface_name) {
				tc.ierror_impls_among(a.ierror_candidates)
			} else {
				tc.interface_impls_among(iface_name, a.base_candidates)
			}
			unsafe {
				results[i * a.n_slices + a.slice] = impls
			}
		}
	}
	if a.scoped {
		check_worker_scope_leave(a.scope)
	}
	return unsafe { nil }
}

fn (mut tc TypeChecker) prepare_interface_impl_indexes_parallel(iface_names []u32) bool {
	pool := checker_worker_pool(tc.a)
	if iface_names.len < 8 || isnil(pool) {
		return false
	}
	// One job per slice and one for the candidates that depend on the
	// interface: as many jobs as the pool and the caller run side by side.
	n_slices := pool.size()
	if n_slices < 1 {
		return false
	}
	mut step_sw := time.new_stopwatch()
	tc.install_type_cache_overlay()
	tc.timing_step(mut step_sw, '  if overlay')
	// The last checker tests the candidates that depend on the interface.
	mut checkers := []&TypeChecker{cap: n_slices + 1}
	checkers << tc
	for _ in 0 .. n_slices {
		checkers << tc.fork_for_parallel_transform(tc.a)
	}
	// The method-receiver index reads only the declared signatures, which every
	// fork shares: index them once here instead of once per job. The same goes
	// for the sorted candidates that every interface tests.
	tc.timing_step(mut step_sw, '  if forks')
	// A lane may have indexed the receivers beside the end of collection.
	mut shared_memo := tc.valid_collected_interface_memo()
	if isnil(shared_memo) {
		shared_memo = &InterfaceImplMemo{}
		tc.memo_index_method_receivers(mut shared_memo)
	}
	tc.timing_step(mut step_sw, '  if receivers')
	// A caller's own memo stays as it is: the candidates go to the shared one.
	caller_memo := tc.interface_impl_memo
	tc.interface_impl_memo = shared_memo
	tc.memo_interface_impl_base_candidates()
	tc.interface_impl_memo = caller_memo
	ierror_candidates := tc.ierror_impl_candidates()
	mut results := [][]u32{len: iface_names.len * (n_slices + 1)}
	mut args := []InterfaceImplSliceArgs{cap: n_slices + 1}
	mut tasks := []workers.Task{cap: n_slices + 1}
	base_candidates := shared_memo.base_candidates
	for job in 0 .. n_slices + 1 {
		// The job after the last slice takes no slice of the shared candidates.
		slice := if job < n_slices { job } else { 0 }
		slice_end := if job < n_slices { job + 1 } else { 0 }
		args << InterfaceImplSliceArgs{
			checker:           voidptr(checkers[job])
			iface_names:       unsafe { voidptr(&iface_names) }
			results:           unsafe { voidptr(&results) }
			slice:             job
			n_slices:          n_slices
			// Job 0 runs on the master checker, whose overlay is folded back
			// into the shared cache below; only forks may use scratch arenas.
			scoped:            job > 0
			shared_memo:       voidptr(shared_memo)
			base_candidates:   base_candidates[base_candidates.len * slice / n_slices..base_candidates.len * slice_end / n_slices]
			ierror_candidates: ierror_candidates[ierror_candidates.len * slice / n_slices..ierror_candidates.len * slice_end / n_slices]
		}
		tasks << workers.Task{
			run:        interface_impl_slice_thread
			arg:        unsafe { voidptr(&args[job]) }
			force_sync: job == 0
		}
	}
	tc.timing_step(mut step_sw, '  if setup')
	pool.run(tasks)
	tc.timing_step(mut step_sw, '  if pool')
	tc.restore_type_cache_base()
	for i, iface_name in iface_names {
		// The slices are consecutive ranges of the sorted candidates, so their
		// implementers follow each other in spelling order. Worker lists are
		// backed by disposable worker arenas: this is the parent-owned copy.
		mut names := []u32{}
		for slice in 0 .. n_slices {
			names << results[i * n_slices + slice]
		}
		names = merge_interface_impls(names, results[iface_names.len * n_slices + i])
		tc.interface_impl_indexes[iface_name] = &InterfaceImplIndex{
			names: flat.TypeTextList{ ids: names }
			ids:   stable_interface_type_ids(names)
		}
	}
	for arg in args {
		if arg.scope != unsafe { nil } {
			check_worker_scope_free(arg.scope)
		}
	}
	return true
}

struct InterfaceReceiverMemoArgs {
	tc voidptr
	a  &flat.FlatAst = unsafe { nil }
mut:
	memo  &InterfaceImplMemo = unsafe { nil }
	scope voidptr
}

fn interface_receiver_memo_thread(arg voidptr) voidptr {
	mut a := unsafe { &InterfaceReceiverMemoArgs(arg) }
	tc := unsafe { &TypeChecker(a.tc) }
	mut sw := time.new_stopwatch()
	// The index only serves the interface indexes, which release its arena
	// (release_collected_interface_memo).
	a.scope = check_worker_scope_begin(tc.scope_parallel_check_workers)
	mut memo := a.memo
	tc.memo_index_method_receiver_keys(mut memo)
	memo.method_keys_ready = true
	check_worker_scope_leave(a.scope)
	tc.timing_step(mut sw, '  rs iface memo')
	return unsafe { nil }
}

fn collect_resolution_tail_thread(arg voidptr) voidptr {
	a := unsafe { &InterfaceReceiverMemoArgs(arg) }
	mut tc := unsafe { &TypeChecker(a.tc) }
	tc.collect_resolution_tail(a.a)
	return unsafe { nil }
}

// collect_resolution_tail_beside_interface_memo is collect_resolution_tail
// with a pool lane that meanwhile builds the method receiver index of the
// interface indexes (memo_index_method_receivers), which
// prepare_interface_query_indexes built on the collecting thread right after
// collection. It returns false, and does nothing, when it does not apply.
//
// The lane reads the keys of fn_param_types, fn_ret_types and
// receiver_method_suffix_index and writes its own index. Only the function
// registrations of pass 2 and of the transformer write those tables: the
// resolution tail reads them (an ownership build registers function literals
// while it resolves, so it keeps the index where it was). The index is used
// only if the tables still have the sizes they had when it was built.
fn (mut tc TypeChecker) collect_resolution_tail_beside_interface_memo(a &flat.FlatAst) bool {
	$if ownership ? {
		return false
	}
	pool := checker_worker_pool(a)
	if !tc.building_v_fast || isnil(pool) || pool.size() < 2 || tc.interface_names.len < 8
		|| os.getenv('V3_NO_PAR_IFACE_MEMO') != '' {
		return false
	}
	tc.release_collected_interface_memo()
	mut memo := &InterfaceImplMemo{}
	tc.memo_index_required_methods(mut memo)
	mut args := InterfaceReceiverMemoArgs{
		tc:   voidptr(tc)
		a:    a
		memo: memo
	}
	tasks := [
		workers.Task{
			run: interface_receiver_memo_thread
			arg: unsafe { voidptr(&args) }
		},
		workers.Task{
			run:        collect_resolution_tail_thread
			arg:        unsafe { voidptr(&args) }
			force_sync: true
		},
	]
	pool.run(tasks)
	tc.collected_interface_memo = memo
	tc.collected_interface_memo_scope = args.scope
	tc.collected_interface_memo_keys = [tc.fn_param_types.len, tc.fn_ret_types.len,
		tc.receiver_method_suffix_index.len]!
	return true
}

// valid_collected_interface_memo returns the method receiver index that a
// lane built beside the end of collection, or nil when there is none or a
// table it indexed has changed since.
fn (tc &TypeChecker) valid_collected_interface_memo() &InterfaceImplMemo {
	if isnil(tc.collected_interface_memo)
		|| tc.collected_interface_memo_keys[0] != tc.fn_param_types.len
		|| tc.collected_interface_memo_keys[1] != tc.fn_ret_types.len
		|| tc.collected_interface_memo_keys[2] != tc.receiver_method_suffix_index.len {
		return unsafe { nil }
	}
	return tc.collected_interface_memo
}

// release_collected_interface_memo drops that index and its arena, once the
// interface indexes are built.
fn (mut tc TypeChecker) release_collected_interface_memo() {
	tc.collected_interface_memo = unsafe { nil }
	if tc.collected_interface_memo_scope != unsafe { nil } {
		check_worker_scope_free(tc.collected_interface_memo_scope)
		tc.collected_interface_memo_scope = unsafe { nil }
	}
}

struct UnusedFnVarCandidate {
	name    string
	lhs_id  flat.NodeId
	rhs_id  flat.NodeId
	loop_id flat.NodeId = flat.empty_node
}

struct CollectIndexPrepArgs {
	tc    voidptr
	a     &flat.FlatAst
	kind  u8 // 0 = parent edges, 1 = threads condition, 2..4 = caches
	n     int
	start int
	end   int
mut:
	parent_chunk DirectParentChunk
}

struct CollectDeclarationIndexArgs {
	tc   voidptr
	a    &flat.FlatAst
	kind u8 // 0 = generic params, 1 = type declarations, 2 = parameter mutability, 3 = visibility, 4 = function short names, 5 = file declarations, 6 = recursive str names, 7 = static keys, 8 = signature table reserves
	// The files' modules as they were before pass 1 (see build_fn_name_index_parts).
	file_modules map[string]string
}

fn collect_index_prep_thread(arg voidptr) voidptr {
	mut a := unsafe { &CollectIndexPrepArgs(arg) }
	mut tc := unsafe { &TypeChecker(a.tc) }
	mut sw := time.new_stopwatch()
	defer {
		tc.timing_step(mut sw, '  idx task ${a.kind}')
	}
	match a.kind {
		0 {
			tc.init_direct_parent_range(a.start, a.end)
			a.parent_chunk = tc.fill_direct_parent_edges_range(a.a, a.start, a.end)
		}
		1 {
			scope := check_worker_scope_begin(true)
			tc.prepare_threads_condition()
			check_worker_scope_leave(scope)
			check_worker_scope_free(scope)
		}
		else {
			tc.reset_node_cache_group(a.n, int(a.kind) - 2)
		}
	}
	return unsafe { nil }
}

fn collect_declaration_index_thread(arg voidptr) voidptr {
	a := unsafe { &CollectDeclarationIndexArgs(arg) }
	mut tc := unsafe { &TypeChecker(a.tc) }
	mut sw := time.new_stopwatch()
	defer {
		tc.timing_step(mut sw, '  decl task ${a.kind}')
	}
	match a.kind {
		0 { tc.build_enclosing_generic_param_index(a.a) }
		1 { tc.build_type_declaration_index(a.a) }
		2 { tc.build_declaration_param_mutability_index(a.a) }
		3 { tc.collect_declaration_visibility() }
		4 { tc.build_fn_name_index_parts(a.a, fn_name_index_short, a.file_modules) }
		5 { tc.build_file_declaration_indexes(a.a) }
		6 { tc.build_fn_name_index_parts(a.a, fn_name_index_recursive_str, a.file_modules) }
		7 { tc.build_fn_name_index_parts(a.a, fn_name_index_static, a.file_modules) }
		else { tc.reserve_collect_signature_maps() }
	}
	return unsafe { nil }
}

// prepare_collect_index_parallel overlaps independent index tasks. Each cache
// group owns its arrays, and all allocations survive in persistent arenas.
fn (mut tc TypeChecker) prepare_collect_index_parallel(a &flat.FlatAst) bool {
	pool := checker_worker_pool(a)
	if !tc.building_v_fast || os.getenv('V3_NO_PAR_CHECK_INDEX_PREP') != '' || isnil(pool)
		|| pool.size() < 2 || a.nodes.len < 65536 {
		return false
	}
	// The cache groups below reset the node-indexed arrays on pool lanes; the
	// sparse fn-value store is cleared here, on the collecting thread.
	tc.reset_sparse_fn_values()
	// Each parent lane initializes its own node range of the index arrays.
	tc.init_direct_parent_index_arrays(a, false)
	parent_jobs := int_min(16, pool.size() + 1)
	mut args := []CollectIndexPrepArgs{cap: parent_jobs + 4}
	mut start := 0
	for job in 0 .. parent_jobs {
		mut end := if job == parent_jobs - 1 {
			a.nodes.len
		} else {
			a.nodes.len * (job + 1) / parent_jobs
		}
		if end < start {
			continue
		}
		// Finish a declaration so the next lane starts with a zero function cost.
		for end < a.nodes.len {
			kind := a.nodes[end].kind
			end++
			if kind in [.file, .module_decl, .struct_decl, .type_decl, .interface_decl, .enum_decl,
				.import_decl, .const_decl, .global_decl, .fn_decl, .c_fn_decl] {
				break
			}
		}
		args << CollectIndexPrepArgs{ tc: voidptr(tc), a: a, kind: 0, start: start, end: end }
		start = end
	}
	// The collecting thread takes the last parent range: the cache groups are
	// bound by page faults and would keep it busy after every lane is done.
	sync_task := args.len - 1
	for kind in [u8(1), 2, 3] {
		args << CollectIndexPrepArgs{ tc: voidptr(tc), a: a, kind: kind, n: a.nodes.len }
	}
	mut tasks := []workers.Task{cap: args.len + pool.size() + 1}
	for i in 0 .. args.len {
		tasks << workers.Task{
			run:        collect_index_prep_thread
			arg:        unsafe { voidptr(&args[i]) }
			force_sync: i == sync_task
		}
	}
	// Scanning the source texts for import lines reads nothing of the checker,
	// so it shares this batch instead of a later one with idle lanes; pass 1
	// picks the results up (index_module_import_lines_of_new_files).
	mut import_scan_args := ImportLineScanArgs{}
	if !tc.valid_diagnostic_fast {
		tc.import_line_prescans = new_import_line_prescans(a)
		if tc.import_line_prescans.len > 1 {
			queue := chan int{cap: tc.import_line_prescans.len}
			// The longest texts first, so that none of them starts last and
			// then decides when the batch ends.
			for tier in 0 .. 3 {
				for i, scan in tc.import_line_prescans {
					scan_tier := if scan.source.len >= 512 * 1024 {
						0
					} else if scan.source.len >= 96 * 1024 {
						1
					} else {
						2
					}
					if scan_tier == tier {
						queue <- i
					}
				}
			}
			queue.close()
			import_scan_args = ImportLineScanArgs{
				scans: unsafe { voidptr(&tc.import_line_prescans) }
				queue: queue
			}
			for _ in 0 .. int_min(pool.size(), tc.import_line_prescans.len) {
				tasks << workers.Task{
					run: import_line_scan_thread
					arg: unsafe { voidptr(&import_scan_args) }
				}
			}
		} else {
			tc.import_line_prescans = []ImportLineScan{}
		}
	}
	pool.run(tasks)
	for arg in args {
		if arg.kind == 0 {
			tc.merge_direct_parent_chunk(arg.parent_chunk)
			// The parent walk already found these nodes; avoid streaming the whole
			// AST again just to collect declaration attributes and builder bindings.
			for idx in arg.parent_chunk.metadata_node_ids {
				tc.collect_direct_parent_node_metadata(a, idx, a.node(flat.NodeId(idx)))
			}
		}
	}
	tc.preflight_index_nodes_len = a.nodes.len
	tc.direct_parent_index_trusted = true
	return true
}

// prepare_collect_declaration_indexes_parallel builds independent
// read-only-AST declaration indexes on separate persistent lanes.
fn (mut tc TypeChecker) prepare_collect_declaration_indexes_parallel(a &flat.FlatAst, late_indexes_elsewhere bool) bool {
	if !tc.collect_declaration_indexes_in_parallel(a) {
		return false
	}
	pool := checker_worker_pool(a)
	// Each index task owns its maps. The caller's task, the last one, reserves
	// the tables of the collection passes meanwhile, which no index task uses.
	mut args := []CollectDeclarationIndexArgs{cap: collect_declaration_index_tasks}
	for kind in 0 .. collect_declaration_index_tasks {
		if late_indexes_elsewhere && u8(kind) in collect_late_declaration_index_tasks {
			continue
		}
		args << CollectDeclarationIndexArgs{
			tc:           voidptr(tc)
			a:            a
			kind:         u8(kind)
			file_modules: tc.file_modules
		}
	}
	mut tasks := []workers.Task{cap: args.len}
	for i in 0 .. args.len {
		tasks << workers.Task{
			run:        collect_declaration_index_thread
			arg:        unsafe { voidptr(&args[i]) }
			force_sync: i == args.len - 1
		}
	}
	pool.run(tasks)
	return true
}

// collect_declaration_indexes_in_parallel reports whether collection builds
// the declaration indexes on pool lanes (prepare_collect_declaration_indexes_parallel).
fn (tc &TypeChecker) collect_declaration_indexes_in_parallel(a &flat.FlatAst) bool {
	pool := checker_worker_pool(a)
	return tc.building_v_fast && tc.scope_parallel_check_workers
		&& os.getenv('V3_NO_PAR_CHECK_DECL_INDEXES') == '' && !isnil(pool) && pool.size() >= 2
		&& tc.top_level_idx.len >= 2048
}

// collect_declaration_index_tasks is the number of independent tasks
// collect_declaration_index_thread dispatches on.
const collect_declaration_index_tasks = 9

// collect_late_declaration_index_tasks are the index tasks whose tables
// nothing reads or writes before pass 2 prepares the function declarations:
// the parameter mutability of the declarations and the three function name
// indexes. They read the AST and the top-level index alone.
const collect_late_declaration_index_tasks = [u8(2), 4, 6, 7]

struct CollectPass1StageArgs {
	tc voidptr
	a  &flat.FlatAst
}

fn collect_pass1_stage_thread(arg voidptr) voidptr {
	a := unsafe { &CollectPass1StageArgs(arg) }
	mut tc := unsafe { &TypeChecker(a.tc) }
	tc.collect_pass1_stage(a.a, true)
	return unsafe { nil }
}

// collect_pass1_stage_beside_late_indexes is collect_pass1_stage with the
// late declaration indexes built on pool lanes meanwhile, which were the
// slowest lanes of the batch that pass 1 waited for. It returns false, and
// does nothing, when the indexes are not built on lanes at all.
//
// The lanes read the AST, the top-level index and a copy of file_modules
// taken before pass 1, which adds the files' modules to the table itself;
// each fills tables of its own, which pass 1 and its checks neither read nor
// write. They are joined before pass 2 prepares the declarations.
fn (mut tc TypeChecker) collect_pass1_stage_beside_late_indexes(a &flat.FlatAst) bool {
	if !tc.collect_declaration_indexes_in_parallel(a)
		|| os.getenv('V3_NO_LATE_CHECK_DECL_INDEXES') != '' {
		return false
	}
	pool := checker_worker_pool(a)
	file_modules := tc.file_modules.clone()
	mut args := []CollectDeclarationIndexArgs{cap: collect_late_declaration_index_tasks.len}
	for kind in collect_late_declaration_index_tasks {
		args << CollectDeclarationIndexArgs{
			tc:           voidptr(tc)
			a:            a
			kind:         kind
			file_modules: file_modules
		}
	}
	stage := CollectPass1StageArgs{
		tc: voidptr(tc)
		a:  a
	}
	mut tasks := []workers.Task{cap: args.len + 1}
	for i in 0 .. args.len {
		tasks << workers.Task{
			run: collect_declaration_index_thread
			arg: unsafe { voidptr(&args[i]) }
		}
	}
	tasks << workers.Task{
		run:        collect_pass1_stage_thread
		arg:        unsafe { voidptr(&stage) }
		force_sync: true
	}
	pool.run(tasks)
	return true
}

// Pass2FnPrep carries the parse-heavy portion of one fn_decl's pass-2
// collection (type parsing, param iteration, veb adjustments), computed on the
// worker pool so the serial pass only replays the order-sensitive table
// registrations.
struct Pass2FnPrep {
mut:
	prepared            bool
	ret_type            Type = builtin_void_type
	ptypes              []Type
	param_type_ids      []u32
	shared_params       []bool
	is_variadic         bool
	is_c_variadic       bool
	has_mut_receiver    bool
	has_forwardable_ctx bool
	// The names pass 2 registers the function under, when names_ready.
	names_ready         bool
	qname               string
	lowered_qname       string
	lowered_source_name string
	// The arena of the lane that computed it, alive until pass 2 has copied
	// what it keeps (see promote_pass2_fn_prep); nil when there is none.
	scope voidptr
	// The lists are a private copy in the collecting thread's arena, which
	// pass 2 can keep as they are.
	owned_lists bool
	// Which types refer to the lane's arena and need a copy: bit 0 is the
	// return type, bit i + 1 parameter i (see pass2_fn_prep_promote_mask).
	promote_mask u64
	// For a struct declaration, when fields_ready: bit i is set if child i is
	// a field whose type has no C ABI function-pointer encoding and needs no
	// type parsed to tell (see c_abi_fn_ptr_type_trivially_none).
	fields_ready      bool
	field_no_c_abi_fn u64
}

// compute_pass2_fn_prep performs the context-dependent but table-write-free
// part of pass 2 for one function declaration. Callers must have cur_file /
// cur_module positioned exactly as the serial pass-2 walk would.
fn (mut tc TypeChecker) compute_pass2_fn_prep(node flat.Node) Pass2FnPrep {
	is_open_generic := node.generic_params().len > 0 || node.value.contains('[')
	ret_type := if is_open_generic {
		tc.parse_scope_param_type(node.typ)
	} else {
		tc.parse_resolution_type(node.typ)
	}
	mut ptypes := []Type{}
	mut param_type_ids := []u32{}
	mut shared_params := []bool{}
	mut is_variadic := false
	mut is_c_variadic := false
	mut has_mut_receiver := false
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind != .param {
			if tc.prefix_param_scan {
				break
			}
			continue
		}
		if ptypes.len == 0 && node.value.contains('.') && child.is_mut
			&& !param_source_type_is_shared(child.typ) {
			has_mut_receiver = true
		}
		param_type_source_id := child.typ
		if flat.source_type_shape(param_type_source_id).has(.variadic) {
			is_variadic = true
			if param_type_source_id == parallel_source_type_c_variadic {
				is_c_variadic = true
			}
		}
		parsed_param_type := if is_open_generic {
			tc.parse_scope_param_type(param_type_source_id)
		} else {
			tc.parse_resolution_type(param_type_source_id)
		}
		ptypes << if child.is_mut {
			mut_param_semantic_type(parsed_param_type)
		} else {
			parsed_param_type
		}
		param_type_ids << param_type_source_id
		shared_params << param_source_type_is_shared(child.typ)
	}
	has_forwardable_ctx := tc.fn_needs_implicit_veb_ctx(node)
	ptypes = tc.fn_param_types_with_implicit_veb_ctx(node, ptypes)
	shared_params = tc.fn_shared_params_with_implicit_veb_ctx(node, shared_params)
	return Pass2FnPrep{
		prepared:            true
		ret_type:            ret_type
		ptypes:              ptypes
		param_type_ids:      param_type_ids
		shared_params:       shared_params
		is_variadic:         is_variadic
		is_c_variadic:       is_c_variadic
		has_mut_receiver:    has_mut_receiver
		has_forwardable_ctx: has_forwardable_ctx
	}
}

// collect_pass2_fn_range fills preps for every fn_decl whose top_level_idx
// position lies in [start, end), tracking file/module context exactly like the
// serial pass-2 walk — but without enter_file/enter_module, whose
// file_modules bindings were all established in pass 1 (re-binding here would
// race the shared map across shards for no state change).
fn (mut tc TypeChecker) collect_pass2_fn_range(start int, end int, mut preps []Pass2FnPrep) {
	for pi in start .. end {
		tl_idx := tc.top_level_idx[pi]
		node := tc.a.nodes[tl_idx]
		match node.kind {
			.file {
				tc.cur_file = node.value
				tc.cur_module = tc.file_modules[node.value] or { '' }
			}
			.module_decl {
				tc.cur_module = node.value
			}
			.fn_decl {
				mut prep := tc.compute_pass2_fn_prep(node)
				// cached_c_name stores exactly naming.c_name; pass 2 only records it.
				prep.qname = tc.qualify_fn_name(node.value)
				prep.lowered_qname = naming.c_name(prep.qname)
				prep.lowered_source_name = if node.value == prep.qname {
					prep.lowered_qname
				} else {
					naming.c_name(node.value)
				}
				prep.names_ready = true
				preps[pi] = prep
			}
			.struct_decl {
				preps[pi].field_no_c_abi_fn = tc.warm_pass2_struct_decl(node)
				preps[pi].fields_ready = true
			}
			.const_decl, .c_fn_decl, .interface_decl, .global_decl {
				tc.warm_pass2_decl(node)
			}
			else {}
		}
	}
}

// warm_pass2_struct_decl parses the field types of a struct declaration on a
// lane's fork, as pass 2 will on the collecting thread. The types themselves
// are dropped: pass 2 keeps parsing them into the master's own cache, in
// declaration order. What stays are the process-wide spelling and syntax
// tables this fills, which pass 2 then finds warm, and the returned mask of
// fields that c_abi_fn_ptr_type_trivially_none holds for.
fn (mut tc TypeChecker) warm_pass2_struct_decl(node flat.Node) u64 {
	mut no_c_abi_fn := u64(0)
	generic := node.generic_params().len > 0
	old_generic_params := tc.fn_context.generic_params
	tc.fn_context.generic_params = generic_param_ids(node.generic_params())
	for i in 0 .. node.children_count {
		f := tc.a.child_node(&node, i)
		if f.kind != .field_decl {
			continue
		}
		field_typ_id := if f.typ != 0 { f.typ } else { f.source_value_id() }
		if generic {
			tc.parse_scope_param_type(field_typ_id)
		} else {
			tc.parse_type(field_typ_id)
		}
		if i < 64 {
			mut seen := map[u32]bool{}
			if tc.c_abi_fn_ptr_type_trivially_none(trimmed_source_type_id(field_typ_id), mut
				seen)
			{
				no_c_abi_fn |= u64(1) << i
			}
		}
	}
	tc.fn_context.generic_params = old_generic_params
	tc.qualify_decl_name_id(node.source_value_id())
	return no_c_abi_fn
}

// c_abi_fn_ptr_type_trivially_none reports whether
// c_abi_fn_ptr_type_for_type_text_inner(typ_id) is none on a path that parses
// no type: neither `typ_id` nor an alias target it reaches is a function type
// or an alias with a recorded C ABI encoding. It reads the alias tables of
// pass 1 only, which pass 2 does not change.
fn (tc &TypeChecker) c_abi_fn_ptr_type_trivially_none(typ_id u32, mut seen map[u32]bool) bool {
	if typ_id == 0 || seen[typ_id] {
		return true
	}
	seen[typ_id] = true
	shape := flat.source_type_shape(trimmed_source_type_id(typ_id))
	if shape.has(.function_compact) || shape.has(.function_spaced) {
		return false
	}
	for name_id in [tc.qualify_type_name(typ_id), typ_id] {
		if name_id == 0 {
			continue
		}
		if name_id in tc.type_alias_c_abi_fns {
			return false
		}
		if target_source_id := tc.type_aliases.type_id(name_id) {
			if !tc.c_abi_fn_ptr_type_trivially_none(target_source_id, mut seen) {
				return false
			}
		}
	}
	return true
}

// warm_pass2_decl resolves the names and types of a constant, C function,
// interface or global declaration on a lane's fork and drops the results, for
// the process-wide spelling and syntax tables alone (see warm_pass2_struct_decl).
fn (mut tc TypeChecker) warm_pass2_decl(node flat.Node) {
	match node.kind {
		.const_decl {
			for i in 0 .. node.children_count {
				f := tc.a.child_node(&node, i)
				if f.kind != .const_field {
					continue
				}
				tc.qualify_name(f.value)
				if f.children_count == 0 && f.typ != 0 {
					tc.parse_type(f.typ)
				}
			}
		}
		.c_fn_decl {
			tc.parse_type(node.typ)
			for i in 0 .. node.children_count {
				child := tc.a.child_node(&node, i)
				if child.kind == .param {
					tc.parse_type(child.typ)
				}
			}
		}
		.interface_decl {
			tc.qualify_decl_name_id(node.source_value_id())
			if node.generic_params().len > 0 {
				return
			}
			for i in 0 .. node.children_count {
				f := tc.a.child_node(&node, i)
				if f.kind != .interface_field || f.typ == 0 {
					continue
				}
				tc.parse_type(f.typ)
				if f.op != .dot {
					continue
				}
				for j in 0 .. f.children_count {
					child := tc.a.child_node(f, j)
					if child.kind == .param {
						tc.parse_type(child.typ)
					}
				}
			}
		}
		.global_decl {
			for i in 0 .. node.children_count {
				f := tc.a.child_node(&node, i)
				if f.value.len == 0 {
					continue
				}
				tc.parse_type(f.typ)
				if !f.value.starts_with('C.') {
					tc.qualify_name(f.value)
				}
			}
		}
		else {}
	}
}

// collect_pass2_fn_preps_parallel precomputes every fn_decl's pass-2 parse
// work over the worker pool. Returns an empty array when the pool cannot be
// used, in which case pass 2 computes inline as before. Worker forks own
// private type caches and interners ("TypeIds stay local"), so the produced
// Type values are plain data and the master's interner keeps its own
// deterministic id order.
fn (mut tc TypeChecker) collect_pass2_fn_preps_parallel() ([]Pass2FnPrep, []voidptr) {
	n := tc.top_level_idx.len
	pool := checker_worker_pool(tc.a)
	if isnil(pool) || pool.size() == 0 || n < 2048
		|| os.getenv('V3_NO_PAR_PASS2') != '' {
		return []Pass2FnPrep{}, []voidptr{}
	}
	mut n_jobs := pool.size() + 1
	if n_jobs > 10 {
		n_jobs = 10
	}
	mut preps := []Pass2FnPrep{len: n}
	// One cheap serial walk captures the (file, module) context active at
	// each shard boundary.
	mut ctx_files := []string{len: n_jobs}
	mut ctx_modules := []string{len: n_jobs}
	mut cur_file := ''
	mut cur_module := ''
	mut bi := 0
	for pi in 0 .. n {
		for bi < n_jobs && pi == n * bi / n_jobs {
			ctx_files[bi] = cur_file
			ctx_modules[bi] = cur_module
			bi++
		}
		node := tc.a.nodes[tc.top_level_idx[pi]]
		if node.kind == .file {
			cur_file = node.value
			cur_module = tc.file_modules[node.value] or { '' }
		} else if node.kind == .module_decl {
			cur_module = node.value
		}
	}
	for bi < n_jobs {
		ctx_files[bi] = cur_file
		ctx_modules[bi] = cur_module
		bi++
	}
	mut args := []Pass2PrepArgs{cap: n_jobs}
	for ji in 0 .. n_jobs {
		args << Pass2PrepArgs{
			tc:          voidptr(tc)
			start:       n * ji / n_jobs
			end:         n * (ji + 1) / n_jobs
			file:        ctx_files[ji]
			module_name: ctx_modules[ji]
			preps:       unsafe { voidptr(&preps) }
			promote:     tc.pass2_lanes_promote()
		}
	}
	mut tasks := []workers.Task{cap: n_jobs}
	for ji in 0 .. n_jobs {
		tasks << workers.Task{
			run:        pass2_fn_prep_thread
			arg:        unsafe { voidptr(&args[ji]) }
			force_sync: ji == 0
		}
	}
	pool.run(tasks)
	mut scopes := []voidptr{cap: n_jobs}
	for arg in args {
		if arg.scope != unsafe { nil } {
			scopes << arg.scope
		}
	}
	return preps, scopes
}

// pass2_lanes_promote reports whether a preparation lane of pass 2 copies its
// results into its own thread's arena (see pass2_fn_prep_thread), which a
// compiler build keeps until it exits.
fn (tc &TypeChecker) pass2_lanes_promote() bool {
	return tc.building_v_fast && tc.scope_parallel_check_workers
		&& os.getenv('V3_NO_PAR_PASS2_PROMOTE') == ''
}

// finish_pass2_ancillary_registrations replays independent signature tables on
// separate pool lanes. Each lane preserves source order within its own map, so
// duplicate declarations retain the serial checker's last-write semantics.
// The collecting thread collects the deprecated symbols meanwhile, which
// collection does right after pass 2: that walk reads the AST and fills the
// deprecation and unsafe-function tables, none of which a lane touches, and
// reads none of the tables the lanes fill.
fn (mut tc TypeChecker) finish_pass2_ancillary_registrations(preps []Pass2FnPrep) {
	if tc.fn_ancillary_registrations.len == 0 {
		if !tc.pass2_streamed {
			tc.collect_deprecated_symbols()
		}
		return
	}
	tc.disable_call_flag_bloom()
	pool := checker_worker_pool(tc.a)
	mut replayed := tc.pass2_streamed
	for group in 0 .. pass2_ancillary_groups {
		list := pass2_group_list(group)
		if list >= 0 && tc.pass2_replayed[group] < tc.pass2_list_len(list) {
			replayed = false
		}
	}
	if replayed {
		// Lanes that followed pass 2 left nothing to do.
	} else if isnil(pool) || pool.size() < 2 {
		for group in 0 .. pass2_ancillary_groups {
			tc.apply_pass2_ancillary_group(group, preps)
		}
		if !tc.pass2_streamed {
			tc.collect_deprecated_symbols()
		}
	} else {
		mut args := []Pass2AncillaryArgs{cap: pass2_ancillary_groups + 1}
		mut tasks := []workers.Task{cap: pass2_ancillary_groups + 1}
		for group in 0 .. pass2_ancillary_groups + 1 {
			args << Pass2AncillaryArgs{
				tc:    voidptr(tc)
				group: group
				preps: preps
			}
		}
		for group in 0 .. pass2_ancillary_groups + 1 {
			tasks << workers.Task{
				run:        pass2_ancillary_thread
				arg:        unsafe { voidptr(&args[group]) }
				force_sync: group == pass2_ancillary_groups
			}
		}
		pool.run(tasks)
	}
	// The tables hold their own copies: give the pages of the replayed lists back.
	unsafe {
		tc.fn_ancillary_registrations.free()
		tc.fn_c_variadic_registrations.free()
		tc.fn_mut_receiver_registrations.free()
		tc.fn_ret_text_registrations.free()
		tc.visible_mutation_registrations.free()
	}
	tc.fn_ancillary_registrations = []FnAncillaryRegistration{}
	tc.fn_c_variadic_registrations = []FnNamePairRegistration{}
	tc.fn_mut_receiver_registrations = []FnNamePairRegistration{}
	tc.fn_ret_text_registrations = []FnTextRegistration{}
	tc.visible_mutation_registrations = []VisibleMutationRegistration{}
}

fn (mut tc TypeChecker) apply_pass2_ancillary_group(group int, preps []Pass2FnPrep) {
	if (group == 6 || group == 10) && tc.pass2_streamed {
		// Lanes beside pass 2 took the names from the preparations.
		return
	}
	if group == 6 {
		if tc.defer_fn_names {
			if !isnil(tc.visible_mutation_cache) {
				mut cache := tc.visible_mutation_cache
				tc.pass2_visible_mutations_from_preps(preps, mut cache)
			}
		} else {
			if !isnil(tc.visible_mutation_cache) {
				// A declaration registers up to four spellings; size the lane's map
				// once, so that it never grows and leaves no outgrown table behind.
				mut cache := tc.visible_mutation_cache
				cache.global_decls.reserve(u32(cache.global_decls.len +
					tc.visible_mutation_registrations.len * 4))
			}
			for registration in tc.visible_mutation_registrations {
				tc.register_visible_mutation_fn_decl_keys(registration.idx, registration.module_name,
					registration.qname, registration.source_name, registration.c_qname,
					registration.c_source_name)
			}
		}
		return
	}
	if group == 10 {
		if tc.defer_fn_names && !isnil(tc.type_cache) {
			mut names := tc.pass2_c_names_from_preps(preps)
			// The names that pass 2 lowered itself.
			for name, c_name in tc.type_cache.c_name_entries {
				names[name] = c_name
			}
			tc.type_cache.c_name_entries = names.move()
		}
		return
	}
	list := pass2_group_list(group)
	// Lanes that followed pass 2 until a list ran out of room replayed a part.
	start := tc.pass2_replayed[group]
	tc.begin_pass2_ancillary_group(group, tc.pass2_list_len(list) - start)
	tc.replay_pass2_registrations(group, tc.pass2_list_data(list), start, tc.pass2_list_len(list))
}

// The registration lists of pass 2, which the groups of
// apply_pass2_ancillary_group replay.
const pass2_list_ancillary = 0 // fn_ancillary_registrations

const pass2_list_c_variadic = 1 // fn_c_variadic_registrations

const pass2_list_mut_receiver = 2 // fn_mut_receiver_registrations

const pass2_list_ret_text = 3 // fn_ret_text_registrations

const pass2_lists = 4

// pass2_group_list is the registration list that a group replays, or -1 for a
// group that takes the names from the preparations instead.
fn pass2_group_list(group int) int {
	return match group {
		0, 1, 2, 7, 8, 9 { pass2_list_ancillary }
		3 { pass2_list_c_variadic }
		4 { pass2_list_mut_receiver }
		5 { pass2_list_ret_text }
		else { -1 }
	}
}

fn (tc &TypeChecker) pass2_list_len(list int) int {
	return match list {
		pass2_list_ancillary { tc.fn_ancillary_registrations.len }
		pass2_list_c_variadic { tc.fn_c_variadic_registrations.len }
		pass2_list_mut_receiver { tc.fn_mut_receiver_registrations.len }
		pass2_list_ret_text { tc.fn_ret_text_registrations.len }
		else { 0 }
	}
}

fn (tc &TypeChecker) pass2_list_data(list int) voidptr {
	return match list {
		pass2_list_ancillary { tc.fn_ancillary_registrations.data }
		pass2_list_c_variadic { tc.fn_c_variadic_registrations.data }
		pass2_list_mut_receiver { tc.fn_mut_receiver_registrations.data }
		pass2_list_ret_text { tc.fn_ret_text_registrations.data }
		else { unsafe { nil } }
	}
}

// begin_pass2_ancillary_group sizes the tables of `group` that collection did
// not reserve, for `expected` registrations of its list: a table that grows
// entry by entry leaves every outgrown copy behind in the lane's arena.
fn (mut tc TypeChecker) begin_pass2_ancillary_group(group int, expected int) {
	if group == 0 {
		tc.fn_shared_params.reserve(u32(tc.fn_shared_params.len + expected))
	} else if group == 2 {
		tc.receiver_method_short_names.reserve(u32(tc.receiver_method_short_names.len +
			expected / 2))
	} else if group == 4 {
		tc.mut_receiver_methods.reserve(u32(tc.mut_receiver_methods.len + expected * 2))
	}
}

// replay_pass2_registrations fills the tables of `group` from the entries
// [start, end) of the registration list it replays, which is at `data`. A group
// writes no table of another group and reads none that pass 2 writes, so the
// groups run on lanes of their own, after pass 2 or while it still records
// later entries (see Pass2Stream).
@[direct_array_access]
fn (mut tc TypeChecker) replay_pass2_registrations(group int, data voidptr, start int, end int) {
	match group {
		0, 1, 2, 7, 8, 9 {
			registrations := unsafe { &FnAncillaryRegistration(data) }
			for i in start .. end {
				registration := unsafe { &registrations[i] }
				if registration.file_only {
					// Only names the file of a signature that is registered already.
					if group == 8 {
						tc.fn_type_files[registration.name] = registration.file
					}
					continue
				}
				match group {
					0 {
						if registration.shared_params.len > 0 {
							tc.fn_shared_params[registration.name] = registration.shared_params
						} else if tc.fn_shared_params.len > 0 {
							tc.fn_shared_params.delete(registration.name)
						}
					}
					1 {
						tc.fn_variadic[registration.name] = registration.is_variadic
						if registration.implicit_veb_ctx || tc.fn_implicit_veb_ctx.len > 0 {
							tc.fn_implicit_veb_ctx[registration.name] = registration.implicit_veb_ctx
						}
					}
					2 {
						tc.add_receiver_method_suffix_index(registration.name)
					}
					7 {
						tc.register_generated_fn_return_type(registration.name, registration.ret_type)
					}
					8 {
						if registration.write_file {
							tc.fn_type_files[registration.name] = registration.file
						}
					}
					else {
						if tc.defer_fn_params {
							tc.fn_param_types[registration.name] = registration.params
						}
					}
				}
			}
		}
		3 {
			registrations := unsafe { &FnNamePairRegistration(data) }
			for i in start .. end {
				registration := unsafe { &registrations[i] }
				tc.set_c_variadic_fn(registration.name, registration.lowered_name)
			}
		}
		4 {
			registrations := unsafe { &FnNamePairRegistration(data) }
			for i in start .. end {
				registration := unsafe { &registrations[i] }
				tc.set_mut_receiver_method(registration.name, registration.lowered_name)
			}
		}
		5 {
			registrations := unsafe { &FnTextRegistration(data) }
			for i in start .. end {
				registration := unsafe { &registrations[i] }
				tc.fn_ret_type_texts.set_id(registration.name, registration.text)
			}
		}
		else {}
	}
}

// pass2_c_names_from_preps returns the C names of the names of every function
// declaration, as the preparation lanes of pass 2 computed them: the entries
// that pass 2 adds to the C name cache. They depend on no table of pass 2, so
// a lane builds the table while or after the collecting thread registers the
// signatures. `preps` has the prepared names of every function declaration.
fn (tc &TypeChecker) pass2_c_names_from_preps(preps []Pass2FnPrep) map[string]string {
	mut fn_decls := 0
	for tl_idx in tc.top_level_idx {
		if tc.a.nodes[tl_idx].kind == .fn_decl {
			fn_decls++
		}
	}
	mut names := map[string]string{}
	names.reserve(u32(fn_decls * 2 + 1024))
	for pi, tl_idx in tc.top_level_idx {
		node := tc.a.nodes[tl_idx]
		if node.kind != .fn_decl {
			continue
		}
		prep := &preps[pi]
		names[prep.qname] = prep.lowered_qname
		if node.value != prep.qname {
			names[node.value] = prep.lowered_source_name
		}
	}
	return names
}

// pass2_visible_mutations_from_preps registers every function declaration in
// the visible-mutation index `cache` under its names, from the names that the
// preparation lanes of pass 2 computed, in declaration order. Like the C
// names, they depend on no table of pass 2.
fn (tc &TypeChecker) pass2_visible_mutations_from_preps(preps []Pass2FnPrep, mut cache VisibleMutationCache) {
	mut fn_decls := 0
	mut c_fn_decls := 0
	for tl_idx in tc.top_level_idx {
		kind := tc.a.nodes[tl_idx].kind
		if kind == .fn_decl {
			fn_decls++
		} else if kind == .c_fn_decl {
			c_fn_decls++
		}
	}
	// A declaration registers up to four spellings; size the map once, so
	// that it never grows and leaves no outgrown table behind.
	cache.global_decls.reserve(u32(cache.global_decls.len + fn_decls * 4 + c_fn_decls))
	// The module of pass 2 at each declaration (see collect_pass2_fn_range).
	mut cur_module := ''
	for pi, tl_idx in tc.top_level_idx {
		node := tc.a.nodes[tl_idx]
		match node.kind {
			.file {
				cur_module = tc.file_modules[node.value] or { '' }
			}
			.module_decl {
				cur_module = node.value
			}
			.fn_decl {
				prep := &preps[pi]
				cache.register_fn_decl_keys(tl_idx, cur_module, prep.qname, node.value,
					prep.lowered_qname, prep.lowered_source_name)
			}
			.c_fn_decl {
				c_name := if node.value.starts_with('C.') { node.value } else { 'C.${node.value}' }
				if c_name == 'C.va_arg' {
					continue
				}
				// The C names of a `C.` declaration are no keys of the index.
				cache.register_fn_decl_keys(tl_idx, cur_module, c_name, c_name, '', '')
			}
			else {}
		}
	}
}

// pass2_ancillary_groups is the number of independent table groups filled by
// apply_pass2_ancillary_group.
const pass2_ancillary_groups = 11

struct Pass2AncillaryArgs {
	tc    voidptr
	group int
	preps []Pass2FnPrep
}

fn pass2_ancillary_thread(arg voidptr) voidptr {
	a := unsafe { &Pass2AncillaryArgs(arg) }
	mut tc := unsafe { &TypeChecker(a.tc) }
	mut sw := time.new_stopwatch()
	defer {
		tc.timing_step(mut sw, '  p2 group ${a.group}')
	}
	if a.group == pass2_ancillary_groups {
		// The collecting thread's own task (finish_pass2_ancillary_registrations).
		if !tc.pass2_streamed {
			tc.collect_deprecated_symbols()
		}
	} else {
		tc.apply_pass2_ancillary_group(a.group, a.preps)
	}
	return unsafe { nil }
}

struct Pass2PrepArgs {
	tc          voidptr // master &TypeChecker
	start       int
	end         int
	file        string
	module_name string
	preps       voidptr // &[]Pass2FnPrep — shards fill disjoint positions
	// The lane copies its results out of its arena itself.
	promote bool
mut:
	scope voidptr // the lane's arena, left for the collecting thread to release
}

fn pass2_fn_prep_thread(arg voidptr) voidptr {
	mut a := unsafe { &Pass2PrepArgs(arg) }
	master := unsafe { &TypeChecker(a.tc) }
	// The fork, its caches and the parse scratch die with the lane's arena.
	// Pass 2 copies what it keeps into the collecting thread's arena: a pool
	// thread's own arena is released with the pool, while the checker lives on.
	scope := check_worker_scope_begin(master.scope_parallel_check_workers)
	mut view := master.fork_for_parallel_transform(master.a)
	view.cur_file = a.file
	view.cur_module = a.module_name
	mut preps := unsafe { &[]Pass2FnPrep(a.preps) }
	mut sw := time.new_stopwatch()
	view.collect_pass2_fn_range(a.start, a.end, mut *preps)
	master.timing_step(mut sw, '  p2 prep ${a.start}')
	if scope != unsafe { nil } {
		mark_pass2_fn_prep_scope(mut *preps, a.start, a.end, scope)
		// The copies are shared through a table that dies with the arena.
		mut promoted_types := if a.promote {
			&Pass2TypePromotion{}
		} else {
			&Pass2TypePromotion(unsafe { nil })
		}
		check_worker_scope_leave(scope)
		if a.promote {
			// A compiler build keeps its pool, and so this thread's own arena,
			// until it exits: the lane copies what pass 2 keeps there itself,
			// side by side with the other lanes, and gives its arena back.
			promote_pass2_fn_prep_range(mut *preps, a.start, a.end, mut promoted_types)
			check_worker_scope_free(scope)
			master.timing_step(mut sw, '  p2 promote ${a.start}')
		} else {
			a.scope = scope
		}
	}
	return unsafe { nil }
}

fn mark_pass2_fn_prep_scope(mut preps []Pass2FnPrep, start int, end int, scope voidptr) {
	for pi in start .. end {
		if preps[pi].prepared {
			preps[pi].scope = scope
			preps[pi].promote_mask = pass2_fn_prep_promote_mask(unsafe { &preps[pi] }, scope)
		}
	}
}

// pass2_promote_unclassified marks a preparation with more types than a mask
// holds: pass 2 then classifies them itself.
const pass2_promote_unclassified = u64(1) << 63

// pass2_fn_prep_promote_mask finds, on the lane, which signature types of
// `prep` refer to the lane's arena `scope`. The walk of each type graph is
// most of the cost of promoting a preparation, and reads only what the lane
// itself allocated or the frozen tables it parsed from.
fn pass2_fn_prep_promote_mask(prep &Pass2FnPrep, scope voidptr) u64 {
	if prep.ptypes.len >= 63 {
		return pass2_promote_unclassified
	}
	mut mask := u64(0)
	// A local copy, like the argument of Pass2TypePromotion.promote: the slot
	// in the lane's own list would always count as lane storage.
	ret_type := prep.ret_type
	if type_refers_to_scope(scope, ret_type) {
		mask |= 1
	}
	for i in 0 .. prep.ptypes.len {
		ptype := prep.ptypes[i]
		if type_refers_to_scope(scope, ptype) {
			mask |= u64(1) << (i + 1)
		}
	}
	return mask
}

// Pass2TypePromotion copies lane-dependent type graphs into the enclosing arena.
// Semantic cache keys remain valid while the lane's arena is mapped.
struct Pass2TypePromotion {
mut:
	hashes [512]u64
	values [512]Type
	set    [512]bool
}

fn (mut p Pass2TypePromotion) promote(scope voidptr, typ Type) Type {
	original := typ
	match typ {
		Void, Primitive, String, Char, Rune, ISize, USize, Nil, None, Struct, Interface, Enum, SumType {
			if !type_payload_refers_to_scope(scope, &original) {
				return original
			}
		}
		else {}
	}
	// Stable graphs can retain their references, without recursively hashing a cycle.
	if !type_refers_to_scope(scope, typ) {
		return typ
	}
	return p.promote_scoped(typ)
}

// promote_classified is promote for the type at `bit` of a preparation whose
// lane recorded in `mask` which types refer to its arena.
@[inline]
fn (mut p Pass2TypePromotion) promote_classified(scope voidptr, typ Type, mask u64, bit int) Type {
	if mask & pass2_promote_unclassified != 0 {
		return p.promote(scope, typ)
	}
	if mask & (u64(1) << bit) == 0 {
		return typ
	}
	return p.promote_scoped(typ)
}

// promote_scoped returns a copy of `typ`, which refers to a lane's arena, in
// the current arena, sharing one copy between equal types.
fn (mut p Pass2TypePromotion) promote_scoped(typ Type) Type {
	hash := semantic_type_hash(typ)
	slot := int(hash & u64(p.set.len - 1))
	if p.set[slot] && p.hashes[slot] == hash && semantic_types_equal(&p.values[slot], typ) {
		return p.values[slot]
	}
	owned := clone_owned_type(typ)
	p.hashes[slot] = hash
	p.values[slot] = owned
	p.set[slot] = true
	return owned
}

// Bootstrap compilers can still box Type variants. Taking the address after
// narrowing finds that box as well as the payload of an inline tagged union.
// Large immutable variants keep their payload behind an embedded reference.
fn type_payload_refers_to_scope(scope voidptr, typ &Type) bool {
	if scope == unsafe { nil } {
		return false
	}
	payload := match typ {
		Void { voidptr(&typ) }
		Unknown { voidptr(&typ) }
		Primitive { voidptr(&typ) }
		String { voidptr(&typ) }
		Char { voidptr(&typ) }
		Rune { voidptr(&typ) }
		ISize { voidptr(&typ) }
		USize { voidptr(&typ) }
		Nil { voidptr(&typ) }
		None { voidptr(&typ) }
		Array { voidptr(&typ) }
		ArrayFixed { voidptr(&typ) }
		Channel { voidptr(&typ) }
		Map { voidptr(&typ) }
		Pointer { voidptr(&typ) }
		FnType { voidptr(&typ) }
		OptionType { voidptr(&typ) }
		ResultType { voidptr(&typ) }
		Struct { voidptr(&typ) }
		Interface { voidptr(&typ) }
		Enum { voidptr(&typ) }
		SumType { voidptr(&typ) }
		Alias { voidptr(&typ) }
		MultiReturn { voidptr(&typ) }
	}
	// The allocator only checks whether this storage belongs to the live scope.
	if unsafe { prealloc_scope_owns(scope, payload) } {
		return true
	}
	indirect := match typ {
		Unknown { voidptr(typ.UnknownDataRef) }
		ArrayFixed { voidptr(typ.ArrayFixedDataRef) }
		Channel { voidptr(typ.ChannelDataRef) }
		Map { voidptr(typ.MapDataRef) }
		FnType { voidptr(typ.FnTypeDataRef) }
		Alias { voidptr(typ.AliasDataRef) }
		MultiReturn { voidptr(typ.MultiReturnDataRef) }
		else { return false }
	}
	return unsafe { prealloc_scope_owns(scope, indirect) }
}

// type_refers_to_scope inspects actual descriptor references and their metadata storage.
// A descriptor outside the lane can still refer to its lists, strings or child types.
fn type_refers_to_scope(scope voidptr, typ &Type) bool {
	if scope == unsafe { nil } {
		return false
	}
	mut pending := []&Type{cap: 8}
	pending << typ
	mut visited := map[u64]bool{}
	for pending.len > 0 {
		current := pending.pop()
		if unsafe { prealloc_scope_owns(scope, current) }
			|| type_payload_refers_to_scope(scope, current) {
			return true
		}
		address := u64(voidptr(current))
		if address in visited {
			continue
		}
		visited[address] = true
		match current {
			Unknown {
				if current.reason.len > 0 && unsafe { prealloc_scope_owns(scope, current.reason.str) } {
					return true
				}
			}
			Array {
				pending << current.elem_type
			}
			ArrayFixed {
				if current.len_expr.len > 0 && unsafe { prealloc_scope_owns(scope, current.len_expr.str) } {
					return true
				}
				pending << current.elem_type
			}
			Channel {
				pending << current.elem_type
			}
			Map {
				pending << current.key_type
				pending << current.value_type
			}
			Pointer {
				pending << current.base_type
			}
			OptionType {
				pending << current.base_type
			}
			ResultType {
				pending << current.base_type
			}
			Alias {
				pending << current.base_type
			}
			FnType {
				if current.params.len > 0 && unsafe { prealloc_scope_owns(scope, current.params.data) } {
					return true
				}
				for param in current.params {
					pending << param.typ
				}
				pending << current.return_type
			}
			MultiReturn {
				if current.types.len > 0 && unsafe { prealloc_scope_owns(scope, current.types.data) } {
					return true
				}
				for i in 0 .. current.types.len {
					pending << &current.types[i]
				}
			}
			else {}
		}
	}
	return false
}

@[inline]
fn same_string_data(a string, b string) bool {
	return a.str == b.str && a.len == b.len
}

fn pass2_owned_string(scope voidptr, s string) string {
	if s.len > 0 && unsafe { prealloc_scope_owns(scope, s.str) } {
		return s.clone()
	}
	return s
}

// promote_pass2_fn_prep copies what a pass-2 lane computed for one function
// out of the lane's arena, which is still mapped, into the current one.
fn promote_pass2_fn_prep(lane_prep Pass2FnPrep, mut types Pass2TypePromotion) Pass2FnPrep {
	scope := lane_prep.scope
	if scope == unsafe { nil } {
		return lane_prep
	}
	mut prep := lane_prep
	prep.scope = unsafe { nil }
	mask := lane_prep.promote_mask
	prep.ret_type = types.promote_classified(scope, lane_prep.ret_type, mask, 0)
	mut ptypes := []Type{cap: lane_prep.ptypes.len}
	for i, typ in lane_prep.ptypes {
		ptypes << types.promote_classified(scope, typ, mask, i + 1)
	}
	prep.ptypes = ptypes
	prep.param_type_ids = lane_prep.param_type_ids.clone()
	prep.shared_params = if lane_prep.shared_params.len > 0 {
		lane_prep.shared_params.clone()
	} else {
		[]bool{}
	}
	// The three names are often one string.
	qname := pass2_owned_string(scope, lane_prep.qname)
	lowered_qname := if same_string_data(lane_prep.lowered_qname, lane_prep.qname) {
		qname
	} else {
		pass2_owned_string(scope, lane_prep.lowered_qname)
	}
	prep.lowered_source_name = if same_string_data(lane_prep.lowered_source_name, lane_prep.lowered_qname) {
		lowered_qname
	} else if same_string_data(lane_prep.lowered_source_name, lane_prep.qname) {
		qname
	} else {
		pass2_owned_string(scope, lane_prep.lowered_source_name)
	}
	prep.qname = qname
	prep.lowered_qname = lowered_qname
	prep.owned_lists = true
	return prep
}

// promote_pass2_fn_prep_range is promote_pass2_fn_prep for the preparations
// of the top-level entries [start, end), in place.
fn promote_pass2_fn_prep_range(mut preps []Pass2FnPrep, start int, end int, mut types Pass2TypePromotion) {
	for pi in start .. end {
		if preps[pi].prepared {
			preps[pi] = promote_pass2_fn_prep(preps[pi], mut types)
		}
	}
}

// UnusedAliveScanArgs shards the unused-declaration reference scan: each
// task probes its node range against the shared read-only candidate-key
// maps and records hits in a private alive array.
struct UnusedAliveScanArgs {
	tc         voidptr // &TypeChecker
	fn_keys    map[string][]int
	const_keys map[string][]int
	start      int
	end        int
mut:
	alive []bool
}

fn unused_alive_scan_thread(arg voidptr) voidptr {
	mut a := unsafe { &UnusedAliveScanArgs(arg) }
	tc := unsafe { &TypeChecker(a.tc) }
	tc.scan_unused_alive_range(a.fn_keys, a.const_keys, a.start, a.end, mut a.alive)
	return unsafe { nil }
}

struct CheckChunkArgs {
	worker        voidptr
	items_ptr     voidptr
	dynamic_items voidptr
	chunk_queue   chan int
	scope_enabled bool
	index         int
	// promote_to is the checker whose node caches the task promotes out of its
	// arena after each chunk of bodies (see CheckChunkPromotion), or nil.
	promote_to voidptr
	// batch_quota is the cost of the bodies that a dynamic task checks on one
	// checker fork, in chunks from the queue (see check_dynamic_batches), or 0
	// when every chunk is a batch.
	batch_quota i64
mut:
	scope     voidptr
	processed []CheckWorkItem
	checked   int
	promotion &CheckChunkPromotion = unsafe { nil }
}

fn check_chunk_thread(arg voidptr) voidptr {
	mut a := unsafe { &CheckChunkArgs(arg) }
	cksw := time.new_stopwatch()
	a.scope = check_worker_scope_begin(a.scope_enabled)
	mut w := unsafe { &TypeChecker(a.worker) }
	items := unsafe { &[]CheckWorkItem(a.items_ptr) }
	configured_batches := os.getenv('V3_CHECK_WORKER_BATCHES').int()
	batch_limit := if configured_batches > 0 {
		configured_batches
	} else if os.getenv('V3_NO_COARSER_CHECK_BATCHES') != '' {
		scoped_check_worker_batches
	} else {
		scoped_check_worker_batches / 12
	}
	w.reuse_check_batch_scope = a.scope_enabled
	mut master := unsafe { &TypeChecker(a.promote_to) }
	if a.promote_to != unsafe { nil } {
		// What is left to the master is listed in this task's arena.
		a.promotion = &CheckChunkPromotion{}
	}
	if a.dynamic_items != unsafe { nil } && a.batch_quota > 0 && a.scope_enabled
		&& a.promote_to != unsafe { nil }
		&& batch_limit / dynamic_check_chunks_per_job <= 1 {
		chunks := unsafe { &[][]CheckWorkItem(a.dynamic_items) }
		w.check_dynamic_batches(mut a, chunks, a.batch_quota, mut master)
	} else if a.dynamic_items != unsafe { nil } {
		chunks := unsafe { &[][]CheckWorkItem(a.dynamic_items) }
		dynamic_batch_limit := int_max(1, batch_limit / dynamic_check_chunks_per_job)
		for {
			chunk_idx := <-a.chunk_queue or { break }
			chunk := unsafe { chunks[chunk_idx] }
			if a.scope_enabled {
				w.check_scoped_batches(chunk, dynamic_batch_limit)
			} else {
				w.check_fn_items_serial(chunk)
			}
			a.processed << chunk
			if a.promote_to != unsafe { nil } {
				// The bodies are merged into this worker's accumulator, and no later
				// chunk writes their nodes: promote them while their nodes are at hand.
				master.promote_check_chunk(chunk, mut a.promotion, a.scope)
			}
		}
	} else if a.scope_enabled {
		w.check_scoped_batches(*items, batch_limit)
		if a.promote_to != unsafe { nil } {
			master.promote_check_chunk(*items, mut a.promotion, a.scope)
		}
	} else {
		w.check_fn_items_serial(*items)
	}
	check_worker_scope_free(w.check_batch_scope)
	w.check_batch_scope = unsafe { nil }
	w.reuse_check_batch_scope = false
	if a.promote_to != unsafe { nil } && !isnil(w.symbols) {
		mut hashes := []u32{cap: w.symbols.names.len}
		for name in w.symbols.names {
			hashes << const_selector_hash(name)
		}
		a.promotion.symbol_hashes = hashes
	}
	check_worker_scope_leave(a.scope)
	if a.promote_to != unsafe { nil } {
		if a.promotion.names_pending {
			// The names outlive the arena: they go to this thread's persistent one.
			if a.dynamic_items == unsafe { nil } {
				master.promote_check_chunk_call_names(*items)
			} else {
				master.promote_check_chunk_call_names(a.processed)
			}
		}
		a.promotion.done = true
	}
	item_count := if a.dynamic_items == unsafe { nil } {
		items.len
	} else {
		a.processed.len + a.checked
	}
	w.timing_profile('  [ttime]     ck chunk ${a.index:2}  ${f64(cksw.elapsed().microseconds()) / 1000.0:7.2f} ms (items: ${item_count})')
	return unsafe { nil }
}

// check_scoped_batches bounds each worker's temporary type-resolution state.
// The receiver is a result accumulator; every batch uses a fresh checker fork,
// then promotes only observable cache entries and diagnostics before its arena
// is released.
fn (mut tc TypeChecker) check_scoped_batches(items []CheckWorkItem, batch_limit int) {
	if items.len == 0 {
		return
	}
	mut total_cost := i64(0)
	for item in items {
		total_cost += i64(item.cost) + 1
	}
	n_batches := scoped_check_batch_count(items.len, total_cost, batch_limit)
	// A caller that did not opt in (the serial check) reuses one batch arena
	// for all of its batches here, as the workers do across their chunks.
	owns_batch_scope := !tc.reuse_check_batch_scope
	if owns_batch_scope {
		tc.reuse_check_batch_scope = true
	}
	mut start := 0
	mut consumed_cost := i64(0)
	for batch_idx in 0 .. n_batches {
		mut end := start
		target_cost := total_cost * i64(batch_idx + 1) / i64(n_batches)
		for end < items.len
			&& (batch_idx == n_batches - 1 || consumed_cost < target_cost || end == start) {
			consumed_cost += i64(items[end].cost) + 1
			end++
		}
		scratch_scope := tc.begin_check_batch_scope()
		mut batch := tc.fork_for_parallel_check()
		batch.check_fn_items_serial(items[start..end])
		check_worker_scope_leave(scratch_scope)
		tc.clone_parallel_worker_node_caches(items[start..end])
		tc.merge_parallel_check_worker_scoped(batch, true)
		tc.end_check_batch_scope(scratch_scope)
		start = end
	}
	if owns_batch_scope {
		check_worker_scope_free(tc.check_batch_scope)
		tc.check_batch_scope = unsafe { nil }
		tc.reuse_check_batch_scope = false
	}
}

// check_batch_arena_keep_bytes bounds how much of a worker's batch arena stays
// mapped between its batches (see prealloc_scope_reenter).
const check_batch_arena_keep_bytes = int(8) * 1024 * 1024

// begin_check_batch_scope starts the arena of one check batch. A worker that
// reuses its batch arena rewinds the previous batch's one: unmapping and
// faulting in the arena again for every batch is slower than reusing it.
fn (mut tc TypeChecker) begin_check_batch_scope() voidptr {
	$if prealloc {
		if tc.reuse_check_batch_scope && tc.check_batch_scope != unsafe { nil } {
			scope := tc.check_batch_scope
			tc.check_batch_scope = unsafe { nil }
			if unsafe { prealloc_scope_reenter(scope, check_batch_arena_keep_bytes) } {
				return scope
			}
			check_worker_scope_free(scope)
		}
	}
	return check_worker_scope_begin(true)
}

// end_check_batch_scope releases a batch arena once its results are merged, or
// keeps it for the worker's next batch.
fn (mut tc TypeChecker) end_check_batch_scope(scope voidptr) {
	if tc.reuse_check_batch_scope && scope != unsafe { nil } {
		tc.check_batch_scope = scope
		return
	}
	check_worker_scope_free(scope)
}

// scoped_check_batch_count splits `n_items` of `total_cost` into at most
// `batch_limit` batches, and into fewer when a batch would check fewer nodes
// than min_scoped_check_batch_cost.
fn scoped_check_batch_count(n_items int, total_cost i64, batch_limit int) int {
	mut n := int_min(n_items, batch_limit)
	by_cost := total_cost / min_scoped_check_batch_cost
	if by_cost < i64(n) {
		n = int(by_cost)
	}
	return int_max(n, 1)
}

fn check_worker_scope_begin(enabled bool) voidptr {
	$if prealloc {
		if enabled {
			return unsafe { prealloc_scope_begin() }
		}
	}
	return unsafe { nil }
}

fn check_worker_scope_leave(scope voidptr) {
	$if prealloc {
		if scope != unsafe { nil } {
			unsafe { prealloc_scope_leave(scope) }
		}
	}
}

fn check_worker_scope_free(scope voidptr) {
	$if prealloc {
		if scope != unsafe { nil } {
			unsafe { prealloc_scope_free_after(scope) }
		}
	}
}

// free_check_worker_scopes releases `scopes`; with a pool, side by side, since
// unmapping them one after another takes a while.
fn free_check_worker_scopes(pool &workers.Pool, scopes []voidptr) {
	if scopes.len < 2 || isnil(pool) || pool.size() == 0 {
		for scope in scopes {
			check_worker_scope_free(scope)
		}
		return
	}
	mut tasks := []workers.Task{cap: scopes.len}
	for scope in scopes {
		tasks << workers.Task{
			run:        check_worker_scope_free_thread
			arg:        scope
			force_sync: tasks.len == 0
		}
	}
	pool.run(tasks)
}

fn check_worker_scope_free_thread(scope voidptr) voidptr {
	check_worker_scope_free(scope)
	return unsafe { nil }
}

// checker_serial_only reports whether v3 was built with the internal
// `v3_no_parallel` define. The other compiler phases swap in serial variant files
// for that build; the checker keeps one implementation and instead reaches the
// worker pool only through checker_worker_pool and ensure_checker_worker_pool.
fn checker_serial_only() bool {
	$if v3_no_parallel ? {
		return true
	}
	return false
}

// checker_worker_pool returns the pool a checker pass may fan work out to. It is
// nil when there is none, and in `v3_no_parallel` builds even when the driver
// started one, so the pass takes its serial fallback.
fn checker_worker_pool(a &flat.FlatAst) &workers.Pool {
	if isnil(a) || checker_serial_only() {
		return unsafe { nil }
	}
	return a.worker_pool
}

// ensure_checker_worker_pool returns the pool for the parallel semantic check,
// starting one sized from VJOBS when the driver did not. It returns nil, and
// starts nothing, in `v3_no_parallel` builds.
fn ensure_checker_worker_pool(mut a flat.FlatAst) &workers.Pool {
	if checker_serial_only() {
		return unsafe { nil }
	}
	if isnil(a.worker_pool) {
		a.worker_pool = workers.new(runtime.nr_jobs() - 1)
	}
	return a.worker_pool
}

// check_semantics_opt runs semantic checks, using worker threads for independent
// function bodies when requested and there is enough work.
pub fn (mut tc TypeChecker) check_semantics_opt(want_parallel bool) bool {
	mut pfsw := time.new_stopwatch()
	error_count := tc.errors.len
	tc.release_check_tail()
	// A parallel check of a large program builds its indexes on the pool.
	index_pool := if want_parallel && !isnil(tc.a)
		&& tc.a.nodes.len >= min_parallel_check_index_nodes {
		checker_worker_pool(tc.a)
	} else {
		&workers.Pool(unsafe { nil })
	}
	indexes_on_pool := !isnil(index_pool) && index_pool.size() > 0
	if indexes_on_pool {
		tc.prepare_check_indexes_parallel(index_pool)
		tc.source_type_keyword_memo = &SourceTypeKeywordMemo{}
	} else if !isnil(tc.a) {
		tc.check_decl_indexes = tc.new_check_decl_indexes()
		tc.source_type_keyword_memo = &SourceTypeKeywordMemo{}
	}
	defer {
		tc.retire_check_decl_indexes()
	}
	if !indexes_on_pool {
		tc.prepare_check_name_filters()
	}
	// Later stages write the flag tables without going through registration.
	defer {
		tc.disable_call_flag_bloom()
	}
	tc.check_postfix_value_uses_preflight()
	tc.check_for_in_const_conflicts_preflight()
	if tc.checker_fixture_mode && tc.errors.len > 0 {
		return false
	}
	if tc.errors.len == error_count {
		tc.check_comptime_for_source_types_preflight()
		struct_update_error_count := tc.errors.len
		tc.check_comptime_struct_updates_preflight()
		if tc.errors.len > struct_update_error_count {
			return false
		}
	}
	tc.timing_profile('  [ttime]   ck preflights    ${f64(pfsw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	if !want_parallel || checker_serial_only() {
		if tc.scope_parallel_check_workers {
			tc.check_semantics_scoped_serial()
		} else {
			tc.check_semantics()
		}
		return false
	}
	return tc.check_semantics_parallel()
}

// check_semantics_scoped_serial keeps a no-parallel preallocated check bounded
// without starting helper threads. The serial semantic pass scopes each function
// independently when scope_parallel_check_workers is enabled.
fn (mut tc TypeChecker) check_semantics_scoped_serial() {
	tc.resolution_type_mode = false
	tc.checked_const_names = map[string]bool{}
	tc.check_import_diagnostics()
	tc.check_duplicate_fn_declarations()
	tc.install_type_cache_overlay()
	tc.defer_ierror_gating = tc.diagnostic_files.len > 0
	tc.collect_selected_file_called_fns()
	tc.check_export_attrs()
	tc.check_custom_attribute_uses()
	tc.check_c_js_generic_declarations()
	tc.check_interface_reserved_parameter_names()
	tc.check_goto_labels()
	tc.check_labelled_loop_controls()
	items := tc.incremental_select(tc.collect_parallel_check_items())
	tc.check_top_level_declarations()
	final_file := tc.cur_file
	final_module := tc.cur_module
	if tc.incremental_skipping() {
		tc.check_incremental_items(items)
	} else {
		tc.check_scoped_batches(items, scoped_check_serial_batches)
	}
	tc.capture_items = false
	tc.cur_file = final_file
	tc.cur_module = final_module
	if !tc.valid_diagnostic_fast {
		tc.check_unused_import_diagnostics()
	}
	tc.check_selective_builtin_import_diagnostics()
	if tc.defer_ierror_gating {
		if tc.pending_ierror_errors.len > 0 {
			tc.collect_selected_file_called_fns()
		}
		if tc.filter_pending_ierror_errors() {
			tc.sort_parallel_check_errors()
		}
		tc.defer_ierror_gating = false
	}
	tc.discard_cascading_fn_redefinition_diagnostics()
	tc.sort_parallel_check_errors()
	tc.restore_type_cache_base()
	tc.direct_parent_index_trusted = false
	tc.resolution_type_mode = true
}

// check_semantics_selected validates declarations and only the named function
// bodies. It is used by the function-level incremental compiler after it has
// proven that every top-level declaration is unchanged.
pub fn (mut tc TypeChecker) check_semantics_selected(selected map[string]bool) {
	tc.resolution_type_mode = false
	tc.check_duplicate_fn_declarations()
	tc.check_export_attrs()
	tc.check_custom_attribute_uses()
	items := tc.collect_parallel_check_items()
	tc.check_top_level_declarations()
	mut selected_items := []CheckWorkItem{cap: selected.len}
	for item in items {
		node := tc.a.nodes[item.fn_idx]
		qname := checker_qualified_fn_name(item.module, node.value)
		if selected[qname] || selected[node.value] {
			selected_items << item
		}
	}
	tc.check_fn_items_serial(selected_items)
	tc.direct_parent_index_trusted = false
	tc.resolution_type_mode = true
}

// check_semantics_reachable validates only selected function declarations and
// bodies, plus top-level statements in the selected input. It is intended for
// source shapes that have already proven they cannot declare any other items.
pub fn (mut tc TypeChecker) check_semantics_reachable(selected map[string]bool) {
	tc.resolution_type_mode = false
	tc.check_duplicate_fn_declarations()
	tc.cur_module = ''
	tc.cur_file = ''
	mut items := []CheckWorkItem{cap: selected.len}
	mut prev_tl := -1
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		match node.kind {
			.file {
				tc.enter_file(node.value)
				if node.value in tc.diagnostic_files {
					tc.check_top_level_file_statements(node)
				}
			}
			.module_decl {
				tc.enter_module(node.value)
			}
			.fn_decl {
				qname := checker_qualified_fn_name(tc.cur_module, node.value)
				if selected[qname] || selected[node.value] {
					node_id := flat.NodeId(i)
					tc.check_fn_declaration_name(node_id, node)
					tc.check_main_fn_signature(node_id, node)
					tc.check_init_fn_signature(node_id, node)
					tc.check_str_method_signature(node_id, node)
					tc.check_free_method_signature(node_id, node)
					tc.check_sumtype_builtin_method_override(node_id, node)
					tc.check_test_fn_signature(node_id, node)
					tc.check_decl_type_strings(node_id, node)
					cost := i - prev_tl
					items << CheckWorkItem{
						fn_idx:   i
						range_lo: prev_tl + 1
						file:     tc.cur_file
						module:   tc.cur_module
						cost:     cost
						rank:     i64(cost) * 1_000_000_000 - i64(i)
					}
				}
			}
			.c_fn_decl {
				if selected[node.value] {
					tc.check_main_fn_signature(flat.NodeId(i), node)
				}
			}
			else {}
		}
		prev_tl = i
	}
	tc.check_fn_items_serial(items)
	tc.direct_parent_index_trusted = false
	tc.resolution_type_mode = true
}

// scan_unused_alive_range probes one node range against the candidate-key maps.
@[direct_array_access]
fn (tc &TypeChecker) scan_unused_alive_range(fn_keys map[string][]int, const_keys map[string][]int, start int, end int, mut alive []bool) {
	for i in start .. end {
		node := tc.a.nodes[i]
		if node.kind in [.ident, .selector] && node.value.len > 0 {
			if hits := const_keys[node.value] {
				for cand_idx in hits {
					alive[cand_idx] = true
				}
			}
			short_name := short_name_view(node.value)
			if short_name.len != node.value.len {
				if hits := const_keys[short_name] {
					for cand_idx in hits {
						alive[cand_idx] = true
					}
				}
			}
			if resolved := tc.resolved_fn_value_name(flat.NodeId(i)) {
				if hits := fn_keys[resolved] {
					for cand_idx in hits {
						alive[cand_idx] = true
					}
				}
			}
		}
		if node.kind == .call && node.children_count > 0 {
			callee := tc.a.child_node(&node, 0)
			if callee.value.len > 0 {
				if hits := fn_keys[callee.value] {
					for cand_idx in hits {
						alive[cand_idx] = true
					}
				}
				short_name := short_name_view(callee.value)
				if short_name.len != callee.value.len {
					if hits := fn_keys[short_name] {
						for cand_idx in hits {
							alive[cand_idx] = true
						}
					}
				}
			}
		}
	}
}

// scan_unused_candidate_references dispatches the reference scan over the
// worker pool when available; hit-flag OR-merging keeps the result identical
// to the serial scan regardless of shard boundaries.
fn (mut tc TypeChecker) scan_unused_candidate_references(fn_keys map[string][]int, const_keys map[string][]int, mut alive []bool) {
	n_nodes := tc.a.nodes.len
	start := tc.prepared_names_start()
	if start > 0 {
		// The prepared nodes were scanned once, before the first check.
		prepared := tc.prepared_collect
		for key, hits in const_keys {
			if key in prepared.named {
				for cand_idx in hits {
					alive[cand_idx] = true
				}
			}
		}
		for key, hits in fn_keys {
			if key in prepared.called || key in prepared.function_named {
				for cand_idx in hits {
					alive[cand_idx] = true
				}
			}
		}
	}
	pool := checker_worker_pool(tc.a)
	if isnil(pool) || pool.size() == 0 || n_nodes - start < 262_144 {
		tc.scan_unused_alive_range(fn_keys, const_keys, start, n_nodes, mut alive)
		return
	}
	mut n_jobs := pool.size() + 1
	if n_jobs > 8 {
		n_jobs = 8
	}
	mut args := []UnusedAliveScanArgs{cap: n_jobs}
	mut tasks := []workers.Task{cap: n_jobs}
	for job in 0 .. n_jobs {
		args << UnusedAliveScanArgs{
			tc:         voidptr(tc)
			fn_keys:    fn_keys
			const_keys: const_keys
			start:      start + (n_nodes - start) * job / n_jobs
			end:        start + (n_nodes - start) * (job + 1) / n_jobs
			alive:      []bool{len: alive.len}
		}
	}
	for job in 0 .. n_jobs {
		tasks << workers.Task{
			run:        unused_alive_scan_thread
			arg:        unsafe { voidptr(&args[job]) }
			force_sync: job == 0
		}
	}
	pool.run(tasks)
	for arg in args {
		for cand_idx in 0 .. alive.len {
			if arg.alive[cand_idx] {
				alive[cand_idx] = true
			}
		}
	}
}

fn (mut tc TypeChecker) check_semantics_parallel() bool {
	tc.resolution_type_mode = false
	tc.checked_const_names = map[string]bool{}
	mut presw := time.new_stopwatch()
	tc.check_import_diagnostics()
	tc.timing_profile('  [ttime]   ck import diag   ${f64(presw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	presw.restart()
	tc.check_duplicate_fn_declarations()
	tc.timing_profile('  [ttime]   ck dup fns       ${f64(presw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	presw.restart()
	// Freeze the warm post-collect type cache as the shared read-only base
	// for every worker thread and the master itself via a private overlay.
	tc.install_type_cache_overlay()
	tc.timing_profile('  [ttime]   ck overlay       ${f64(presw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	// Invalid-IError-return diagnostics are gated to functions reachable
	// from the selected files. Most successful compiles never produce a
	// candidate, so defer the call-graph walk until after checking and only
	// run it when there is something to filter.
	tc.defer_ierror_gating = tc.diagnostic_files.len > 0
	mut selsw := time.new_stopwatch()
	tc.collect_selected_file_called_fns()
	tc.timing_profile('  [ttime]   ck called fns    ${f64(selsw.elapsed().microseconds()) / 1000.0:7.2f} ms (${tc.selected_file_called_fns.len})')
	mut cksw := time.new_stopwatch()
	tc.check_export_attrs()
	tc.check_custom_attribute_uses()
	tc.check_c_js_generic_declarations()
	tc.check_interface_reserved_parameter_names()
	tc.check_goto_labels()
	tc.check_labelled_loop_controls()
	tc.timing_profile('  [ttime]   ck export attrs  ${f64(cksw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	cksw.restart()
	// The work list only drives the dispatch below; keep it and its
	// collection scratch out of the persistent arena.
	items_scope := check_worker_scope_begin(tc.scope_parallel_check_workers)
	// The pool may have listed it with the indexes of the check already.
	mut listed := tc.take_prepared_check_items()
	all_items := if isnil(listed) {
		tc.collect_parallel_check_items()
	} else {
		unsafe { listed.items }
	}
	if !isnil(listed) {
		tc.cur_file = listed.final_file
		tc.cur_module = listed.final_module
	}
	check_worker_scope_leave(items_scope)
	tc.listed_check_items = listed
	// What an incremental check keeps outlives the work list.
	items := tc.incremental_select(all_items)
	tc.timing_profile('  [ttime]   ck collect items ${f64(cksw.elapsed().microseconds()) / 1000.0:7.2f} ms (items: ${items.len})')
	final_file := tc.cur_file
	final_module := tc.cur_module
	mut was_parallel := false
	if tc.incremental_skipping() {
		tc.check_top_level_declarations()
		tc.check_incremental_items(items)
	} else {
		was_parallel = tc.run_parallel_check(items, false)
	}
	tc.capture_items = false
	mut tailsw := time.new_stopwatch()
	check_worker_scope_free(items_scope)
	tc.listed_check_items = unsafe { nil }
	if !isnil(listed) {
		check_worker_scope_free(listed.scope)
	}
	// Per-function check costs only schedule the parallel batches above.
	unsafe { tc.fn_check_costs.free() }
	tc.fn_check_costs = []i32{}
	tc.cur_file = final_file
	tc.cur_module = final_module
	if !tc.valid_diagnostic_fast {
		tc.check_unused_import_diagnostics()
	}
	tc.check_selective_builtin_import_diagnostics()
	if tc.defer_ierror_gating {
		if tc.pending_ierror_errors.len > 0 {
			tc.collect_selected_file_called_fns()
		}
		if tc.filter_pending_ierror_errors() {
			tc.sort_parallel_check_errors()
		}
		tc.defer_ierror_gating = false
	}
	tc.discard_cascading_fn_redefinition_diagnostics()
	tc.sort_parallel_check_errors()
	tc.restore_type_cache_base()
	// Match the serial checker: only generated post-check type text may use the
	// cross-module generic-argument fallback.
	tc.direct_parent_index_trusted = false
	tc.resolution_type_mode = true
	tc.timing_profile('  [ttime]   ck tail          ${f64(tailsw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	return was_parallel
}

fn (mut tc TypeChecker) filter_pending_ierror_errors() bool {
	mut added := false
	for p in tc.pending_ierror_errors {
		if p.fn_qname in tc.selected_file_called_fns {
			tc.errors << p.err
			added = true
		}
	}
	tc.pending_ierror_errors = []PendingIerrorError{}
	return added
}

fn (mut tc TypeChecker) collect_parallel_check_items() []CheckWorkItem {
	tc.cur_module = ''
	tc.cur_file = ''
	blocking_import_files := tc.blocking_import_error_files()
	// A library body is trusted, even an open generic one: it is checked for its
	// own type parameters, never for the types a program passes to it.
	library_bodies_trusted := tc.selected_files_only()
	// A header that the compiler wrote into its module cache declares functions
	// whose bodies are in the module's object (`is_mut` marks such a declaration).
	// The module was checked when it was cached; a written .vh still is.
	mut items := []CheckWorkItem{}
	// Fn subtrees are contiguous: the fn_decl at index i owns exactly the node
	// range (previous top-level node, i], so the span doubles as the cost
	// estimate (replacing a full subtree walk per fn). The declaration-level
	// checks the old walk ran inline live in check_top_level_declarations,
	// which the parallel flow runs on the master while workers check bodies.
	mut prev_tl := -1
	mut in_cache_header := false
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		match node.kind {
			.file {
				tc.enter_file(node.value)
				in_cache_header = is_module_cache_header(node.value)
			}
			.module_decl {
				tc.enter_module(node.value)
			}
			.fn_decl {
				if blocking_import_files[tc.cur_file] || (in_cache_header && node.is_mut) {
					prev_tl = i
					continue
				}
				if library_bodies_trusted && !tc.diagnostic_files[tc.cur_file] {
					prev_tl = i
					continue
				}
				if tc.skips_library_body(node) {
					prev_tl = i
					continue
				}
				span := i - prev_tl
				cost := if i < tc.fn_check_costs.len && tc.fn_check_costs[i] > 0 {
					tc.fn_check_costs[i]
				} else {
					span
				}
				items << CheckWorkItem{
					fn_idx:   i
					range_lo: prev_tl + 1
					file:     tc.cur_file
					module:   tc.cur_module
					cost:     cost
					rank:     i64(cost) * 1_000_000_000 - i64(i)
				}
			}
			else {}
		}
		prev_tl = i
	}
	return items
}

// selected_files_only reports whether diagnostics are wanted for the selected
// files alone, as a client that shows no others asks with
// V_CHECK_SELECTED_FILES_ONLY. Library code outside them is then trusted: its
// concrete bodies and its signatures, which could only report on themselves,
// are left unchecked.
fn (tc &TypeChecker) selected_files_only() bool {
	return tc.diagnostic_files.len > 0 && os.getenv('V_CHECK_SELECTED_FILES_ONLY') != ''
}

// check_top_level_declarations runs every declaration-level check (type
// strings, signatures, const/enum field values) in the original interleaved
// declaration order. Serial flows call it directly; the parallel flow splits
// it via check_top_level_declarations_filtered.
fn (mut tc TypeChecker) check_top_level_declarations() {
	tc.check_top_level_declarations_filtered(true, true)
}

// check_top_level_declaration_values runs only the initializer-value checks
// (top-level statements, struct field defaults, enum values, const values).
// These can mutate compilation-wide state — check_const_field_values poisons
// tc.const_types for cyclic constants — and their results must be visible to
// every body worker, so the parallel flow runs them before submitting chunks.
fn (mut tc TypeChecker) check_top_level_declaration_values() {
	tc.check_top_level_declarations_filtered(true, false)
}

// check_top_level_declaration_signatures runs the declaration checks that only
// read the frozen collect tables and record diagnostics (type strings and
// signature shapes; alias-cycle and C-redeclaration diagnostics stay in the
// collection phase, where direct collect() callers expect them). The parallel
// flow runs these on the master thread while the pool workers check bodies.
fn (mut tc TypeChecker) check_top_level_declaration_signatures() {
	if tc.valid_diagnostic_fast {
		return
	}
	tc.check_top_level_declarations_filtered(false, true)
}

fn (mut tc TypeChecker) check_top_level_declarations_filtered(do_values bool, all_signatures bool) {
	tc.cur_module = ''
	tc.cur_file = ''
	blocking_import_files := tc.blocking_import_error_files()
	selected_files_only := tc.selected_files_only()
	mut skip_file_semantics := false
	mut do_signatures := all_signatures
	mut file_values := do_values
	// The written-type walks visit whole bodies; they share one stack.
	mut written_types := []WrittenTypeItem{cap: 256}
	// A function that a module cache header declares without its body (`is_mut`)
	// was checked with its module when the module was cached, and these checks
	// only report on the declaration itself. See collect_parallel_check_items.
	mut in_cache_header := false
	for i in tc.top_level_idx {
		node := tc.a.nodes[i]
		if node.kind == .file {
			in_cache_header = is_module_cache_header(node.value)
		} else if in_cache_header && node.kind == .fn_decl && node.is_mut {
			continue
		}
		if node.kind == .file {
			skip_file_semantics = blocking_import_files[node.value]
			// A signature check only reports on its own declaration.
			do_signatures = all_signatures
				&& (!selected_files_only || tc.diagnostic_files[node.value])
			// So does a value check, as the bodies of the other files, which
			// such a check leaves unchecked too.
			file_values = do_values && (!selected_files_only || tc.diagnostic_files[node.value])
		} else if skip_file_semantics && node.kind != .module_decl {
			continue
		}
		// The generic-type walk also looks for a nested option or result type, so
		// that the walk which reports one only runs when there is one.
		mut no_nested_option_types := false
		if do_signatures && node.kind in [.fn_decl, .struct_decl, .interface_decl, .type_decl,
			.global_decl, .const_decl] {
			no_nested_option_types = tc.check_written_generic_types(flat.NodeId(i), mut
				written_types)
		}
		if do_signatures && !no_nested_option_types && (node.kind in [.fn_decl, .c_fn_decl,
			.struct_decl, .interface_decl, .type_decl, .global_decl, .const_decl]
			|| is_top_level_statement_kind(node.kind)) {
			tc.check_written_nested_option_types(flat.NodeId(i), mut written_types)
		}
		match node.kind {
			.file {
				tc.enter_file(node.value)
				if file_values {
					tc.check_top_level_file_statements(node)
				}
			}
			.module_decl {
				tc.enter_module(node.value)
				if do_signatures {
					node_id := flat.NodeId(i)
					tc.check_invalid_test_file_name(node_id, node)
					if tc.should_check_source_name(node_id)
						&& !snake_case_name_is_valid(node.value) {
						tc.check_snake_case_name(node_id, node.value, 'module name', tc.declaration_keyword_name_pos(node_id, 'module'))
					}
				}
			}
			.struct_decl {
				node_id := flat.NodeId(i)
				if do_signatures {
					tc.check_type_declaration_conflict(node_id, node)
					if comma_attr_text_has(node.typ_text(), 'typedef') && !node.value.starts_with('C.') {
						tc.record_error_at(.assignment_mismatch, '`typedef` attribute can only be used with C structs', node_id, tc.declaration_keyword_name_pos(node_id, 'struct'))
					}
					if tc.should_check_type_declaration_name(node_id, node)
						&& !pascal_case_name_is_valid(node.value) {
						tc.check_pascal_case_name(node_id, node.value, 'struct name', tc.declaration_keyword_name_pos(node_id, 'struct'))
					}
					tc.check_decl_type_strings(flat.NodeId(i), node)
					tc.check_struct_implements(flat.NodeId(i), node)
					if tc.declaration_has_attribute(node_id, 'attribute') {
						tc.check_attribute_schema_decl(node_id, node)
					}
				}
				if file_values {
					tc.check_struct_field_defaults(node_id, node)
				}
			}
			.type_decl, .interface_decl {
				if !do_signatures {
					continue
				}
				node_id := flat.NodeId(i)
				tc.check_attribute_marker_target(node_id, node)
				tc.check_type_declaration_conflict(node_id, node)
				if node.kind == .interface_decl {
					if tc.should_check_type_declaration_name(node_id, node)
						&& !pascal_case_name_is_valid(node.value) {
						tc.check_pascal_case_name(node_id, node.value, 'interface name', tc.source_line_declaration_pos(node_id))
					}
					tc.check_interface_member_names(node)
				} else {
					type_kind := if node.children_count > 0 {
						'sum type'
					} else if flat.source_type_syntax(node.typ).fn_prefix() {
						'fn type'
					} else {
						'type alias'
					}
					if tc.should_check_type_declaration_name(node_id, node)
						&& !pascal_case_name_is_valid(node.value) {
						tc.check_pascal_case_name(node_id, node.value, type_kind, tc.declaration_keyword_name_pos(node_id, 'type'))
					}
				}
				tc.check_decl_type_strings(flat.NodeId(i), node)
			}
			.enum_decl {
				if do_signatures {
					node_id := flat.NodeId(i)
					tc.check_attribute_marker_target(node_id, node)
					tc.check_type_declaration_conflict(node_id, node)
					if tc.should_check_type_declaration_name(node_id, node)
						&& !pascal_case_name_is_valid(node.value) {
						tc.check_pascal_case_name(node_id, node.value, 'enum name', tc.declaration_keyword_name_pos(node_id, 'enum'))
					}
				}
				if file_values {
					tc.check_enum_backing_type(flat.NodeId(i), node)
					tc.check_enum_field_values(flat.NodeId(i), node)
				}
			}
			.const_decl {
				if file_values {
					tc.check_const_field_values(node)
				}
			}
			.global_decl {
				if do_signatures {
					tc.check_global_decl_semantics(flat.NodeId(i), node)
				}
				if file_values {
					if !tc.enable_globals && !tc.has_globals_files[tc.cur_file]
						&& !tc.node_is_from_translated_file(node) {
						tc.record_error_at(.duplicate_decl, 'use `v -enable-globals ...` to enable globals', flat.NodeId(i), tc.source_line_declaration_pos(flat.NodeId(i)))
					}
					tc.check_const_global_initializers(node)
				}
			}
			.fn_decl {
				if !do_signatures {
					continue
				}
				tc.check_attribute_marker_target(flat.NodeId(i), node)
				tc.check_fn_declaration_name(flat.NodeId(i), node)
				tc.check_method_field_name_collision(flat.NodeId(i), node)
				tc.check_main_fn_signature(flat.NodeId(i), node)
				tc.check_init_fn_signature(flat.NodeId(i), node)
				tc.check_str_method_signature(flat.NodeId(i), node)
				tc.check_free_method_signature(flat.NodeId(i), node)
				tc.check_sumtype_builtin_method_override(flat.NodeId(i), node)
				tc.check_test_fn_signature(flat.NodeId(i), node)
				tc.check_decl_type_strings(flat.NodeId(i), node)
			}
			.c_fn_decl {
				if !do_signatures {
					continue
				}
				tc.check_main_fn_signature(flat.NodeId(i), node)
				if tc.reject_unsupported_generics {
					tc.check_decl_type_strings(flat.NodeId(i), node)
				}
			}
			else {}
		}
	}
	if do_signatures {
		tc.check_test_file_has_test_fn()
	}
}

fn check_top_level_decl_signatures_thread(arg voidptr) voidptr {
	mut tc := unsafe { &TypeChecker(arg) }
	tc.check_top_level_declaration_signatures()
	return unsafe { nil }
}

// SignatureCheckArgs is a scoped parallel check's run of the top-level
// signature checks: on a fork in a disposable arena, merged as a body batch.
struct SignatureCheckArgs {
	master voidptr
mut:
	scope   voidptr
	checker voidptr
	errors  int // the diagnostics the fork started with, from the master
	notices int
}

fn check_top_level_decl_signatures_scoped_thread(arg voidptr) voidptr {
	mut a := unsafe { &SignatureCheckArgs(arg) }
	master := unsafe { &TypeChecker(a.master) }
	a.scope = check_worker_scope_begin(true)
	mut w := master.fork_for_parallel_check()
	// The checks do not repeat a diagnostic already reported. The master is
	// idle on them: its own thread runs this task.
	w.errors = master.errors.clone()
	w.notices = master.notices.clone()
	a.errors = w.errors.len
	a.notices = w.notices.len
	w.check_top_level_declaration_signatures()
	check_worker_scope_leave(a.scope)
	a.checker = voidptr(w)
	return unsafe { nil }
}

// merge_scoped_signature_checks merges what the scoped signature checks found,
// in the place of the master's own sparse cache writes, and releases their
// arena.
fn (mut tc TypeChecker) merge_scoped_signature_checks(mut a SignatureCheckArgs) {
	if a.checker == unsafe { nil } {
		check_worker_scope_free(a.scope)
		return
	}
	mut w := unsafe { &TypeChecker(a.checker) }
	// The fork started from the master's diagnostics, and the checks do not only
	// append: they can remove or replace earlier ones (a nongeneric declaration's
	// unknown types give way to its missing generic parameters). The fork's lists
	// therefore replace the master's start, followed by anything the master
	// reported after the fork was made.
	tc.errors = merged_scoped_diagnostics(w.errors, tc.errors, a.errors)
	tc.notices = merged_scoped_diagnostics(w.notices, tc.notices, a.notices)
	w.errors = []TypeError{}
	w.notices = []TypeError{}
	tc.merge_parallel_check_worker_scoped(w, true)
	a.checker = unsafe { nil }
	check_worker_scope_free(a.scope)
	a.scope = unsafe { nil }
}

// merged_scoped_diagnostics returns the diagnostics of a fork that started from
// the first `forked` of `master`, copied out of the fork's arena, followed by
// those the master reported after it.
fn merged_scoped_diagnostics(fork []TypeError, master []TypeError, forked int) []TypeError {
	mut merged := []TypeError{cap: fork.len + int_max(master.len - forked, 0)}
	for err in fork {
		merged << clone_parallel_type_error(err)
	}
	for i in forked .. master.len {
		merged << master[i]
	}
	return merged
}

// run_parallel_check checks the bodies of `items` on the worker pool, and the
// top-level declarations along with them, unless `bodies_only`: then it leaves
// the diagnostics in the order the bodies reported them, after those already
// found (see complete_incremental_check).
fn (mut tc TypeChecker) run_parallel_check(items []CheckWorkItem, bodies_only bool) bool {
	mut ast := unsafe { tc.a }
	pool := ensure_checker_worker_pool(mut ast)
	// Without a pool every item is checked by the serial branch below.
	mut n_jobs := if isnil(pool) { 1 } else { check_job_count(pool.size() + 1, items.len) }
	if tc.scope_parallel_check_workers && n_jobs > max_scoped_check_jobs {
		n_jobs = max_scoped_check_jobs
	}
	n_jobs = parallel_check_jobs_for_cost(n_jobs, items)
	if items.len < tc.parallel_check_min_items || n_jobs <= 1 {
		if !bodies_only {
			tc.check_top_level_declarations()
		}
		if tc.scope_parallel_check_workers {
			tc.check_scoped_batches(items, scoped_check_serial_batches)
		} else {
			tc.check_fn_items_serial(items)
		}
		return false
	}
	// Initializer-value checks can mutate compilation-wide state that the
	// body workers read (for example the const-cycle poisoning of
	// tc.const_types), so they must complete before any chunk is
	// submitted; only the read-only signature checks overlap the pool.
	tlv_sw := time.new_stopwatch()
	if !bodies_only {
		tc.check_top_level_declaration_values()
	}
	tc.timing_profile('  [ttime]   ck tl values     ${f64(tlv_sw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	// Answer this once here: every fork inherits it instead of scanning the
	// top-level declarations of the whole program for itself.
	tc.program_declares_constraints()
	split_sw := time.new_stopwatch()
	mut chunk_target := n_jobs
	if tc.scope_parallel_check_workers {
		chunk_target = n_jobs * check_chunk_oversubscribe
		if chunk_target > items.len {
			chunk_target = items.len
		}
	}
	fail := os.getenv('V3_TEST_PTHREAD_CREATE_FAIL')
	dynamic_dispatch := tc.scope_parallel_check_workers && tc.building_v_fast && fail.len == 0
	// Dynamic workers record their actual assignments after dispatch; the
	// static partition would only allocate and sort buckets that get replaced.
	// The chunk partition only serves the dispatch below; keep it out of the
	// persistent arena together with the worker forks.
	setup_scope := check_worker_scope_begin(tc.scope_parallel_check_workers)
	mut chunks := if dynamic_dispatch {
		[][]CheckWorkItem{len: chunk_target}
	} else {
		split_check_items(items, chunk_target)
	}
	chunk_count := chunks.len
	mut dynamic_chunks := [][]CheckWorkItem{}
	mut chunk_queue := chan int{cap: 1}
	mut batch_quota := i64(0)
	if dynamic_dispatch {
		dynamic_target := int_min(items.len, chunk_count * dynamic_check_chunks_per_job)
		// The split may have been made with the work list (see PreparedCheckItems).
		listed := tc.listed_check_items
		if !isnil(listed) && listed.target == dynamic_target && listed.chunks.len > 0
			&& listed.items.data == items.data && listed.items.len == items.len {
			dynamic_chunks = unsafe { listed.chunks }
		} else {
			dynamic_chunks = split_dynamic_check_items(items, dynamic_target, dynamic_check_small_pct,
				dynamic_check_small_div)
		}
		if dynamic_chunks.len > dynamic_target {
			// The small chunks at the end of the queue are checked a batch's worth
			// at a time.
			mut total_cost := i64(0)
			for item in items {
				total_cost += i64(item.cost) + 1
			}
			batch_quota = int_max(1, int(total_cost / dynamic_target))
		}
		chunk_queue = chan int{cap: dynamic_chunks.len}
		for ci in 0 .. dynamic_chunks.len {
			chunk_queue <- ci
		}
		chunk_queue.close()
	}
	thread_count := chunk_count - 1
	worker_count := if tc.scope_parallel_check_workers { chunk_count } else { thread_count }
	tc.timing_profile('  [ttime]   ck split         ${f64(split_sw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	rpsw := time.new_stopwatch()
	mut checker_workers := []voidptr{cap: worker_count}
	for _ in 0 .. worker_count {
		mut w := tc.fork_for_parallel_check()
		w.verbose = tc.verbose
		checker_workers << voidptr(w)
	}
	tc.timing_profile('  [ttime]   ck forks         ${f64(rpsw.elapsed().microseconds()) / 1000.0:7.2f} ms (workers: ${worker_count})')
	mut args := []CheckChunkArgs{cap: chunk_count}
	mut dynamic_items_ptr := unsafe { nil }
	if dynamic_dispatch {
		dynamic_items_ptr = unsafe { voidptr(&dynamic_chunks) }
	}
	// A scoped worker promotes the node caches of its bodies out of its arena as
	// its last step, while the others still check theirs, instead of in a pool
	// phase after all of them: the interners of this checker, which the promotion
	// probes, are not written before the pool joins (forks intern into their own).
	par_clone := tc.scope_parallel_check_workers && par_check_clone_enabled()
	promote_in_tasks := par_clone && !isnil(tc.type_interner)
	for ci in 0 .. chunk_count {
		mut worker := voidptr(tc)
		if tc.scope_parallel_check_workers {
			worker = checker_workers[ci]
		} else if ci > 0 {
			worker = checker_workers[ci - 1]
		}
		args << CheckChunkArgs{
			worker:        worker
			items_ptr:     unsafe { voidptr(&chunks[ci]) }
			dynamic_items: dynamic_items_ptr
			chunk_queue:   chunk_queue
			scope_enabled: tc.scope_parallel_check_workers
			index:         ci
			promote_to:    if promote_in_tasks { voidptr(tc) } else { unsafe { nil } }
			batch_quota:   batch_quota
		}
	}
	// The master checks its own chunk under the same range discipline as the
	// workers: in-range cache writes go straight into the shared arrays (the
	// master owns those slots), out-of-range ones into its sparse maps, which
	// are replayed first after join so that worker merges overwrite them in
	// the same order the old serial flow did. The read-only signature checks
	// run as a final synchronous task, so the master performs them while the
	// pool workers are still checking bodies; its sparse mode keeps their
	// cache writes out of the worker-owned shared array ranges. The mutating
	// value checks already ran before any chunk was created.
	tc.parallel_check_sparse = true
	mut tasks := []workers.Task{cap: chunk_count + 2}
	// Synchronous tasks run on the master in order. With dynamic dispatch its body
	// chunks are checked by a fork pulling from the shared queue, so run the
	// signature checks first: the helpers then take over the bodies the master
	// would otherwise still be checking when they run out of work.
	signatures_first := dynamic_dispatch && !bodies_only
	// A scoped check keeps the signature checks' scratch out of the master's
	// persistent arena too.
	mut signature_args := &SignatureCheckArgs{
		master: voidptr(tc)
	}
	signature_run := if tc.scope_parallel_check_workers {
		check_top_level_decl_signatures_scoped_thread
	} else {
		check_top_level_decl_signatures_thread
	}
	signature_arg := if tc.scope_parallel_check_workers {
		voidptr(signature_args)
	} else {
		voidptr(tc)
	}
	// The scans that follow the check on this thread are prepared beside the
	// pool as well, as far as they read only the AST (see CheckTailPrepared).
	mut tail_scan_args := &CheckTailScanArgs{
		tc:    voidptr(tc)
		items: unsafe { voidptr(&items) }
	}
	if promote_in_tasks && !bodies_only && isnil(tc.incremental) {
		tc.release_check_tail()
		// The checker keeps the header after the setup arena is released below.
		tc.check_tail = tc.new_check_tail_prepared_outside(setup_scope)
		tail_scan_args.tail = tc.check_tail
	}
	if signatures_first {
		tasks << workers.Task{
			run:        signature_run
			arg:        signature_arg
			force_sync: true
		}
		if !isnil(tail_scan_args.tail) {
			tasks << workers.Task{
				run:        check_tail_scan_thread
				arg:        voidptr(tail_scan_args)
				force_sync: true
			}
		}
	}
	for ci in 0 .. chunk_count {
		helper_idx := ci - 1
		tasks << workers.Task{
			run:        check_chunk_thread
			arg:        unsafe { voidptr(&args[ci]) }
			force_sync: ci == 0 || fail == 'checker:all' || fail == 'checker:${helper_idx}'
		}
	}
	if !bodies_only && !signatures_first {
		tasks << workers.Task{
			run:        signature_run
			arg:        signature_arg
			force_sync: true
		}
		if !isnil(tail_scan_args.tail) {
			tasks << workers.Task{
				run:        check_tail_scan_thread
				arg:        voidptr(tail_scan_args)
				force_sync: true
			}
		}
	}
	check_worker_scope_leave(setup_scope)
	rpsw2 := time.new_stopwatch()
	any_started := pool.run(tasks)
	if dynamic_dispatch {
		for ci in 0 .. chunk_count {
			chunks[ci] = args[ci].processed
		}
	}
	tc.timing_profile('  [ttime]   ck pool.run      ${f64(rpsw2.elapsed().microseconds()) / 1000.0:7.2f} ms (chunks: ${chunk_count})')
	if tc.scope_parallel_check_workers {
		tc.merge_scoped_signature_checks(mut signature_args)
	}
	tc.merge_own_sparse_caches()
	tc.parallel_check_sparse = false
	merge_start := if tc.scope_parallel_check_workers { 0 } else { 1 }
	// Promote scope-resident cache payloads across the pool while every
	// worker scope is still alive; only unknown-type interning stays serial.
	// All checking has joined and sparse-cache promotion has finished. The
	// master interner stays frozen until these clone tasks have also joined.
	mut clone_args := []CheckCloneChunkArgs{cap: chunk_count}
	mut mg_clone_ns := u64(0)
	mut mg_merge_ns := u64(0)
	mut mg_left_types := 0
	mut mg_left_nodes := 0
	// The table that spares the merges most of their symbol lookups is scratch.
	dedupe_scope := check_worker_scope_begin(promote_in_tasks)
	mut symbol_dedupe := &CheckSymbolDedupe(unsafe { nil })
	if promote_in_tasks {
		mut n_symbols := 0
		for arg in args {
			if !isnil(arg.promotion) {
				n_symbols += arg.promotion.symbol_hashes.len
			}
		}
		symbol_dedupe = new_check_symbol_dedupe(n_symbols)
	}
	check_worker_scope_leave(dedupe_scope)
	mut mg_result_calls := 0
	if par_clone && !promote_in_tasks {
		mg_t0 := time.sys_mono_now()
		for ci in 0 .. chunk_count {
			clone_args << CheckCloneChunkArgs{
				tc:        voidptr(tc)
				items_ptr: unsafe { voidptr(&chunks[ci]) }
				miss:      []int{cap: 1024}
			}
		}
		mut ctasks := []workers.Task{cap: chunk_count}
		for ci in 0 .. chunk_count {
			ctasks << workers.Task{
				run:        check_clone_chunk_thread
				arg:        unsafe { voidptr(&clone_args[ci]) }
				force_sync: ci == 0
			}
		}
		pool.run(ctasks)
		mg_clone_ns += time.sys_mono_now() - mg_t0
	}
	for ci in merge_start .. chunk_count {
		worker_idx := if tc.scope_parallel_check_workers { ci } else { ci - 1 }
		mut w := unsafe { &TypeChecker(checker_workers[worker_idx]) }
		// Scoped-mode forks always own private interners, even when this compiler
		// was built without the prealloc allocator and therefore has no arena.
		scoped := tc.scope_parallel_check_workers
		promoted := scoped && !isnil(args[ci].promotion) && args[ci].promotion.done
		if scoped {
			mg_t0 := time.sys_mono_now()
			if promoted {
				mut tail := tc.check_tail
				if !isnil(tail) {
					for idx in args[ci].promotion.result_calls {
						tail.mark_result_call(int(idx))
					}
				}
				mg_left_types += args[ci].promotion.types.len
				mg_left_nodes += args[ci].promotion.nodes.len
				mg_result_calls += args[ci].promotion.result_calls.len
				tc.intern_promoted_expr_types(args[ci].promotion)
			} else if par_clone && !promote_in_tasks {
				tc.intern_expr_type_misses(clone_args[ci].miss)
			} else {
				tc.clone_parallel_worker_node_caches(chunks[ci])
			}
			mg_clone_ns += time.sys_mono_now() - mg_t0
		}
		mg_t1 := time.sys_mono_now()
		if promoted {
			tc.merge_parallel_check_worker_hashed(w, scoped, args[ci].promotion.symbol_hashes, mut
				symbol_dedupe)
		} else {
			tc.merge_parallel_check_worker_scoped(w, scoped)
		}
		mg_merge_ns += time.sys_mono_now() - mg_t1
		if scoped {
			check_worker_scope_free(args[ci].scope)
		} else {
			w.free_parallel_check_worker_cache()
		}
	}
	mg_clone_ms := f64(mg_clone_ns) / 1e6
	mg_merge_ms := f64(mg_merge_ns) / 1e6
	tc.timing_profile('  [ttime]     ck mg clone    ${mg_clone_ms:7.2f} ms, merge ${mg_merge_ms:.2f} ms (left types: ${mg_left_types} of ${mg_left_nodes} nodes, result calls: ${mg_result_calls})')
	tc.timing_profile('  [ttime]   ck merge         ${f64(rpsw2.elapsed().microseconds()) / 1000.0:7.2f} ms (cumulative)')
	check_worker_scope_free(dedupe_scope)
	check_worker_scope_free(setup_scope)
	if bodies_only {
		return any_started
	}
	sort_sw := time.new_stopwatch()
	tc.sort_parallel_check_errors()
	tc.timing_profile('  [ttime]   ck err sort      ${f64(sort_sw.elapsed().microseconds()) / 1000.0:7.2f} ms')
	return any_started
}

fn (mut tc TypeChecker) sort_parallel_check_errors() {
	tc.errors.sort_with_compare(compare_type_errors)
	tc.notices.sort_with_compare(compare_type_notices)
	tc.library_sorted_notice_count = tc.notices.len
	if tc.errors.len < 2 {
		return
	}
	mut deduped := []TypeError{cap: tc.errors.len}
	for err in tc.errors {
		if deduped.len > 0 && type_errors_equal(deduped[deduped.len - 1], err) {
			preserve_fixture_duplicate := tc.checker_fixture_mode
				&& err.msg.contains('` is a generic fn, you should pass its concrete types, e.g. ')
			if !preserve_fixture_duplicate {
				continue
			}
		}
		deduped << err
	}
	tc.errors = deduped
}

fn compare_type_notices(a &TypeError, b &TypeError) int {
	$if prealloc {
		// Comparisons return no allocated payload; recycle their temporary searches.
		scope := unsafe { prealloc_scope_begin() }
		result := compare_type_notices_inner(a, b)
		unsafe { prealloc_scope_end(scope) }
		return result
	} $else {
		return compare_type_notices_inner(a, b)
	}
}

fn compare_type_notices_inner(a &TypeError, b &TypeError) int {
	a_is_postfix_value_warning := a.msg.ends_with('operator can only be used as a statement')
	b_is_postfix_value_warning := b.msg.ends_with('operator can only be used as a statement')
	if a_is_postfix_value_warning != b_is_postfix_value_warning {
		return if a_is_postfix_value_warning { -1 } else { 1 }
	}
	a_is_unsafe_call := a.msg.contains('must be called from an `unsafe` block')
	b_is_unsafe_call := b.msg.contains('must be called from an `unsafe` block')
	if a_is_unsafe_call != b_is_unsafe_call {
		return if a_is_unsafe_call { -1 } else { 1 }
	}
	a_is_reference_assignment := a.msg.starts_with('cannot assign a reference to a value')
	b_is_reference_assignment := b.msg.starts_with('cannot assign a reference to a value')
	if a_is_reference_assignment != b_is_reference_assignment {
		return if a_is_reference_assignment { -1 } else { 1 }
	}
	a_is_unused := a.msg.starts_with('unused parameter:')
	b_is_unused := b.msg.starts_with('unused parameter:')
	if a_is_unused != b_is_unused {
		return if a_is_unused { 1 } else { -1 }
	}
	return compare_type_errors(a, b)
}

fn compare_type_errors(a &TypeError, b &TypeError) int {
	$if prealloc {
		// Comparisons return no allocated payload; recycle their temporary searches.
		scope := unsafe { prealloc_scope_begin() }
		result := compare_type_errors_inner(a, b)
		unsafe { prealloc_scope_end(scope) }
		return result
	} $else {
		return compare_type_errors_inner(a, b)
	}
}

fn compare_type_errors_inner(a &TypeError, b &TypeError) int {
	if a.node == b.node && a.diagnostic_order > 0 && b.diagnostic_order > 0
		&& a.diagnostic_order != b.diagnostic_order {
		return a.diagnostic_order - b.diagnostic_order
	}
	a_is_struct_field_mismatch := a.msg.starts_with('cannot assign to field `')
	b_is_struct_field_mismatch := b.msg.starts_with('cannot assign to field `')
	a_is_struct_field_nil := a.msg.starts_with('cannot assign `nil` to struct field `')
	b_is_struct_field_nil := b.msg.starts_with('cannot assign `nil` to struct field `')
	if a.pos.id == b.pos.id && a.pos.offset < b.pos.end && b.pos.offset < a.pos.end {
		if a_is_struct_field_mismatch && b_is_struct_field_nil {
			return -1
		}
		if b_is_struct_field_mismatch && a_is_struct_field_nil {
			return 1
		}
	}
	a_is_unknown_format := a.msg.starts_with('unknown format specifier `')
	b_is_unknown_format := b.msg.starts_with('unknown format specifier `')
	a_is_illegal_format := a.msg.starts_with('illegal format specifier `')
	b_is_illegal_format := b.msg.starts_with('illegal format specifier `')
	if a.node == b.node && a_is_unknown_format && b_is_illegal_format {
		return -1
	}
	if a.node == b.node && b_is_unknown_format && a_is_illegal_format {
		return 1
	}
	a_is_shared_call_in_lock := a.msg.contains('with `shared` arguments cannot be called inside `lock`/`rlock` block')
	b_is_shared_call_in_lock := b.msg.contains('with `shared` arguments cannot be called inside `lock`/`rlock` block')
	a_is_missing_shared_arg := a.msg.contains(' parameter `')
		&& a.msg.contains('` is `shared`, so use `shared ')
	b_is_missing_shared_arg := b.msg.contains(' parameter `')
		&& b.msg.contains('` is `shared`, so use `shared ')
	if a.node == b.node && a_is_shared_call_in_lock && b_is_missing_shared_arg {
		return -1
	}
	if a.node == b.node && b_is_shared_call_in_lock && a_is_missing_shared_arg {
		return 1
	}
	a_is_shared_receiver := a.msg.ends_with('to be used as non-mut receiver')
	b_is_shared_receiver := b.msg.ends_with('to be used as non-mut receiver')
	a_is_shared_assignment := a.msg.ends_with('to be used as non-mut right-hand side of assignment')
	b_is_shared_assignment := b.msg.ends_with('to be used as non-mut right-hand side of assignment')
	if a.node == b.node && a_is_shared_receiver && b_is_shared_assignment {
		return -1
	}
	if a.node == b.node && b_is_shared_receiver && a_is_shared_assignment {
		return 1
	}
	a_is_missing_lock_entry := a.msg.ends_with('must be added to the `lock` list above')
	b_is_missing_lock_entry := b.msg.ends_with('must be added to the `lock` list above')
	a_is_unlocked_shared_mut := a.msg.contains(' is `shared` and must be `lock`ed to be passed as `mut`')
	b_is_unlocked_shared_mut := b.msg.contains(' is `shared` and must be `lock`ed to be passed as `mut`')
	if a.node == b.node && a_is_missing_lock_entry && b_is_unlocked_shared_mut {
		return -1
	}
	if a.node == b.node && b_is_missing_lock_entry && a_is_unlocked_shared_mut {
		return 1
	}
	a_is_duplicate_export := a.msg.starts_with('duplicate export name `')
	b_is_duplicate_export := b.msg.starts_with('duplicate export name `')
	if a.file == b.file && a.msg == b.msg && a_is_duplicate_export && b_is_duplicate_export
		&& a.node_kind != b.node_kind {
		if a.node_kind == 'const_field' && b.node_kind == 'field_decl' {
			return -1
		}
		if b.node_kind == 'const_field' && a.node_kind == 'field_decl' {
			return 1
		}
	}
	a_decl_assign_lhs_order := decl_assign_lhs_diagnostic_order(a.msg)
	b_decl_assign_lhs_order := decl_assign_lhs_diagnostic_order(b.msg)
	if a.node == b.node && a_decl_assign_lhs_order > 0 && b_decl_assign_lhs_order > 0
		&& a_decl_assign_lhs_order != b_decl_assign_lhs_order {
		return a_decl_assign_lhs_order - b_decl_assign_lhs_order
	}
	a_is_like_operand := a.msg.starts_with('the left operand of the `like` operator')
		|| a.msg.starts_with('the right operand of the `like` operator')
	b_is_like_operand := b.msg.starts_with('the left operand of the `like` operator')
		|| b.msg.starts_with('the right operand of the `like` operator')
	a_is_orm_like_field := a.msg.starts_with('ORM: left side of the `like` expression')
	b_is_orm_like_field := b.msg.starts_with('ORM: left side of the `like` expression')
	if a.file == b.file && a_is_like_operand && b_is_orm_like_field {
		return -1
	}
	if a.file == b.file && b_is_like_operand && a_is_orm_like_field {
		return 1
	}
	a_is_nested_lock := a.msg == 'nested `lock`/`rlock` not allowed'
	b_is_nested_lock := b.msg == 'nested `lock`/`rlock` not allowed'
	a_is_already_locked := a.msg.ends_with(' is already locked')
		|| a.msg.ends_with(' is already read-locked')
	b_is_already_locked := b.msg.ends_with(' is already locked')
		|| b.msg.ends_with(' is already read-locked')
	a_is_lock_diagnostic := a_is_nested_lock || a_is_already_locked
		|| a.msg.contains(' has an `rlock` but needs a `lock`')
		|| (a.msg.contains(' is `shared`') && a.msg.contains('lock'))
	b_is_lock_diagnostic := b_is_nested_lock || b_is_already_locked
		|| b.msg.contains(' has an `rlock` but needs a `lock`')
		|| (b.msg.contains(' is `shared`') && b.msg.contains('lock'))
	if a.file == b.file && a_is_lock_diagnostic && b_is_lock_diagnostic
		&& a.pos.offset != b.pos.offset {
		return a.pos.offset - b.pos.offset
	}
	a_is_rlock_write := a.msg.contains(' has an `rlock` but needs a `lock`')
	b_is_rlock_write := b.msg.contains(' has an `rlock` but needs a `lock`')
	a_is_explicit_lock := a.msg.contains(' is `shared` and needs explicit lock')
	b_is_explicit_lock := b.msg.contains(' is `shared` and needs explicit lock')
	if a.file == b.file && a.pos.offset == b.pos.offset && a_is_rlock_write
		&& b_is_explicit_lock {
		return -1
	}
	if a.file == b.file && a.pos.offset == b.pos.offset && b_is_rlock_write
		&& a_is_explicit_lock {
		return 1
	}
	if a.file == b.file && a_is_nested_lock && b_is_already_locked {
		return -1
	}
	if a.file == b.file && b_is_nested_lock && a_is_already_locked {
		return 1
	}
	a_is_reserved_parameter := a.msg.starts_with('invalid use of reserved type `')
		&& a.msg.ends_with(' as a parameter name')
	b_is_reserved_parameter := b.msg.starts_with('invalid use of reserved type `')
		&& b.msg.ends_with(' as a parameter name')
	if a.file == b.file && a_is_reserved_parameter && b_is_reserved_parameter
		&& a.node != b.node {
		return int(b.node) - int(a.node)
	}
	a_is_missing_generic_decl := a.msg in [
		'generic function declaration must specify generic type names',
		'generic method declaration must specify generic type names',
	]
	b_is_missing_generic_decl := b.msg in [
		'generic function declaration must specify generic type names',
		'generic method declaration must specify generic type names',
	]
	a_is_unmentioned_fn_generic := a.msg.starts_with('generic type name `')
		&& a.msg.contains(' is not mentioned in fn `')
	b_is_unmentioned_fn_generic := b.msg.starts_with('generic type name `')
		&& b.msg.contains(' is not mentioned in fn `')
	if a.pos.id == b.pos.id && a.pos.offset <= b.pos.offset && a.pos.end >= b.pos.end
		&& a_is_missing_generic_decl && b_is_unmentioned_fn_generic {
		return -1
	}
	if a.pos.id == b.pos.id && b.pos.offset <= a.pos.offset && b.pos.end >= a.pos.end
		&& b_is_missing_generic_decl && a_is_unmentioned_fn_generic {
		return 1
	}
	a_is_noreturn_return := a.msg == '[noreturn] functions cannot use return statements'
	b_is_noreturn_return := b.msg == '[noreturn] functions cannot use return statements'
	a_is_noreturn_tail := a.msg.starts_with('@[noreturn] functions should end with ')
	b_is_noreturn_tail := b.msg.starts_with('@[noreturn] functions should end with ')
	if a.file == b.file && a_is_noreturn_return && b_is_noreturn_tail {
		return -1
	}
	if a.file == b.file && b_is_noreturn_return && a_is_noreturn_tail {
		return 1
	}
	a_is_option_alias_return := a.msg.starts_with('the fn returns type `')
		&& a.msg.contains(' is an Option alias, you can not mix them')
	b_is_option_alias_return := b.msg.starts_with('the fn returns type `')
		&& b.msg.contains(' is an Option alias, you can not mix them')
	a_is_none_return := a.msg.starts_with('cannot use `none` as type `')
		&& a.msg.ends_with(' in return argument')
	b_is_none_return := b.msg.starts_with('cannot use `none` as type `')
		&& b.msg.ends_with(' in return argument')
	if a.file == b.file && a_is_option_alias_return && b_is_none_return {
		return -1
	}
	if a.file == b.file && b_is_option_alias_return && a_is_none_return {
		return 1
	}
	a_is_unsafe_nil := a.msg == '`nil` is only allowed in `unsafe` code'
	b_is_unsafe_nil := b.msg == '`nil` is only allowed in `unsafe` code'
	a_is_nil_option_assignment := a.msg == 'cannot assign `nil` to option value'
	b_is_nil_option_assignment := b.msg == 'cannot assign `nil` to option value'
	if a.file == b.file && a_is_unsafe_nil && b_is_nil_option_assignment {
		return -1
	}
	if a.file == b.file && b_is_unsafe_nil && a_is_nil_option_assignment {
		return 1
	}
	a_is_unhandled_result_call := a.msg.contains('() returns `!')
		&& a.msg.ends_with('`, so it should have either an `or {}` block, or `!` at the end')
	b_is_unhandled_result_call := b.msg.contains('() returns `!')
		&& b.msg.ends_with('`, so it should have either an `or {}` block, or `!` at the end')
	a_is_unwrapped_result_operand := a.msg.starts_with('unwrapped Result cannot be used')
	b_is_unwrapped_result_operand := b.msg.starts_with('unwrapped Result cannot be used')
	if a.node == b.node && a_is_unwrapped_result_operand != b_is_unwrapped_result_operand
		&& (a_is_unhandled_result_call || b_is_unhandled_result_call) {
		return if a_is_unwrapped_result_operand { -1 } else { 1 }
	}
	a_is_direct_result_call := a.msg == 'Result type cannot be called directly'
	b_is_direct_result_call := b.msg == 'Result type cannot be called directly'
	if a.file == b.file
		&& ((a_is_unhandled_result_call && b_is_direct_result_call)
			|| (b_is_unhandled_result_call && a_is_direct_result_call)) {
		if a.pos.offset != b.pos.offset {
			return a.pos.offset - b.pos.offset
		}
		return if a_is_unhandled_result_call { -1 } else { 1 }
	}
	a_is_for_in_same_variable := a.msg.starts_with('in a `for x in ')
		&& a.msg.contains(' can not be the same as the low variable')
	b_is_for_in_same_variable := b.msg.starts_with('in a `for x in ')
		&& b.msg.contains(' can not be the same as the low variable')
	a_is_for_in_cannot_index := a.msg.starts_with('for in: cannot index `')
	b_is_for_in_cannot_index := b.msg.starts_with('for in: cannot index `')
	if a.node == b.node && a_is_for_in_same_variable && b_is_for_in_cannot_index {
		return -1
	}
	if a.node == b.node && b_is_for_in_same_variable && a_is_for_in_cannot_index {
		return 1
	}
	a_is_init_visibility := a.msg == 'fn `init` must not be public'
	b_is_init_visibility := b.msg == 'fn `init` must not be public'
	a_is_init_return := a.msg == 'fn `init` cannot have a return type'
	b_is_init_return := b.msg == 'fn `init` cannot have a return type'
	if a.node == b.node && a_is_init_visibility && b_is_init_return {
		return -1
	}
	if a.node == b.node && b_is_init_visibility && a_is_init_return {
		return 1
	}
	a_is_leading_underscore_name := a.msg.contains(' cannot start with `_`')
	b_is_leading_underscore_name := b.msg.contains(' cannot start with `_`')
	a_is_uppercase_name := a.msg.contains(' cannot contain uppercase letters')
	b_is_uppercase_name := b.msg.contains(' cannot contain uppercase letters')
	if a.node == b.node && a_is_leading_underscore_name && b_is_uppercase_name {
		return -1
	}
	if a.node == b.node && b_is_leading_underscore_name && a_is_uppercase_name {
		return 1
	}
	a_is_same_name_import := a.msg.starts_with('cannot import `')
		&& a.msg.ends_with('` into a module with the same name') && !a.msg.contains(' as `')
	b_is_same_name_import := b.msg.starts_with('cannot import `')
		&& b.msg.ends_with('` into a module with the same name') && !b.msg.contains(' as `')
	a_is_aliased_same_name_import := a.msg.starts_with('cannot import `')
		&& a.msg.contains(' as `') && a.msg.ends_with('` into a module with the same name')
	b_is_aliased_same_name_import := b.msg.starts_with('cannot import `')
		&& b.msg.contains(' as `') && b.msg.ends_with('` into a module with the same name')
	if a.node == b.node && a_is_same_name_import && b_is_aliased_same_name_import {
		return -1
	}
	if a.node == b.node && b_is_same_name_import && a_is_aliased_same_name_import {
		return 1
	}
	a_is_builtin_import_override := a.msg == 'cannot import or override builtin type'
	b_is_builtin_import_override := b.msg == 'cannot import or override builtin type'
	a_is_unknown_imported_type := a.msg.starts_with('unknown type `')
	b_is_unknown_imported_type := b.msg.starts_with('unknown type `')
	if a.file == b.file && a_is_unknown_imported_type && b_is_builtin_import_override {
		return -1
	}
	if a.file == b.file && b_is_unknown_imported_type && a_is_builtin_import_override {
		return 1
	}
	a_is_enum_value := a.msg.starts_with('enum value ')
		|| a.msg == 'the default value for an enum has to be an integer'
		|| (a.msg.contains(' is not one of `i8`,`i16`,`i32`,`int`,`i64`,`u8`,`u16`,`u32`,`u64`')
			&& a.msg.starts_with('`'))
	b_is_enum_value := b.msg.starts_with('enum value ')
		|| b.msg == 'the default value for an enum has to be an integer'
		|| (b.msg.contains(' is not one of `i8`,`i16`,`i32`,`int`,`i64`,`u8`,`u16`,`u32`,`u64`')
			&& b.msg.starts_with('`'))
	if a.file == b.file && a_is_enum_value && b_is_enum_value && a.pos.offset != b.pos.offset {
		return a.pos.offset - b.pos.offset
	}
	a_is_field_method_collision := a.msg.starts_with('type `')
		&& a.msg.contains(' has both field and method named `')
	b_is_field_method_collision := b.msg.starts_with('type `')
		&& b.msg.contains(' has both field and method named `')
	if a.file == b.file && a_is_field_method_collision && b_is_field_method_collision
		&& a.node_kind != b.node_kind {
		if a.node_kind == 'interface_field' {
			return -1
		}
		if b.node_kind == 'interface_field' {
			return 1
		}
	}
	a_is_duplicate_match_else := a.msg == '`match` can have only one `else` branch'
	b_is_duplicate_match_else := b.msg == '`match` can have only one `else` branch'
	a_is_nonfinal_match_else := a.msg == '`else` must be the last branch of `match`'
	b_is_nonfinal_match_else := b.msg == '`else` must be the last branch of `match`'
	if a.node == b.node && a_is_duplicate_match_else && b_is_nonfinal_match_else {
		return -1
	}
	if a.node == b.node && b_is_duplicate_match_else && a_is_nonfinal_match_else {
		return 1
	}
	a_is_empty_struct_init := a.msg.starts_with('`{}` can not be used for initialising empty structs')
	b_is_empty_struct_init := b.msg.starts_with('`{}` can not be used for initialising empty structs')
	a_is_empty_map_value := a.msg.starts_with('`map{  }` (no value) used as value')
	b_is_empty_map_value := b.msg.starts_with('`map{  }` (no value) used as value')
	if a.node == b.node && a_is_empty_struct_init && b_is_empty_map_value {
		return -1
	}
	if a.node == b.node && b_is_empty_struct_init && a_is_empty_map_value {
		return 1
	}
	a_match_range_order := match true {
		a.msg.starts_with('the low and high parts of a range expression') { 1 }
		a.msg.starts_with('the range type and the match condition type') { 2 }
		a.msg.starts_with('match branch range expressions need the ') { 3 }
		a.msg.starts_with('the start value `') && a.msg.contains(' should be lower than ') { 3 }
		else { 0 }
	}
	b_match_range_order := match true {
		b.msg.starts_with('the low and high parts of a range expression') { 1 }
		b.msg.starts_with('the range type and the match condition type') { 2 }
		b.msg.starts_with('match branch range expressions need the ') { 3 }
		b.msg.starts_with('the start value `') && b.msg.contains(' should be lower than ') { 3 }
		else { 0 }
	}
	if a.node == b.node && a_match_range_order > 0 && b_match_range_order > 0
		&& a_match_range_order != b_match_range_order {
		return a_match_range_order - b_match_range_order
	}
	a_is_invalid_comptime_field_access := a.msg.starts_with('compile time field access can only be used')
	b_is_invalid_comptime_field_access := b.msg.starts_with('compile time field access can only be used')
	a_is_unknown_comptime_for_var := a.msg.starts_with('unknown `$for` variable `')
	b_is_unknown_comptime_for_var := b.msg.starts_with('unknown `$for` variable `')
	if a.node == b.node && a_is_invalid_comptime_field_access && b_is_unknown_comptime_for_var {
		return -1
	}
	if a.node == b.node && b_is_invalid_comptime_field_access && a_is_unknown_comptime_for_var {
		return 1
	}
	a_is_nonliteral_comptime_method := a.msg == 'todo: not a string literal'
	b_is_nonliteral_comptime_method := b.msg == 'todo: not a string literal'
	a_is_empty_comptime_method := a.msg == 'could not find method ``'
	b_is_empty_comptime_method := b.msg == 'could not find method ``'
	if a.node == b.node && a_is_nonliteral_comptime_method && b_is_empty_comptime_method {
		return -1
	}
	if a.node == b.node && b_is_nonliteral_comptime_method && a_is_empty_comptime_method {
		return 1
	}
	a_is_c_js_generic_struct := a.msg.ends_with('structs cannot be declared as generic')
	b_is_c_js_generic_struct := b.msg.ends_with('structs cannot be declared as generic')
	a_is_c_js_generic_fn := a.msg.ends_with('functions cannot be declared as generic')
	b_is_c_js_generic_fn := b.msg.ends_with('functions cannot be declared as generic')
	if a.file == b.file && a_is_c_js_generic_struct && b_is_c_js_generic_fn {
		return -1
	}
	if a.file == b.file && b_is_c_js_generic_struct && a_is_c_js_generic_fn {
		return 1
	}
	if a.node == b.node && is_inline_asm_instruction_error(a.msg)
		&& is_inline_asm_instruction_error(b.msg) && a.pos.offset != b.pos.offset {
		return a.pos.offset - b.pos.offset
	}
	a_is_ierror_msg_method := a.msg.contains("doesn't implement method `msg` of interface `IError`")
	b_is_ierror_msg_method := b.msg.contains("doesn't implement method `msg` of interface `IError`")
	a_is_ierror_code_method := a.msg.contains("doesn't implement method `code` of interface `IError`")
	b_is_ierror_code_method := b.msg.contains("doesn't implement method `code` of interface `IError`")
	if a.node == b.node && a_is_ierror_msg_method && b_is_ierror_code_method {
		return -1
	}
	if a.node == b.node && b_is_ierror_msg_method && a_is_ierror_code_method {
		return 1
	}
	a_is_missing_interface_method := a.msg.contains("doesn't implement method `")
	b_is_missing_interface_method := b.msg.contains("doesn't implement method `")
	a_is_interface_implementation_summary := a.msg.contains("doesn't implement interface `")
	b_is_interface_implementation_summary := b.msg.contains("doesn't implement interface `")
	if a.node == b.node && a_is_missing_interface_method && b_is_missing_interface_method {
		a_orm_order := orm_connection_method_diagnostic_order(a.msg)
		b_orm_order := orm_connection_method_diagnostic_order(b.msg)
		if a_orm_order > 0 && b_orm_order > 0 && a_orm_order != b_orm_order {
			return a_orm_order - b_orm_order
		}
		a_interface := a.msg.all_after_last(' of interface `').all_before('`')
		b_interface := b.msg.all_after_last(' of interface `').all_before('`')
		if a_interface < b_interface {
			return -1
		}
		if a_interface > b_interface {
			return 1
		}
	}
	if a.node == b.node && a_is_missing_interface_method && b_is_interface_implementation_summary {
		return -1
	}
	if a.node == b.node && b_is_missing_interface_method && a_is_interface_implementation_summary {
		return 1
	}
	a_is_interface_cast_summary := a.msg.contains(' does not implement interface `')
		&& a.msg.contains(', cannot cast `')
	b_is_interface_cast_summary := b.msg.contains(' does not implement interface `')
		&& b.msg.contains(', cannot cast `')
	a_is_interface_method_mismatch := a.msg.contains(' incorrectly implements method `')
	b_is_interface_method_mismatch := b.msg.contains(' incorrectly implements method `')
	if a.node == b.node && (a_is_missing_interface_method || a_is_interface_method_mismatch)
		&& b_is_interface_cast_summary {
		return -1
	}
	if a.node == b.node && (b_is_missing_interface_method || b_is_interface_method_mismatch)
		&& a_is_interface_cast_summary {
		return 1
	}
	a_is_cast_to_struct := a.msg.starts_with('cannot cast `') && a.msg.ends_with(' to struct')
	b_is_cast_to_struct := b.msg.starts_with('cannot cast `') && b.msg.ends_with(' to struct')
	a_is_sum_type_cast := a.msg.contains(' sum type value to `')
	b_is_sum_type_cast := b.msg.contains(' sum type value to `')
	if a.node == b.node && a_is_cast_to_struct && b_is_sum_type_cast {
		return -1
	}
	if a.node == b.node && b_is_cast_to_struct && a_is_sum_type_cast {
		return 1
	}
	a_is_sumtype_string_cast := a.msg.starts_with('cannot cast sumtype `')
	b_is_sumtype_string_cast := b.msg.starts_with('cannot cast sumtype `')
	if a.node == b.node && a_is_sumtype_string_cast && b_is_sum_type_cast {
		return -1
	}
	if a.node == b.node && b_is_sumtype_string_cast && a_is_sum_type_cast {
		return 1
	}
	a_is_cast_into_sumtype := a.msg.starts_with('cannot cast `') && a.msg.ends_with(' to `SumType`')
	b_is_cast_into_sumtype := b.msg.starts_with('cannot cast `') && b.msg.ends_with(' to `SumType`')
	a_is_cast_from_sumtype := a.msg.starts_with('cannot cast `SumType` to `')
	b_is_cast_from_sumtype := b.msg.starts_with('cannot cast `SumType` to `')
	if a.file == b.file && a_is_cast_into_sumtype && b_is_cast_from_sumtype {
		return -1
	}
	if a.file == b.file && b_is_cast_into_sumtype && a_is_cast_from_sumtype {
		return 1
	}
	a_is_empty_or_block := a.msg == 'expression requires a non empty `or {}` block'
	b_is_empty_or_block := b.msg == 'expression requires a non empty `or {}` block'
	a_is_void_branch_tail := a.msg == 'the final expression in `if` or `match`, must have a value of a non-void type'
	b_is_void_branch_tail := b.msg == 'the final expression in `if` or `match`, must have a value of a non-void type'
	a_is_void_multi_return := a.msg == 'type `void` cannot be used in multi-return'
	b_is_void_multi_return := b.msg == 'type `void` cannot be used in multi-return'
	if a.file == b.file && a_is_empty_or_block && b_is_void_branch_tail {
		return -1
	}
	if a.file == b.file && b_is_empty_or_block && a_is_void_branch_tail {
		return 1
	}
	if a.file == b.file && a.pos.offset == b.pos.offset && a_is_void_multi_return
		&& b_is_void_branch_tail {
		return -1
	}
	if a.file == b.file && a.pos.offset == b.pos.offset && b_is_void_multi_return
		&& a_is_void_branch_tail {
		return 1
	}
	a_is_infix_mismatch := a.msg.starts_with('mismatched types `')
	b_is_infix_mismatch := b.msg.starts_with('mismatched types `')
	a_is_infix_rhs := a.msg.starts_with('infix expr: cannot use `')
	b_is_infix_rhs := b.msg.starts_with('infix expr: cannot use `')
	a_is_option_infix_unwrap := a.msg.ends_with('unwrap the option first')
	b_is_option_infix_unwrap := b.msg.ends_with('unwrap the option first')
	a_is_or_block_default := a.msg.starts_with('`or` block must provide a default value')
	b_is_or_block_default := b.msg.starts_with('`or` block must provide a default value')
	a_infix_error_order := if a_is_infix_mismatch {
		1
	} else if a_is_option_infix_unwrap {
		2
	} else if a_is_infix_rhs {
		3
	} else if a_is_or_block_default {
		4
	} else {
		0
	}
	b_infix_error_order := if b_is_infix_mismatch {
		1
	} else if b_is_option_infix_unwrap {
		2
	} else if b_is_infix_rhs {
		3
	} else if b_is_or_block_default {
		4
	} else {
		0
	}
	if a.pos.id == b.pos.id && a.pos.offset == b.pos.offset && a_infix_error_order > 0
		&& b_infix_error_order > 0 && a_infix_error_order != b_infix_error_order {
		return a_infix_error_order - b_infix_error_order
	}
	a_is_multi_return_operand := a.msg.starts_with('invalid number of operand for `')
	b_is_multi_return_operand := b.msg.starts_with('invalid number of operand for `')
	a_is_none_operand := a.msg.starts_with('invalid operator `') && a.msg.ends_with(' to `none` and `none`')
	b_is_none_operand := b.msg.starts_with('invalid operator `') && b.msg.ends_with(' to `none` and `none`')
	a_is_primary_infix_operand := a_is_multi_return_operand || a_is_none_operand
	b_is_primary_infix_operand := b_is_multi_return_operand || b_is_none_operand
	if a.pos.id == b.pos.id && a.pos.offset < b.pos.end && b.pos.offset < a.pos.end
		&& a_is_primary_infix_operand != b_is_primary_infix_operand {
		return if a_is_primary_infix_operand { -1 } else { 1 }
	}
	if a.node == b.node && a_is_infix_mismatch && b_is_infix_rhs {
		return -1
	}
	if a.node == b.node && b_is_infix_mismatch && a_is_infix_rhs {
		return 1
	}
	if a.pos.id == b.pos.id && a.pos.offset <= b.pos.offset && a.pos.end >= b.pos.end
		&& a_is_infix_mismatch && b_is_option_infix_unwrap {
		return -1
	}
	if a.pos.id == b.pos.id && b.pos.offset <= a.pos.offset && b.pos.end >= a.pos.end
		&& b_is_infix_mismatch && a_is_option_infix_unwrap {
		return 1
	}
	a_is_invalid_operator := a.msg.starts_with('invalid operator `')
	b_is_invalid_operator := b.msg.starts_with('invalid operator `')
	a_is_pointer_infix := a.msg.starts_with('infix `')
		&& a.msg.ends_with(' is not defined for pointer values')
	b_is_pointer_infix := b.msg.starts_with('infix `')
		&& b.msg.ends_with(' is not defined for pointer values')
	if a.node == b.node && a_is_invalid_operator && b_is_pointer_infix {
		return -1
	}
	if a.node == b.node && b_is_invalid_operator && a_is_pointer_infix {
		return 1
	}
	a_array_init_order := if a.msg.ends_with(' as initializer') {
		1
	} else if a.msg.ends_with(' as length') {
		2
	} else if a.msg.ends_with(' as capacity') {
		3
	} else {
		0
	}
	b_array_init_order := if b.msg.ends_with(' as initializer') {
		1
	} else if b.msg.ends_with(' as length') {
		2
	} else if b.msg.ends_with(' as capacity') {
		3
	} else {
		0
	}
	if a.node == b.node && a_array_init_order > 0 && b_array_init_order > 0
		&& a_array_init_order != b_array_init_order {
		return a_array_init_order - b_array_init_order
	}
	a_is_array_compare_callback_param := a.msg.contains(' callback function parameter `')
	b_is_array_compare_callback_param := b.msg.contains(' callback function parameter `')
	if a.file == b.file && a_is_array_compare_callback_param != b_is_array_compare_callback_param {
		return if a_is_array_compare_callback_param { -1 } else { 1 }
	}
	a_is_invalid_sort_arg := a.msg.starts_with('`.sort()` can only use `a` or `b`')
	b_is_invalid_sort_arg := b.msg.starts_with('`.sort()` can only use `a` or `b`')
	a_is_sort_undefined_ident := a.msg.starts_with('undefined ident:')
	b_is_sort_undefined_ident := b.msg.starts_with('undefined ident:')
	if a.file == b.file && a_is_invalid_sort_arg && b_is_sort_undefined_ident {
		return -1
	}
	if a.file == b.file && b_is_invalid_sort_arg && a_is_sort_undefined_ident {
		return 1
	}
	a_is_sort_call_receiver := a.msg.starts_with('the `sort()` method can be called only on mutable receivers')
	b_is_sort_call_receiver := b.msg.starts_with('the `sort()` method can be called only on mutable receivers')
	a_is_mut_expression := a.msg == 'cannot pass expression as `mut`'
	b_is_mut_expression := b.msg == 'cannot pass expression as `mut`'
	if a.file == b.file && a_is_sort_call_receiver && b_is_mut_expression {
		return -1
	}
	if a.file == b.file && b_is_sort_call_receiver && a_is_mut_expression {
		return 1
	}
	a_is_missing_mut_arg := (a.msg.starts_with('function `') || a.msg.starts_with('method `'))
		&& a.msg.contains(' is `mut`, so use `mut ')
	b_is_missing_mut_arg := (b.msg.starts_with('function `') || b.msg.starts_with('method `'))
		&& b.msg.contains(' is `mut`, so use `mut ')
	a_is_call_arg_type_mismatch := a.msg.starts_with('cannot use `')
		&& a.msg.contains(' in argument ')
	b_is_call_arg_type_mismatch := b.msg.starts_with('cannot use `')
		&& b.msg.contains(' in argument ')
	if a.node == b.node && a_is_missing_mut_arg && b_is_call_arg_type_mismatch {
		return -1
	}
	if a.node == b.node && b_is_missing_mut_arg && a_is_call_arg_type_mismatch {
		return 1
	}
	a_is_unneeded_mut_arg := a.msg.ends_with(' is not `mut`, `mut` is not needed`')
	b_is_unneeded_mut_arg := b.msg.ends_with(' is not `mut`, `mut` is not needed`')
	a_is_invalid_mut_expr := a.msg == 'array literal can not be modified' || a_is_mut_expression
	b_is_invalid_mut_expr := b.msg == 'array literal can not be modified' || b_is_mut_expression
	if a.node == b.node && a_is_invalid_mut_expr && b_is_unneeded_mut_arg {
		return -1
	}
	if a.node == b.node && b_is_invalid_mut_expr && a_is_unneeded_mut_arg {
		return 1
	}
	a_is_array_append_expr := a.msg == 'array append cannot be used in an expression'
	b_is_array_append_expr := b.msg == 'array append cannot be used in an expression'
	a_is_array_literal_mutation := a.msg == 'array literal can not be modified'
	b_is_array_literal_mutation := b.msg == 'array literal can not be modified'
	if a.file == b.file && a_is_array_append_expr && b_is_array_literal_mutation {
		return -1
	}
	if a.file == b.file && b_is_array_append_expr && a_is_array_literal_mutation {
		return 1
	}
	a_is_mutable_const_reference := a.msg.starts_with('cannot have mutable reference to const `')
	b_is_mutable_const_reference := b.msg.starts_with('cannot have mutable reference to const `')
	a_is_immutable_reference := a.msg.contains(' is immutable, cannot have a mutable reference to it')
	b_is_immutable_reference := b.msg.contains(' is immutable, cannot have a mutable reference to it')
	if a.node == b.node && a_is_mutable_const_reference && b_is_immutable_reference {
		return -1
	}
	if a.node == b.node && b_is_mutable_const_reference && a_is_immutable_reference {
		return 1
	}
	a_is_anon_param_semantic := a.msg == 'use `_` to name an unused parameter'
		|| a.msg.contains('must be explicitly listed as inherited variable to be used inside a closure')
		|| a.msg.ends_with(' used as value')
	b_is_anon_param_semantic := b.msg == 'use `_` to name an unused parameter'
		|| b.msg.contains('must be explicitly listed as inherited variable to be used inside a closure')
		|| b.msg.ends_with(' used as value')
	a_is_anon_param_followup := a.msg.starts_with('unknown type `')
		|| (a.msg.starts_with('cannot use `') && a.msg.contains(' in argument '))
	b_is_anon_param_followup := b.msg.starts_with('unknown type `')
		|| (b.msg.starts_with('cannot use `') && b.msg.contains(' in argument '))
	if a.file == b.file && a_is_anon_param_semantic && b_is_anon_param_followup {
		return -1
	}
	if a.file == b.file && b_is_anon_param_semantic && a_is_anon_param_followup {
		return 1
	}
	a_is_compound_operand := (a.msg.starts_with('operator ')
		&& a.msg.contains(' not defined on right operand')) || a.msg.starts_with('invalid right operand:')
	b_is_compound_operand := (b.msg.starts_with('operator ')
		&& b.msg.contains(' not defined on right operand')) || b.msg.starts_with('invalid right operand:')
	a_is_assignment_infix_mismatch := a.msg.starts_with('mismatched types `')
	b_is_assignment_infix_mismatch := b.msg.starts_with('mismatched types `')
	a_is_assignment_type_mismatch := a.msg.starts_with('cannot assign to `')
	b_is_assignment_type_mismatch := b.msg.starts_with('cannot assign to `')
	if a.node == b.node && a_is_assignment_infix_mismatch && b_is_assignment_type_mismatch {
		return -1
	}
	if a.node == b.node && b_is_assignment_infix_mismatch && a_is_assignment_type_mismatch {
		return 1
	}
	if a.pos.id == b.pos.id && a.pos.offset == b.pos.offset && a_is_compound_operand
		&& b_is_assignment_type_mismatch {
		return -1
	}
	if a.pos.id == b.pos.id && a.pos.offset == b.pos.offset && b_is_compound_operand
		&& a_is_assignment_type_mismatch {
		return 1
	}
	a_is_deref_unsafe := a.msg.starts_with('modifying variables via dereferencing')
	b_is_deref_unsafe := b.msg.starts_with('modifying variables via dereferencing')
	a_is_deref_assignment := a.msg.starts_with('cannot assign to `*')
	b_is_deref_assignment := b.msg.starts_with('cannot assign to `*')
	if a.file == b.file && a_is_deref_unsafe && b_is_deref_assignment {
		return -1
	}
	if a.file == b.file && b_is_deref_unsafe && a_is_deref_assignment {
		return 1
	}
	a_is_missing_anon_generic := a.msg.starts_with('Add the generic type `')
	b_is_missing_anon_generic := b.msg.starts_with('Add the generic type `')
	a_is_invalid_comptime_for_type := a.msg.starts_with('\$for expects a type name or variable name')
	b_is_invalid_comptime_for_type := b.msg.starts_with('\$for expects a type name or variable name')
	if a.file == b.file && a_is_missing_anon_generic && b_is_invalid_comptime_for_type {
		return -1
	}
	if a.file == b.file && b_is_missing_anon_generic && a_is_invalid_comptime_for_type {
		return 1
	}
	a_is_generic_arg_count := a.msg.starts_with('expected ')
		&& a.msg.contains(' generic parameter')
	b_is_generic_arg_count := b.msg.starts_with('expected ')
		&& b.msg.contains(' generic parameter')
	a_is_value_arg_count := a.msg.starts_with('expected ') && a.msg.contains(' argument')
	b_is_value_arg_count := b.msg.starts_with('expected ') && b.msg.contains(' argument')
	if a.node == b.node && a_is_generic_arg_count && b_is_value_arg_count {
		return -1
	}
	if a.node == b.node && b_is_generic_arg_count && a_is_value_arg_count {
		return 1
	}
	a_is_no_arg_method := a.msg.ends_with('does not have any arguments')
	b_is_no_arg_method := b.msg.ends_with('does not have any arguments')
	a_is_immutable_receiver := a.msg.contains('is immutable, declare it with `mut`')
	b_is_immutable_receiver := b.msg.contains('is immutable, declare it with `mut`')
	if a.file == b.file && a_is_no_arg_method && b_is_immutable_receiver {
		return -1
	}
	if a.file == b.file && b_is_no_arg_method && a_is_immutable_receiver {
		return 1
	}
	a_is_immutable_field := a.msg.starts_with('field `') && a.msg.contains(' is immutable')
	b_is_immutable_field := b.msg.starts_with('field `') && b.msg.contains(' is immutable')
	a_is_immutable_binding := a.msg.starts_with('`')
		&& a.msg.contains('` is immutable, declare it with `mut`')
	b_is_immutable_binding := b.msg.starts_with('`')
		&& b.msg.contains('` is immutable, declare it with `mut`')
	nearby_positions := a.pos.id == b.pos.id && a.pos.offset - b.pos.offset < 64
		&& b.pos.offset - a.pos.offset < 64
	if nearby_positions && a_is_immutable_field && b_is_immutable_binding {
		return -1
	}
	if nearby_positions && b_is_immutable_field && a_is_immutable_binding {
		return 1
	}
	a_is_c_string_buffer_conversion := a.msg.starts_with('to convert a C string buffer pointer')
	b_is_c_string_buffer_conversion := b.msg.starts_with('to convert a C string buffer pointer')
	a_is_pointer_string_cast := a.msg.starts_with('cannot cast pointer type ')
		&& a.msg.contains(' to string')
	b_is_pointer_string_cast := b.msg.starts_with('cannot cast pointer type ')
		&& b.msg.contains(' to string')
	if a_is_c_string_buffer_conversion && b_is_pointer_string_cast {
		return -1
	}
	if b_is_c_string_buffer_conversion && a_is_pointer_string_cast {
		return 1
	}
	a_is_option_result_split := a.msg.starts_with('Option and Result types have been split')
	b_is_option_result_split := b.msg.starts_with('Option and Result types have been split')
	a_is_none_result_mismatch := a.msg.starts_with('cannot use `none` as Result type')
	b_is_none_result_mismatch := b.msg.starts_with('cannot use `none` as Result type')
	if a_is_option_result_split && b_is_none_result_mismatch {
		return -1
	}
	if b_is_option_result_split && a_is_none_result_mismatch {
		return 1
	}
	a_is_option_array_push := a.msg == 'cannot push to Option array that was not unwrapped first'
	b_is_option_array_push := b.msg == 'cannot push to Option array that was not unwrapped first'
	a_is_option_array_unwrap := a.msg.contains('cannot be used as `[]')
		&& a.msg.ends_with('unwrap the option first')
	b_is_option_array_unwrap := b.msg.contains('cannot be used as `[]')
		&& b.msg.ends_with('unwrap the option first')
	if (a_is_option_array_push || a_is_option_array_unwrap)
		&& (b_is_option_array_push || b_is_option_array_unwrap) {
		if a.pos.id != b.pos.id {
			return a.pos.id - b.pos.id
		}
		if a.pos.offset != b.pos.offset {
			return a.pos.offset - b.pos.offset
		}
		if a_is_option_array_push != b_is_option_array_push {
			return if a_is_option_array_push { -1 } else { 1 }
		}
	}
	a_is_option_index_unwrap := a.msg.starts_with('type `?')
		&& a.msg.contains(' is an Option, it must be unwrapped first; use `')
	b_is_option_index_unwrap := b.msg.starts_with('type `?')
		&& b.msg.contains(' is an Option, it must be unwrapped first; use `')
	a_is_option_field_unwrap := a.msg.starts_with('field `')
		&& a.msg.ends_with(' is an Option, so it should have either an `or {}` block, or `?` at the end')
	b_is_option_field_unwrap := b.msg.starts_with('field `')
		&& b.msg.ends_with(' is an Option, so it should have either an `or {}` block, or `?` at the end')
	if a.node == b.node && a_is_option_index_unwrap && b_is_option_field_unwrap {
		return -1
	}
	if a.node == b.node && b_is_option_index_unwrap && a_is_option_field_unwrap {
		return 1
	}
	a_is_bare_generic_fntype_decl := a.msg.starts_with('generic function `')
		&& a.msg.contains(' in fn declaration must specify the generic type names')
	b_is_bare_generic_fntype_decl := b.msg.starts_with('generic function `')
		&& b.msg.contains(' in fn declaration must specify the generic type names')
	if a_is_bare_generic_fntype_decl != b_is_bare_generic_fntype_decl {
		return if a_is_bare_generic_fntype_decl { 1 } else { -1 }
	}
	a_is_print_void := a.msg.contains('can not print void expressions')
	b_is_print_void := b.msg.contains('can not print void expressions')
	a_is_undefined_ident := a.msg.starts_with('undefined ident:')
	b_is_undefined_ident := b.msg.starts_with('undefined ident:')
	a_is_boolean_operand := (a.msg.starts_with('left operand for `')
		|| a.msg.starts_with('right operand for `')) && a.msg.ends_with(' is not a boolean')
	b_is_boolean_operand := (b.msg.starts_with('left operand for `')
		|| b.msg.starts_with('right operand for `')) && b.msg.ends_with(' is not a boolean')
	if a.file == b.file && a_is_undefined_ident && b_is_boolean_operand {
		return -1
	}
	if a.file == b.file && b_is_undefined_ident && a_is_boolean_operand {
		return 1
	}
	if a_is_print_void && b_is_undefined_ident {
		return -1
	}
	if b_is_print_void && a_is_undefined_ident {
		return 1
	}
	a_is_test_signature := a.msg.starts_with('test functions should ')
	b_is_test_signature := b.msg.starts_with('test functions should ')
	a_is_missing_return := a.msg.starts_with('missing return at end of function `')
	b_is_missing_return := b.msg.starts_with('missing return at end of function `')
	if a.node == b.node && a_is_test_signature && b_is_missing_return {
		return -1
	}
	if a.node == b.node && b_is_test_signature && a_is_missing_return {
		return 1
	}
	a_is_unknown_asm_register := a.msg.starts_with('unknown register `')
		|| a.msg.starts_with('unknown clobbered register `')
	b_is_unknown_asm_register := b.msg.starts_with('unknown register `')
		|| b.msg.starts_with('unknown clobbered register `')
	if a.node == b.node && a_is_unknown_asm_register && b_is_unknown_asm_register
		&& a.pos.offset != b.pos.offset {
		return a.pos.offset - b.pos.offset
	}
	if a.node == b.node {
		if a_case := duplicate_match_case_int(a.msg) {
			if b_case := duplicate_match_case_int(b.msg) {
				if a_case != b_case {
					return a_case - b_case
				}
			}
		}
		a_is_nonconstant_array_bound := a.msg.starts_with('non-constant array bound `')
		b_is_nonconstant_array_bound := b.msg.starts_with('non-constant array bound `')
		a_is_invalid_fixed_size := a.msg.starts_with('fixed size cannot be zero or negative')
		b_is_invalid_fixed_size := b.msg.starts_with('fixed size cannot be zero or negative')
		if a_is_nonconstant_array_bound && b_is_invalid_fixed_size {
			return -1
		}
		if b_is_nonconstant_array_bound && a_is_invalid_fixed_size {
			return 1
		}
	}
	if a.node != b.node {
		return int(a.node) - int(b.node)
	}
	if a.kind != b.kind {
		return int(a.kind) - int(b.kind)
	}
	if a.msg < b.msg {
		return -1
	}
	if a.msg > b.msg {
		return 1
	}
	return 0
}

fn decl_assign_lhs_diagnostic_order(message string) int {
	return match message {
		'parentheses are not supported on the left side of `:=`' { 1 }
		'modifying variables via dereferencing can only be done in `unsafe` blocks' { 2 }
		'non-name on the left side of `:=`' { 3 }
		else { 0 }
	}
}

fn orm_connection_method_diagnostic_order(message string) int {
	if !message.ends_with(' of interface `orm.Connection`') {
		return 0
	}
	method := message.all_after("doesn't implement method `").all_before('`')
	return match method {
		'select' { 1 }
		'insert' { 2 }
		'update' { 3 }
		'delete' { 4 }
		'create' { 5 }
		'drop' { 6 }
		'last_id' { 7 }
		'execute' { 8 }
		else { 0 }
	}
}

fn duplicate_match_case_int(message string) ?int {
	prefix := 'match case `'
	if !message.starts_with(prefix) {
		return none
	}
	end := message.index_after('`', prefix.len) or { return none }
	value := message[prefix.len..end]
	if value.len == 0 {
		return none
	}
	mut start := 0
	if value[0] == `-` {
		if value.len == 1 {
			return none
		}
		start = 1
	}
	for i in start .. value.len {
		if !value[i].is_digit() {
			return none
		}
	}
	return value.int()
}

fn type_errors_equal(a TypeError, b TypeError) bool {
	if a.node == b.node && a.kind == b.kind && a.msg == b.msg
		&& (is_inline_asm_instruction_error(a.msg)
			|| a.msg.starts_with('cannot embed non-struct `')) {
		return a.pos == b.pos
	}
	return a.node == b.node && a.kind == b.kind && a.msg == b.msg
}

fn is_inline_asm_instruction_error(message string) bool {
	return message.contains('structured `intel`') || message.contains('`raw intel` block')
}

// parallel_check_jobs_for_cost bounds `n_jobs` by the work of `items`: each
// worker costs a copy of the checker and a merge, which a few small bodies do
// not pay back. A program that costs less than min_parallel_check_job_cost gets
// one job: the serial check.
fn parallel_check_jobs_for_cost(n_jobs int, items []CheckWorkItem) int {
	mut total_cost := i64(0)
	for item in items {
		total_cost += item.cost
	}
	by_cost := total_cost / min_parallel_check_job_cost
	return if by_cost < i64(n_jobs) { int_max(int(by_cost), 1) } else { n_jobs }
}

fn check_job_count(n_runtime_jobs int, n_items int) int {
	if n_runtime_jobs <= 0 || n_items <= 0 {
		return 0
	}
	mut n := n_runtime_jobs
	if n > max_parallel_check_jobs {
		n = max_parallel_check_jobs
	}
	if n > n_items {
		n = n_items
	}
	return n
}

fn split_check_items(items []CheckWorkItem, n int) [][]CheckWorkItem {
	mut buckets := [][]CheckWorkItem{len: n, init: []CheckWorkItem{}}
	mut loads := []i64{len: n}
	if n > 1 && check_master_bias_pct != 0 {
		// A negative bias preloads bucket 0, causing the greedy splitter to assign
		// it less body work than the helpers.
		mut total := i64(0)
		for it in items {
			total += i64(it.cost) + 1
		}
		loads[0] = -total * check_master_bias_pct / i64(100 * n)
	}
	// Sort compact (rank, index) pairs instead of whole work items. The sort is
	// stable, so the assignment order is exactly that of sorting the items.
	mut ranked := []CheckItemRank{cap: items.len}
	for i, it in items {
		ranked << CheckItemRank{
			rank: it.rank
			idx:  i
		}
	}
	ranked.sort(a.rank > b.rank)
	mut least_loaded := []int{len: n, init: index}
	restore_check_load_heap(mut least_loaded, loads)
	mut bucket_of := []int{len: items.len}
	for r in ranked {
		best := least_loaded[0]
		bucket_of[r.idx] = best
		loads[best] += i64(items[r.idx].cost) + 1
		restore_check_load_heap(mut least_loaded, loads)
	}
	mut strictly_ordered := true
	for i in 1 .. items.len {
		if items[i].fn_idx <= items[i - 1].fn_idx {
			strictly_ordered = false
			break
		}
	}
	if strictly_ordered {
		// Filling the buckets in source order already sorts each one by fn_idx.
		for i, it in items {
			buckets[bucket_of[i]] << it
		}
		return buckets
	}
	for r in ranked {
		buckets[bucket_of[r.idx]] << items[r.idx]
	}
	for mut bucket in buckets {
		bucket.sort(a.fn_idx < b.fn_idx)
	}
	return buckets
}

struct CheckItemRank {
	rank i64
	idx  int
}

// Only the root's load changes. Break equal-load ties by bucket index, exactly
// as the original linear search, so scheduling and merge order stay unchanged.
@[direct_array_access]
fn restore_check_load_heap(mut order []int, loads []i64) {
	if order.len < 2 {
		return
	}
	root := order[0]
	mut parent := 0
	for parent * 2 + 1 < order.len {
		mut child := parent * 2 + 1
		right := child + 1
		if right < order.len && (loads[order[right]] < loads[order[child]]
			|| (loads[order[right]] == loads[order[child]] && order[right] < order[child])) {
			child = right
		}
		if loads[root] < loads[order[child]]
			|| (loads[root] == loads[order[child]] && root < order[child]) {
			break
		}
		order[parent] = order[child]
		parent = child
	}
	order[parent] = root
}

// merge_own_sparse_caches replays the master's out-of-range cache writes
// (parked in its sparse maps while it checked its own chunk under the range
// discipline) into the shared node-indexed arrays, restoring the state the old
// serial flow produced with direct writes.
fn (mut tc TypeChecker) merge_own_sparse_caches() {
	for idx, name in tc.sparse_resolved_call_names {
		tc.resolved_call_names[idx] = cached_name(name)
		tc.resolved_call_set[idx] = true
		tc.note_check_tail_write(idx)
	}
	for idx, _ in tc.sparse_statement_nodes {
		tc.statement_nodes[idx] = true
	}
	for idx, typ in tc.sparse_expr_type_values {
		tc.invalidate_checked_type_id(idx)
		tc.expr_type_values[idx] = tc.intern_type_reference(typ)
		tc.expr_type_set[idx] = true
		tc.note_check_tail_write(idx)
	}
	tc.sparse_resolved_call_names.clear()
	tc.sparse_statement_nodes.clear()
	tc.sparse_expr_type_values.clear()
	tc.sparse_checking_nodes.clear()
}

fn (mut tc TypeChecker) check_fn_items_serial(items []CheckWorkItem) {
	if isnil(tc.body_resolve_memo) {
		tc.body_resolve_memo = &BodyResolveMemo{}
	}
	mut memo := tc.body_resolve_memo
	if items.len > 0 {
		// This context stays in the batch's arena. Direct/concrete checks and
		// checker forks receive fresh contexts instead of inheriting its storage.
		mut reusable_context := new_function_check_context()
		// So does the smartcast key filter, which is only armed here.
		mut smartcast_keys := &SmartcastKeyFilter{}
		for it in items {
			node := tc.a.nodes[it.fn_idx]
			tc.check_range_lo = it.range_lo
			tc.check_range_hi = it.fn_idx
			memo.begin(it.range_lo, it.fn_idx)
			smartcast_keys.arm(it.range_lo, it.fn_idx)
			tc.smartcast_key_filter = smartcast_keys
			tc.check_fn_decl_semantics_with_context(it.fn_idx, node, it.file, it.module,
				mut reusable_context)
			reusable_context.reset_for_sibling_check()
			if tc.capture_items {
				tc.item_marks << IncrementalItemMark{
					fn_idx:  it.fn_idx
					errors:  tc.errors.len
					notices: tc.notices.len
					pending: tc.pending_ierror_errors.len
				}
			}
		}
	}
	memo.active = false
	tc.smartcast_key_filter = unsafe { nil }
	tc.check_range_lo = -1
	tc.check_range_hi = -1
}

// check_concrete_fn_semantics validates a concrete generic function clone before
// the transformer lowers its body. The clone retains source positions, so errors use
// the normal checker renderer instead of positionless transform diagnostics.
pub fn (mut tc TypeChecker) check_concrete_fn_semantics(fn_idx int, file string, module_name string) {
	tc.extend_node_caches(tc.a.nodes.len)
	if fn_idx < 0 || fn_idx >= tc.a.nodes.len {
		return
	}
	node := tc.a.nodes[fn_idx]
	if node.kind != .fn_decl {
		return
	}
	tc.selected_file_called_fns[checker_qualified_fn_name(module_name, node.value)] = true
	tc.check_fn_decl_semantics(fn_idx, node, file, module_name)
}

// check_concrete_instance_members checks a concrete clone of one of the
// program's generic functions for what only its concrete types decide: a field,
// a method or an operator that such a type lacks, as when `show(1)` reads
// `x.name` or `add(1)` adds a string to `a`, a returned name or field of
// another type than the function returns, as when `is_set(1)` returns `x` from
// a `fn is_set[T](x T) bool`, a passed name or field of another type than its
// parameter, as when `label(mut app)` passes a `bool` `app.flag` to a `string`
// (see call_arg_is_judged_in_clone), an array or map whose elements are stored
// differently from the one it is used or cast as, as when `to_bytes([1, 2])`
// returns `[]u8(a)` for an `a []int` (see is_container_layout_error), and an
// `if x := a` guard whose `a` is declared neither as an option nor as a result,
// as when `h(User{})` guards its `a T` (see is_concrete_if_guard_error). Every
// other error and warning of the clone is dropped: checked before the clone is
// lowered, only these are reliable outside checker fixtures, where many valid
// generic programs would fail. `args`
// are source-spelling IDs of the types of the instance: the clone spells an
// alias among them by its base type, and a member of the alias is none of its base (see
// member_of_an_alias_argument).
pub fn (mut tc TypeChecker) check_concrete_instance_members(fn_idx int, file string, module_name string, args []u32) {
	errors_start := tc.errors.len
	notices_start := tc.notices.len
	// The clone was appended after the parent index was built; without its edges
	// every parent query of the check scans the whole tree.
	if tc.concrete_parents_indexed == 0 {
		tc.refresh_rewritten_parent_index(tc.a)
	} else {
		tc.index_rewritten_parents_after(tc.concrete_parents_indexed)
	}
	tc.concrete_parents_indexed = tc.a.nodes.len
	tc.concrete_guard_options = map[flat.NodeId]bool{}
	tc.checking_concrete_members = true
	tc.check_concrete_fn_semantics(fn_idx, file, module_name)
	tc.checking_concrete_members = false
	mut kept := []TypeError{}
	for err in tc.errors[errors_start..] {
		if (is_concrete_member_error(err.msg) && !tc.member_of_an_alias_argument(err.msg, args))
			|| (is_concrete_operator_error(err.msg) && tc.operator_operands_are_plain(err.node))
			|| (is_concrete_return_error(err) && tc.operand_is_plain(err.node)
				&& !tc.value_is_type_tested(err.node, fn_idx)
				&& tc.locals_have_plain_initializers(err.node, fn_idx, 0))
			|| (is_concrete_call_arg_error(err) && tc.call_arg_is_judged_in_clone(err, fn_idx))
			|| is_concrete_immutability_error(err.msg)
			|| (is_concrete_call_count_error(err.msg)
				&& tc.clone_call_callee_has_checked_arity(err.node, fn_idx))
			|| (is_concrete_if_guard_error(err.msg) && tc.operand_is_plain(err.node)
				&& !tc.concrete_guard_options[err.node])
			|| is_concrete_non_exhaustive_error(err)
			|| tc.is_container_layout_error(err.msg)
			|| tc.is_container_type_error(err.msg) {
			kept << err
		}
	}
	tc.errors.trim(errors_start)
	tc.errors << kept
	tc.notices.trim(notices_start)
	tc.concrete_guard_options = map[flat.NodeId]bool{}
}

// member_of_an_alias_argument reports whether the member error `msg` names the
// base type of an alias among the types `args` of an instance, and a member
// that the alias has: `el.val.pack()` of an `Elm[Octet]`, where the clone
// spells `Octet` as `string` and `pack` is a method of `Octet`.
fn (tc &TypeChecker) member_of_an_alias_argument(msg string, args []u32) bool {
	type_name, member := concrete_member_error_parts(msg) or { return false }
	for arg in args {
		typ := unwrap_pointer(tc.parse_type(arg))
		// The base spelling is built before the probe, so a name that only it
		// interns still matches.
		if typ is Alias && source_type_id_is_name(unalias_type(typ).source_type_id(), type_name)
			&& tc.alias_declares_method(typ, member) {
			return true
		}
	}
	return false
}

// concrete_member_error_parts returns the type and the member that the member
// error `msg` names (see is_concrete_member_error): `string` and `pack` for
// "unknown method or field: `string.pack`", `User` and `nme` for "type `User`
// has no field named `nme`.".
fn concrete_member_error_parts(msg string) ?(string, string) {
	if msg.starts_with('unknown method or field: `') {
		named := msg.all_after('`').all_before('`')
		dot := named.last_index_u8(`.`)
		if dot <= 0 || dot == named.len - 1 {
			return none
		}
		return named[..dot], named[dot + 1..]
	}
	quoted := msg.split('`')
	if quoted.len < 4 {
		return none
	}
	return quoted[1], quoted[3]
}

// is_concrete_member_error reports whether `msg` says that a concrete type
// lacks a field or a method. A `voidptr` receiver is a type the clone did not
// resolve, not one the program uses.
fn is_concrete_member_error(msg string) bool {
	if msg.starts_with('`voidptr`') || msg.contains('`voidptr.') {
		return false
	}
	return msg.contains(' has no property `') || msg.contains(' has no field named `')
		|| msg.contains(' has no field or method `')
		|| msg.starts_with('unknown method or field: `')
}

// is_concrete_operator_error reports whether `msg` says that a concrete type
// lacks an operator, as `int + string` does. A `voidptr` in it is a type the
// clone did not resolve.
fn is_concrete_operator_error(msg string) bool {
	if msg.contains('`voidptr`') {
		return false
	}
	return msg.starts_with('operator `') || msg.starts_with('undefined operation `')
		|| msg.starts_with('infix expr: cannot use `')
}

// is_concrete_return_error reports whether `err` says that a returned value has
// another type than its function returns. Only a plain value (see
// operand_is_plain) is reported for an instance: a clone types those with its
// concrete types, where the result of a call or a literal of a type parameter
// can still have the type of the open body (`return f()` in a closure, or
// `return T{}` for a map alias). Returned locals must also have plain
// initializers (see locals_have_plain_initializers): the clone types a local fn
// literal as its return type. A `voidptr` is a type the clone did not resolve.
fn is_concrete_return_error(err TypeError) bool {
	return err.kind == .return_mismatch && err.msg.starts_with('cannot use `')
		&& err.msg.ends_with('` in return argument') && !err.msg.contains('`voidptr`')
}

// is_concrete_call_arg_error reports whether `err` says that an argument of a
// call has another type than its parameter. As for returns, only a plain
// argument (see operand_is_plain) is reported for an instance, and a `voidptr`
// in it is a type the clone did not resolve.
fn is_concrete_call_arg_error(err TypeError) bool {
	return err.kind == .call_arg_mismatch && err.msg.starts_with('cannot use `')
		&& err.msg.contains(' in argument ') && !err.msg.contains('`voidptr`')
}

// clone_call_callee_has_checked_arity reports whether the callee of the call
// `call_id` in the clone `fn_idx` has the arity a count error judges: a
// method, a function, or a function parameter. A local holding a capturing
// closure does not: the clone counts its captures as parameters while the
// call passes none, as `read()` does for `read := fn [model] [M]() string`.
fn (tc &TypeChecker) clone_call_callee_has_checked_arity(call_id flat.NodeId, fn_idx int) bool {
	if !tc.valid_node_id(call_id) || !tc.valid_node_id(flat.NodeId(fn_idx)) {
		return false
	}
	call := tc.a.nodes[int(call_id)]
	if call.children_count == 0 {
		return false
	}
	mut callee_id := tc.a.child(&call, 0)
	mut callee := tc.a.node(callee_id)
	if callee.kind == .index && callee.children_count > 0 {
		callee_id = tc.a.child(callee, 0)
		callee = tc.a.node(callee_id)
	}
	if callee.kind == .selector {
		return true
	}
	if callee.kind != .ident || callee.value.len == 0 {
		return false
	}
	return !tc.clone_local_holds_capturing_closure(flat.NodeId(fn_idx), callee.value)
}

// clone_local_holds_capturing_closure reports whether the clone `fn_idx`
// declares the local `name` with a capturing closure, `read := fn [x] ...`,
// or with another local that holds one, `alias := read`. The clone counts the
// captures of the closure as parameters while the call passes none, so either
// spelling calls with fewer arguments than the clone sees.
fn (tc &TypeChecker) clone_local_holds_capturing_closure(fn_idx flat.NodeId, name string) bool {
	if !tc.valid_node_id(fn_idx) {
		return false
	}
	mut direct := map[string]bool{}
	mut alias_sources := map[string][]string{}
	mut stack := [fn_idx]
	for stack.len > 0 {
		node := tc.a.node(stack.pop())
		if (node.kind == .decl_assign || node.kind == .assign) && node.children_count == 2 {
			lhs := tc.a.child_node(node, 0)
			rhs := tc.a.child_node(node, 1)
			if lhs.kind == .ident && lhs.value.len > 0 {
				if tc.capturing_closure_value(rhs) {
					direct[lhs.value] = true
				} else {
					mut current := rhs
					for current.kind in [.paren, .cast_expr, .expr_stmt]
						&& current.children_count > 0 {
						current = tc.a.child_node(current, 0)
					}
					if current.kind == .ident && current.value.len > 0
						&& current.value != lhs.value {
						alias_sources[lhs.value] << current.value
					}
				}
			}
		}
		for i in 0 .. node.children_count {
			child := tc.a.child(node, i)
			if tc.valid_node_id(child) {
				stack << child
			}
		}
	}
	mut visited := map[string]bool{}
	mut work := [name]
	for work.len > 0 {
		current_name := work.pop()
		if current_name in visited {
			continue
		}
		visited[current_name] = true
		if current_name in direct {
			return true
		}
		if sources := alias_sources[current_name] {
			for source in sources {
				if source !in visited {
					work << source
				}
			}
		}
	}
	return false
}

// capturing_closure_value reports whether `node` spells a capturing closure,
// unwrapping what only groups it.
fn (tc &TypeChecker) capturing_closure_value(node flat.Node) bool {
	mut current := node
	for current.kind in [.paren, .cast_expr, .expr_stmt] && current.children_count > 0 {
		current = tc.a.child_node(&current, 0)
	}
	return tc.fn_literal_has_captures(current)
}

// is_concrete_immutability_error reports whether `msg` says that a value is
// immutable. The `mut` markers that decide it are declared, not inferred, so
// a clone judges them as its open body does.
fn is_concrete_immutability_error(msg string) bool {
	return msg.contains('is immutable, declare it with `mut`')
}

// is_concrete_call_count_error reports whether `msg` says that a call passes
// another number of arguments than its callee takes. A signature fixes its
// arity, so a clone judges the count as its open body does.
fn is_concrete_call_count_error(msg string) bool {
	if msg.starts_with('too many arguments in call to') {
		return true
	}
	rest := msg.all_after('expected ')
	if rest == msg {
		return false
	}
	mut digits := 0
	for digits < rest.len && rest[digits].is_digit() {
		digits++
	}
	if digits == 0 {
		return false
	}
	tail := rest[digits..]
	return tail.starts_with(' argument, but got ') || tail.starts_with(' arguments, but got ')
}

// call_arg_is_judged_in_clone reports whether the clone `fn_idx` types the
// argument of the call argument error `err` as its instance does: a plain
// argument (see operand_is_plain) that is not narrowed (see
// value_is_type_tested), outside the body of a `$for`, whose locals have plain
// initializers (see locals_have_plain_initializers). A spread `...args` is
// checked against the parameters it fills after the clone is lowered, and an
// argument whose struct embeds the struct of the parameter is passed as that
// embedded field, as a veb middleware passes its context.
fn (tc &TypeChecker) call_arg_is_judged_in_clone(err TypeError, fn_idx int) bool {
	return tc.operand_is_plain(err.node) && !tc.arg_is_spread(err.node)
		&& !tc.value_is_type_tested(err.node, fn_idx)
		&& !tc.node_is_in_comptime_for(err.node, fn_idx)
		&& tc.locals_have_plain_initializers(err.node, fn_idx, 0)
		&& !tc.call_arg_error_embeds_param(err.msg)
}

// locals_have_plain_initializers reports whether every declaration in the clone
// `fn_idx` of the local that the plain value at `id` names initializes it with
// a plain value whose locals do too. A clone can type a local by another
// initializer than its instance: `len := match name { 'a' { u8(2) } else { 4 } }`
// is a `u8`, and an `int` in a clone, and a local holding a fn literal has the
// type the literal returns there. A for-in binding inherits its iterable's
// inferred type, so its iterable's locals must have plain initializers too.
fn (tc &TypeChecker) locals_have_plain_initializers(id flat.NodeId, fn_idx int, depth int) bool {
	name := tc.plain_value_root_name(id)
	if name.len == 0 {
		return true
	}
	if depth > 8 || !tc.valid_node_id(flat.NodeId(fn_idx)) {
		return false
	}
	mut stack := [flat.NodeId(fn_idx)]
	for stack.len > 0 {
		node := tc.a.node(stack.pop())
		if node.kind == .decl_assign && node.children_count > 0 {
			if node.children_count == 2 {
				if tc.plain_value_root_name(tc.a.child(node, 0)) == name {
					value := tc.a.child(node, 1)
					if !tc.operand_is_plain(value)
						|| !tc.locals_have_plain_initializers(value, fn_idx, depth + 1) {
						return false
					}
				}
			} else {
				// `lhs0, rhs, lhs1, lhs2, ...`: a local of a multi-value declaration.
				for i in 0 .. node.children_count {
					if i != 1 && tc.plain_value_root_name(tc.a.child(node, i)) == name {
						return false
					}
				}
			}
		}
		if node.kind == .for_in_stmt && node.children_count >= 3 {
			for i in 0 .. 2 {
				if tc.plain_value_root_name(tc.a.child(node, i)) == name
					&& !tc.locals_have_plain_initializers(tc.a.child(node, 2), fn_idx, depth + 1) {
					return false
				}
			}
		}
		for i in 0 .. node.children_count {
			child := tc.a.child(node, i)
			if tc.valid_node_id(child) {
				stack << child
			}
		}
	}
	return true
}

// plain_value_root_name returns the name that the plain value at `id` (see
// operand_is_plain) reads or is a field of, and '' for a literal.
fn (tc &TypeChecker) plain_value_root_name(id flat.NodeId) string {
	if !tc.valid_node_id(id) {
		return ''
	}
	node := tc.a.node(id)
	if node.kind == .ident {
		return if valid_string_data(node.value) { node.value } else { '' }
	}
	if node.kind in [.selector, .paren, .prefix] && node.children_count > 0 {
		return tc.plain_value_root_name(tc.a.child(node, 0))
	}
	return ''
}

// call_arg_error_embeds_param reports whether the call argument error `msg`
// passes a struct, or a reference to one, that embeds the struct of the
// parameter.
fn (tc &TypeChecker) call_arg_error_embeds_param(msg string) bool {
	parts := msg.split('`')
	if parts.len < 5 || parts[0] != 'cannot use ' || parts[2] != ' as ' {
		return false
	}
	_, actual := type_pointer_depth_and_base(tc.parse_type(flat.source_type_id(parts[1])))
	_, expected := type_pointer_depth_and_base(tc.parse_type(flat.source_type_id(parts[3])))
	return tc.receiver_embeds(actual, expected)
}

// node_is_in_comptime_for reports whether the node `id` is inside the body of
// a `$for` of the clone `fn_idx`: the clone types a value there by the field
// or variant of the loop it is narrowed to, as `val` passed for a `f.typ`.
fn (tc &TypeChecker) node_is_in_comptime_for(id flat.NodeId, fn_idx int) bool {
	if !tc.valid_node_id(id) || !tc.valid_node_id(flat.NodeId(fn_idx)) {
		return false
	}
	mut stack := [flat.NodeId(fn_idx)]
	mut in_for := [false]
	for stack.len > 0 {
		current := stack.pop()
		inside := in_for.pop()
		if current == id {
			return inside
		}
		node := tc.a.node(current)
		for i in 0 .. node.children_count {
			child := tc.a.child(node, i)
			if tc.valid_node_id(child) {
				stack << child
				in_for << (inside || node.kind == .comptime_for)
			}
		}
	}
	return false
}

// value_is_type_tested reports whether the value at `id`, or a value it is a
// field of, is tested with `is` or matched anywhere in the clone `fn_idx`: a
// clone can type it by its declared type where it is narrowed, as `c.any` in
// `if c.any is T { return c.any }`.
fn (tc &TypeChecker) value_is_type_tested(id flat.NodeId, fn_idx int) bool {
	key := tc.expr_key(id)
	if key.len == 0 || !tc.valid_node_id(flat.NodeId(fn_idx)) {
		return false
	}
	mut stack := [flat.NodeId(fn_idx)]
	for stack.len > 0 {
		node := tc.a.node(stack.pop())
		if node.kind in [.is_expr, .match_stmt] && node.children_count > 0 {
			tested := tc.expr_key(tc.a.child(node, 0))
			if tested.len > 0 && (key == tested || key.starts_with(tested + '.')) {
				return true
			}
		}
		for i in 0 .. node.children_count {
			child := tc.a.child(node, i)
			if tc.valid_node_id(child) {
				stack << child
			}
		}
	}
	return false
}

// operator_operands_are_plain reports whether the operator at `id` applies to
// names, literals and fields of them: a clone types those with its concrete
// types, where the result of a call can still have the type of the open body
// (`1 + leaf.left.size()` in a method of a generic sum type).
fn (tc &TypeChecker) operator_operands_are_plain(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind !in [.infix, .prefix] || node.children_count == 0 {
		return false
	}
	for i in 0 .. node.children_count {
		if !tc.operand_is_plain(tc.a.child(node, i)) {
			return false
		}
	}
	return true
}

// is_concrete_if_guard_error reports whether `msg` says that an `if x := a`
// guard unwraps an `a` that is neither an option nor a result. A clone reports it
// for `a` that is a name, a literal or a field of them (see operand_is_plain),
// typed with the concrete types of the instance, unless `a` is declared as an
// option or a result and only smartcast to its payload, as in
// `if a != none { if v := a {} }` (see concrete_guard_options).
fn is_concrete_if_guard_error(msg string) bool {
	return msg == 'expression should either return an Option or a Result'
}

// is_concrete_non_exhaustive_error reports whether `err` requires an `else`
// for a match on an external non-exhaustive enum or sum type. The clone types
// a generic subject with its concrete type, so this contract diagnostic is
// reliable for an instance and must survive the instance filter.
fn is_concrete_non_exhaustive_error(err TypeError) bool {
	return err.kind == .condition_mismatch && err.msg.starts_with('match on non-exhaustive `')
}

// operand_is_plain reports whether `id` is a name, a literal, or a field, a
// prefix or a parenthesized form of one of them.
fn (tc &TypeChecker) operand_is_plain(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	return match node.kind {
		.ident, .int_literal, .float_literal, .bool_literal, .char_literal, .string_literal {
			true
		}
		.selector, .paren, .prefix {
			node.children_count > 0 && tc.operand_is_plain(tc.a.child(node, 0))
		}
		else {
			false
		}
	}
}

// ContainerLayoutUse is what a container layout error (see
// is_container_layout_error) does with the array or map it names.
enum ContainerLayoutUse {
	value  // assigns, passes, returns or stores it
	cast   // casts it
	append // appends it to an array
}

// is_container_layout_error reports whether `msg` says that an array or map is
// used or cast as one whose elements are stored differently: `[]u8(a)` for an
// `a []int`, an `[]i32` passed for an `[]i64`, a `map[string]u8` returned as a
// `map[string]u64`. Such a container is not converted element by element (see
// container_elem_layouts_differ and container_cast_reinterprets_elems), and in
// the clone of an instance the elements have the types of that instance, which
// decide their layout. A `voidptr` in it is a type the clone did not resolve.
fn (tc &TypeChecker) is_container_layout_error(msg string) bool {
	actual_name, expected_name, use := container_layout_error_parts(msg) or { return false }
	if actual_name.contains('voidptr') || expected_name.contains('voidptr') {
		return false
	}
	actual := tc.parse_type(flat.source_type_id(actual_name))
	mut expected := tc.parse_type(flat.source_type_id(expected_name))
	match use {
		.cast {
			// The only error of a cast from one array or map to another.
			mut target := unalias_type(expected)
			if target is OptionType {
				target = unalias_type(target.base_type)
			}
			return is_container_type(actual) && is_container_type(target)
		}
		.append {
			clean_expected := unalias_type(expected)
			if clean_expected is Array {
				expected = clean_expected.elem_type
			} else {
				return false
			}
		}
		.value {}
	}
	return tc.container_value_layouts_differ(actual, expected)
}

// is_container_type_error reports whether `msg` says that an array or map is
// used as one whose elements have a type that its elements cannot be used as at
// all: `[]string` as `[]u64`, `[]Foo` as `[]Bar` (container_elems_incompatible).
// A cast is a layout error (is_container_layout_error).
fn (tc &TypeChecker) is_container_type_error(msg string) bool {
	actual_name, expected_name, use := container_layout_error_parts(msg) or { return false }
	if use == .cast || actual_name.contains('voidptr') || expected_name.contains('voidptr') {
		return false
	}
	actual := tc.parse_type(flat.source_type_id(actual_name))
	mut expected := tc.parse_type(flat.source_type_id(expected_name))
	if use == .append {
		clean_expected := unalias_type(expected)
		if clean_expected is Array {
			expected = clean_expected.elem_type
		} else {
			return false
		}
	}
	return tc.container_elems_incompatible(actual, expected)
}

// container_elems_incompatible reports whether the array or map `actual` is used
// as the one `expected` although its elements, keys or values cannot be used as
// those of `expected` at all: `[]string` as `[]u64`, `[]Foo` as `[]Bar`,
// `map[string]string` as `map[string]int`. An option or a result holds the
// container as it is, and a referenced container is shared. Whether a type
// implements an interface or is a variant of a sum type is left out: the clone
// spells an alias among the types of its instance by its base type, which lacks
// the methods of the alias (see member_of_an_alias_argument).
fn (tc &TypeChecker) container_elems_incompatible(actual Type, expected Type) bool {
	mut clean_actual := unalias_type(actual)
	mut clean_expected := unalias_type(expected)
	for {
		if clean_expected is OptionType {
			if clean_actual is OptionType {
				clean_actual = unalias_type(clean_actual.base_type)
			}
			clean_expected = unalias_type(clean_expected.base_type)
			continue
		}
		if clean_expected is ResultType {
			if clean_actual is ResultType {
				clean_actual = unalias_type(clean_actual.base_type)
			}
			clean_expected = unalias_type(clean_expected.base_type)
			continue
		}
		break
	}
	if clean_actual is Pointer && clean_expected is Pointer {
		clean_actual = unalias_type(clean_actual.base_type)
		clean_expected = unalias_type(clean_expected.base_type)
	}
	if !is_container_type(clean_actual) || !is_container_type(clean_expected)
		|| type_contains_unknown(clean_actual) || type_contains_unknown(clean_expected)
		|| container_elems_name_an_abstract_type(clean_actual)
		|| container_elems_name_an_abstract_type(clean_expected) {
		return false
	}
	return !tc.type_compatible(clean_actual, clean_expected)
}

// container_elems_name_an_abstract_type reports whether an element, key or value
// of the array or map `typ`, or of one nested in it, is an interface or a sum
// type (see container_elems_incompatible).
fn container_elems_name_an_abstract_type(typ Type) bool {
	clean := unalias_type(typ)
	return match clean {
		Array { container_elems_name_an_abstract_type(clean.elem_type) }
		ArrayFixed { container_elems_name_an_abstract_type(clean.elem_type) }
		Map {
			container_elems_name_an_abstract_type(clean.key_type)
				|| container_elems_name_an_abstract_type(clean.value_type)
		}
		OptionType { container_elems_name_an_abstract_type(clean.base_type) }
		ResultType { container_elems_name_an_abstract_type(clean.base_type) }
		Pointer { container_elems_name_an_abstract_type(clean.base_type) }
		Interface, SumType { true }
		else { false }
	}
}

// container_layout_error_parts returns the type of the array or map that the
// error `msg` names, the type it is used as, and what is done with it, for the
// errors that report a value of the wrong type in a slot (assignment, argument,
// return, field) and a cast or an append that reinterprets the elements.
fn container_layout_error_parts(msg string) ?(string, string, ContainerLayoutUse) {
	if !msg.starts_with('cannot ') {
		return none
	}
	parts := msg.split('`')
	if parts.len == 5 && parts[4] == '' && parts[2] == ' to ' {
		if parts[0] in ['cannot cast array ', 'cannot cast map '] {
			// cannot cast array `A` to `B`, cannot cast map `A` to `B`
			return parts[1], parts[3], ContainerLayoutUse.cast
		}
		if parts[0] == 'cannot append ' {
			// cannot append `A` to `B`
			return parts[1], parts[3], ContainerLayoutUse.append
		}
	}
	if parts.len == 7 && parts[0] == 'cannot cast ' && parts[2] == ' to '
		&& parts[4] == ' (alias to ' && parts[6] == ')' {
		// cannot cast `A` to `B` (alias to `C`)
		return parts[1], parts[5], ContainerLayoutUse.cast
	}
	if parts.len == 5 && parts[0] == 'cannot use ' && parts[2] == ' as type '
		&& parts[4] == ' in return argument' {
		// cannot use `A` as type `B` in return argument
		return parts[1], parts[3], ContainerLayoutUse.value
	}
	if parts.len == 7 && parts[0] == 'cannot use ' && parts[2] == ' as '
		&& parts[4].starts_with(' in argument ') && parts[6] == '' {
		// cannot use `A` as `B` in argument 1 to `f`
		return parts[1], parts[3], ContainerLayoutUse.value
	}
	if parts.len == 7 && parts[0] == 'cannot initialize field ' && parts[2] == ' with '
		&& parts[4] == '; expected ' && parts[6] == '' {
		// cannot initialize field `x` with `A`; expected `B`
		return parts[3], parts[5], ContainerLayoutUse.value
	}
	if parts.len >= 7 && parts[0].starts_with('cannot assign to ')
		&& parts[parts.len - 5] == ': expected ' && parts[parts.len - 3] == ', not '
		&& parts[parts.len - 1] == '' {
		// cannot assign to `x`: expected `B`, not `A`
		return parts[parts.len - 2], parts[parts.len - 4], ContainerLayoutUse.value
	}
	return none
}

// container_value_layouts_differ reports whether the array, map or channel `actual`
// is used as the one `expected` although their elements are stored differently
// (container_elem_layouts_differ). An option or a result holds the container as
// it is, and a value may be wrapped in one. A dynamic array of concrete values is
// converted to one of their interface or sum type
// (dynamic_array_elem_types_compatible): an error about that says that a value
// does not implement it, not how it is stored.
fn (tc &TypeChecker) container_value_layouts_differ(actual Type, expected Type) bool {
	mut clean_actual := unalias_type(actual)
	mut clean_expected := unalias_type(expected)
	for {
		if clean_expected is OptionType {
			if clean_actual is OptionType {
				clean_actual = unalias_type(clean_actual.base_type)
			}
			clean_expected = unalias_type(clean_expected.base_type)
			continue
		}
		if clean_expected is ResultType {
			if clean_actual is ResultType {
				clean_actual = unalias_type(clean_actual.base_type)
			}
			clean_expected = unalias_type(clean_expected.base_type)
			continue
		}
		break
	}
	if clean_actual is Pointer && clean_expected is Pointer {
		// A referenced array, map or option (a `mut` argument) is shared, never converted.
		if unalias_type(clean_actual.base_type) is OptionType
			&& unalias_type(clean_expected.base_type) is OptionType {
			return tc.mut_arg_container_layouts_differ(clean_actual, clean_expected)
		}
		// So is a referenced number.
		if pointee_number_storage_differs(clean_actual.base_type, clean_expected.base_type) {
			return true
		}
		return is_container_type(clean_actual.base_type)
			&& is_container_type(clean_expected.base_type)
			&& tc.in_place_container_layouts_differ(clean_actual.base_type, clean_expected.base_type)
	}
	if clean_actual is Channel && clean_expected is Channel {
		// A channel is shared, never converted, like a referenced container.
		return tc.container_elem_layouts_differ(clean_actual, clean_expected)
	}
	actual_fn_type := *clean_actual
	expected_fn_type := *clean_expected
	if actual_fn_type is FnType && expected_fn_type is FnType {
		// A function value is called as it is, never converted.
		return tc.fn_value_signature_layouts_differ(actual_fn_type, expected_fn_type)
	}
	if !is_container_type(clean_actual) || !is_container_type(clean_expected) {
		return false
	}
	mut actual_elem := clean_actual
	mut expected_elem := clean_expected
	if actual_elem is ArrayFixed && expected_elem is Array {
		// A fixed array used as a dynamic one is copied into a new array element by
		// element, so its elements are compared as those of a dynamic array.
		actual_elem = unalias_type(actual_elem.elem_type)
		expected_elem = unalias_type(expected_elem.elem_type)
	}
	compared_actual := actual_elem
	compared_expected := expected_elem
	for actual_elem is Array && expected_elem is Array {
		actual_elem = unalias_type(actual_elem.elem_type)
		expected_elem = unalias_type(expected_elem.elem_type)
	}
	if clean_expected is Array && (expected_elem is Interface || expected_elem is SumType) {
		return false
	}
	return tc.container_elem_layouts_differ(compared_actual, compared_expected)
}

fn (mut tc TypeChecker) check_fn_decl_semantics(fn_idx int, node flat.Node, file string, module_name string) {
	mut context := new_function_check_context()
	tc.check_fn_decl_semantics_with_context(fn_idx, node, file, module_name, mut context)
}

fn (mut tc TypeChecker) check_fn_decl_semantics_with_context(fn_idx int, node flat.Node, file string, module_name string, mut context FunctionCheckContext) {
	saved_fn_context := tc.fn_context
	tc.fn_context = context
	defer {
		context = tc.fn_context
		tc.fn_context = saved_fn_context
	}
	fast_valid_build := tc.building_v_fast
	inferred_generic_params := tc.infer_decl_generic_param_ids(node)
	is_concrete_generic_receiver := node.value.contains('.')
		&& node.value.all_before_last('.').contains('[') && inferred_generic_params.len == 0
	is_specialized := tc.a.specialized_fn_nodes[fn_idx] || is_concrete_generic_receiver
	tc.fn_context.generic_params = if is_specialized {
		[]u32{}
	} else {
		inferred_generic_params
	}
	tc.cur_file = file
	tc.cur_module = module_name
	if !fast_valid_build {
		if receiver_id := tc.global_receiver_id(node) {
			receiver := tc.a.node(receiver_id)
			name_pos := tc.fn_receiver_param_diagnostic_pos(node, receiver.value)
			_, receiver_pos := tc.fn_receiver_source_text_pos(node)
			pos := token.new_span(name_pos.id, name_pos.offset, int_max(name_pos.end,
				receiver_pos.end - 1))
			tc.record_error_at(.duplicate_decl, 'cannot use global variable name `${receiver.value}` as receiver',
				receiver_id, pos)
			return
		}
	}
	if !fast_valid_build && module_name in ['', 'main'] && !node.value.contains('.')
		&& node.value != 'new_map' {
		if visibility := tc.declaration_visibility['builtin.${node.value}'] {
			if visibility.is_pub {
				tc.record_error_at(.duplicate_decl, 'cannot redefine builtin public function `${node.value}`', flat.NodeId(fn_idx), tc.fn_declaration_diagnostic_pos(node))
				return
			}
			// A private builtin function shares its bare C symbol with a same-named
			// `main` function, so the user declaration would be silently replaced
			// by the builtin body. Refuse it the way public names are refused.
			// `new_map` is exempt: codegen renames a `main` `new_map` to
			// `main__new_map` (see `qualified_fn_name_in_module_c`), so shadowing
			// it is safe and relied upon by tests.
			if visibility.kind == .fn_decl {
				tc.record_error_at(.duplicate_decl, 'cannot redefine builtin private function `${node.value}`', flat.NodeId(fn_idx), tc.fn_declaration_diagnostic_pos(node))
				return
			}
		}
	}
	tc.cur_scope = tc.file_scope
	return_syntax := flat.source_type_syntax(node.typ)
	checked_return_type := if return_syntax.question_trimmed() != node.typ && !flat.source_type_shape(node.typ).has(.option_type) {
		return_syntax.question_trimmed()
	} else {
		node.typ
	}
	tc.cur_fn_ret_type = tc.parse_type(checked_return_type)
	tc.fn_context.return_type = tc.cur_fn_ret_type
	tc.fn_context.node_id = fn_idx
	// Full expression validation can query local declarations even when self-host
	// scheduling is enabled. Build the name index on its first query.
	if !fast_valid_build || !tc.valid_resolution_fast {
		tc.prepare_local_decl_rhs_index(flat.NodeId(fn_idx))
	}
	tc.fn_context.concrete_generic_receiver_specialization =
		fn_value_is_concrete_generic_receiver_specialization(node.value)
	tc.cur_fn_node_id = fn_idx
	tc.method_value_locals.clear()
	tc.method_value_local_depth.clear()
	tc.capturing_fn_literal_locals.clear()
	tc.capturing_fn_literal_local_depth.clear()
	tc.capturing_fn_literal_return_unsupported.clear()
	if !fast_valid_build {
		tc.check_fn_receiver_and_operator_return(node, flat.NodeId(fn_idx))
	}
	$if ownership ? {
		tc.ownership_begin_fn(node)
	}
	tc.push_scope()
	if !fast_valid_build && module_name != 'builtin' && node.value.ends_with('.map')
		&& node.children_count > 0 {
		receiver := tc.a.child_node(&node, 0)
		if receiver.kind == .param && flat.source_type_shape(flat.source_type_syntax(receiver.typ).pointer_raw_base()).has(.array_type) {
			tc.record_error_at(.call_arg_mismatch, 'method overrides built-in array method', flat.NodeId(fn_idx), tc.fn_declaration_diagnostic_pos(node))
		}
	}
	mut duplicate_parameter_ids := map[int]bool{}
	if !fast_valid_build {
		mut parameter_names := map[string]bool{}
		for pi in 0 .. node.children_count {
			param_id := tc.a.child(&node, pi)
			param := tc.a.node(param_id)
			if param.kind == .param {
				if param.value.len > 0 && param.value != '_' {
					if parameter_names[param.value] {
						tc.record_error_at(.duplicate_decl, 'redefinition of parameter `${param.value}`', param_id, tc.node_value_diagnostic_pos(param_id))
						duplicate_parameter_ids[int(param_id)] = true
					} else {
						parameter_names[param.value] = true
					}
				}
				if param.is_mut {
					implicit_mut_reference := param.op != .amp && flat.source_type_shape(param.typ).has(.pointer)
					diagnostic_type_id := if implicit_mut_reference {
						flat.source_type_syntax(param.typ).raw_base()
					} else {
						param.typ
					}
					raw_param_type := tc.parse_scope_param_type(diagnostic_type_id)
					if tc.is_params_struct_type(raw_param_type) {
						tc.record_error_at(.call_arg_mismatch, 'declaring a mutable parameter that accepts a struct with the `@[params]` attribute is not allowed', param_id, tc.type_diagnostic_pos_id(param_id, diagnostic_type_id))
					}
					param_type := unalias_type(raw_param_type)
					if !is_specialized && !mut_param_type_is_allowed(raw_param_type) {
						type_name := param_type.name()
						tc.record_error_at(.call_arg_mismatch, 'mutable arguments are only allowed for arrays, interfaces, maps, pointers, structs or their aliases\nreturn values instead: `fn foo(mut n ${type_name}) {` => `fn foo(n ${type_name}) ${type_name} {`', param_id, tc.type_diagnostic_pos_id(param_id, diagnostic_type_id))
					}
				}
				tc.check_reserved_parameter_name(param_id)
				if param.op == .dot {
					tc.check_import_symbol_conflict_at(param_id, param.value, tc.fn_receiver_param_diagnostic_pos(node, param.value))
					tc.check_generated_parameter_name(param_id, param, tc.fn_receiver_param_diagnostic_pos(node, param.value))
				} else {
					tc.check_import_symbol_conflict(param_id, param.value)
					tc.check_generated_parameter_name(param_id, param, tc.node_value_diagnostic_pos(param_id))
				}
				tc.check_module_name_conflict(param_id, param.value)
			}
		}
	}
	if !fast_valid_build && !node.value.contains('.') && tc.has_active_import(node.value) {
		tc.record_error_at(.duplicate_decl, 'duplicate of an import symbol `${node.value}`', flat.NodeId(fn_idx), tc.fn_declaration_diagnostic_pos(node))
	}
	for pi in 0 .. node.children_count {
		param_id := tc.a.child(&node, pi)
		if duplicate_parameter_ids[int(param_id)] {
			continue
		}
		p := tc.a.node(param_id)
		tc.insert_fn_param_binding(param_id, p)
	}
	tc.insert_implicit_veb_ctx(node)
	if !fast_valid_build {
		tc.check_veb_app_method_params(flat.NodeId(fn_idx), node)
	}
	// Full semantics for open generic declarations are checked when they are instantiated.
	// The source-level global-shadow rule does not depend on concrete types, so inspect
	// those bindings now before deferring expression and control-flow checks.
	generic_params := if is_specialized {
		map[u32]bool{}
	} else {
		tc.infer_decl_generic_params(node)
	}
	// The parser marks bodyless .vh declarations with is_mut: their bodies
	// live in cached objects. Keep signature checks, but do not inspect a
	// nonexistent body for fallthrough, unused parameters, or noreturn behavior.
	has_body := !node.is_mut
	if has_body && generic_params.len > 0 {
		tc.check_generic_fn_body_global_shadowing(node)
		tc.check_generic_fn_literal_capture_types(node)
		tc.check_generic_fn_chained_bare_struct_method_inference(node)
		tc.check_generic_fn_struct_init_type_args(node)
		tc.check_generic_fn_constraint_members(node)
	}
	signature_has_bare_generic_type := tc.fn_decl_has_bare_generic_signature_type(node)
	should_check_generic_body := generic_params.len == 0
	if has_body && should_check_generic_body && !signature_has_bare_generic_type {
		tc.check_fn_body(node)
		if !fast_valid_build {
			tc.check_recursive_str_calls(flat.NodeId(fn_idx), node)
		}
	} else if has_body && generic_params.len > 0 && node.value.contains('.') && !fast_valid_build
		&& tc.should_diagnose(flat.NodeId(fn_idx)) {
		tc.check_deferred_generic_receiver_comparisons(node)
	}
	// A check tells what the body of a generic function does wrong without its
	// type parameters (see check_generic_fn_body).
	if has_body && generic_params.len > 0 && !fast_valid_build
		&& !signature_has_bare_generic_type && tc.should_diagnose(flat.NodeId(fn_idx)) {
		tc.check_generic_fn_body(node, fn_idx, generic_params)
	}
	if !fast_valid_build {
		if has_body {
			tc.check_noreturn_fn_semantics(flat.NodeId(fn_idx), node, module_name)
			tc.check_unreachable_after_noreturn_call(node)
		}
		if !is_specialized {
			if has_body && tc.should_diagnose(flat.NodeId(fn_idx)) {
				tc.record_unused_fn_vars(node)
				tc.record_unused_fn_params(node)
				tc.record_unused_fn_labels(node)
				tc.check_asm_goto_lock_scopes(node)
			}
			tc.check_fn_bare_generic_fntype_params(node)
		}
		is_disabled_stub := node.value in tc.a.disabled_fns
		// A terminal propagation whose payload still contains a generic placeholder
		// and return control flow guarded by a generic `$if` are lowered against the
		// concrete specialization. Keep those narrow deferrals without suppressing
		// ordinary generic fallthrough.
		has_deferred_generic_return := generic_params.len > 0
			&& tc.fn_has_deferred_generic_return(node, generic_params)
		// The return type of an open generic declaration is unknown when it
		// is, or names, a type parameter. Its spelling still tells a missing
		// return: `T` is no `void`.
		return_type_is_open_generic := generic_params.len > 0
			&& tc.fn_context.return_type is Unknown && type_id_names_any(node.typ, generic_params)
		if has_body
			&& (tc.fn_context.return_type !is Unknown || return_type_is_open_generic)
			&& !type_allows_implicit_return(tc.fn_context.return_type)
			&& !tc.fn_body_definitely_returns(node) && !is_disabled_stub
			&& !has_deferred_generic_return
			&& !tc.fn_body_terminates_with_resolved_noreturn(node, flat.NodeId(fn_idx))
			&& tc.should_diagnose(flat.NodeId(fn_idx)) {
			message := 'missing return at end of function `${node.value.all_after_last('.')}`'
			tc.record_error_at(.return_mismatch, message, flat.NodeId(fn_idx), tc.fn_declaration_diagnostic_pos(node))
		}
	}
	tc.fn_context.node_id = -1
	tc.pop_scope()
	$if ownership ? {
		tc.ownership_end_fn()
	}
}

fn (mut tc TypeChecker) check_fn_receiver_and_operator_return(node flat.Node, id flat.NodeId) {
	tc.check_fn_receiver_syntax(id, node)
	if node.children_count > 0 {
		receiver_id := tc.a.child(&node, 0)
		receiver := tc.a.node(receiver_id)
		if receiver.kind == .param && receiver.op == .dot {
			receiver_type := unwrap_all_pointers(tc.parse_type(receiver.typ))
			if unalias_type(receiver_type) is MultiReturn {
				tc.record_error_at(.call_arg_mismatch, 'cannot define method on multi-value', receiver_id, tc.type_diagnostic_pos_id(receiver_id, receiver.typ))
			}
			is_non_local_type := tc.cur_module != 'builtin' && match receiver_type {
				Primitive, String, Char, Rune, ISize, USize, Array, ArrayFixed, Channel, Map,
				FnType {
					true
				}
				Alias, Struct, Interface, Enum, SumType {
					receiver_name_id := receiver_type.source_type_id()
					receiver_query := flat.source_type_query(receiver_name_id)
					!receiver_query.has(.c_prefix) && !receiver_query.has(.js_prefix)
						&& tc.type_name_known(receiver_name_id)
						&& !tc.source_module_declares_type(receiver_name_id)
				}
				else {
					false
				}
			}
			is_builtin_array_override := receiver_type is Array && node.value.ends_with('.map')
			is_local_collection := is_non_local_type && !is_builtin_array_override && match receiver_type {
				Array {
					tc.receiver_collection_payload_is_local(receiver_type.elem_type)
				}
				Map {
					tc.receiver_collection_payload_is_local(receiver_type.value_type)
				}
				else {
					false
				}
			}
			if is_non_local_type && !is_builtin_array_override && !is_local_collection {
				receiver_text, receiver_pos := tc.fn_receiver_declared_type_pos(node, receiver)
				receiver_symbols := flat.source_type_syntax(receiver.typ).symbols()
				receiver_generics := tc.fn_context.generic_params.filter(it != 0
					&& it in receiver_symbols)
				alias_name := if receiver_generics.len == 0 {
					'AliasName'
				} else {
					'AliasName[${generic_param_ids_join(receiver_generics, ', ')}]'
				}
				receiver_hint := if receiver_generics.len == 0 {
					''
				} else {
					', and use `${alias_name}` as the receiver with matching generic method parameters'
				}
				tc.record_error_at(.call_arg_mismatch, 'cannot define new methods on non-local type ${receiver_text}. Define an alias and use that instead like `type ${alias_name} = ${receiver_text}`${receiver_hint}', receiver_id, receiver_pos)
			}
		}
	}
	raw_return_type_id := trimmed_source_type_id(node.typ)
	raw_return_shape := flat.source_type_shape(raw_return_type_id)
	raw_return_syntax := flat.source_type_syntax(raw_return_type_id)
	raw_return_payload_shape := flat.source_type_shape(raw_return_syntax.raw_base())
	if (raw_return_shape.has(.result_type) && raw_return_payload_shape.has(.option_type))
		|| (raw_return_shape.has(.option_type) && raw_return_payload_shape.has(.result_type)) {
		tc.record_error_at(.return_mismatch, 'the type must be Option or Result', id, tc.nested_option_result_marker_pos(node))
	}
	if raw_return_type_id == checker_option_void_source_type {
		tc.record_error_at(.return_mismatch, 'use `?` instead of `?void`', id, tc.option_void_payload_diagnostic_pos(node))
	}
	if raw_return_syntax.question_trimmed() != raw_return_type_id && !raw_return_shape.has(.option_type) {
		tc.record_error_at(.return_mismatch, 'wrong syntax, it must be ?${flat.source_type_name(raw_return_syntax.question_trimmed())}, not ${flat.source_type_name(raw_return_type_id)}', id, tc.suffix_option_return_type_diagnostic_pos(node))
	}
	signature_return_type := unalias_type(tc.parse_type(node.typ))
	if signature_return_type is MultiReturn {
		for typ in signature_return_type.types {
			if is_ierror_type(unalias_type(typ)) {
				tc.record_error_at(.return_mismatch, 'type `IError` cannot be used in multi-return, return an Option instead', id, tc.fn_return_type_diagnostic_pos(node))
				break
			}
		}
	}
	if node.children_count > 0 && node.value.contains('.') {
		receiver := tc.a.child_node(&node, 0)
		receiver_name := node.value.all_before_last('.').all_after_last('.')
		if receiver.kind == .param && receiver.op == .dot {
			receiver_type := unalias_type(tc.parse_type(receiver.typ))
			if receiver_type is Interface
				&& node.value.all_after_last('.') in tc.interface_abstract_method_names(receiver_type.source_type_id()) {
				tc.record_error_at(.duplicate_decl, 'interface `${receiver_type.name()}` cannot implement its own interface method `${node.value.all_after_last('.')}`', id, tc.fn_declaration_diagnostic_pos(node))
			}
			if receiver_type is OptionType || flat.source_type_syntax(receiver.typ).contains_question()
				|| receiver_name.starts_with('?') {
				tc.record_error_at(.call_arg_mismatch, 'option types cannot have methods', id, tc.fn_option_receiver_diagnostic_pos(node, receiver.value))
			}
			method := node.value.all_after_last('.')
			if receiver_type is Enum && receiver_type.is_flag
				&& method in ['has', 'all', 'set', 'clear', 'toggle', 'set_all', 'clear_all'] {
				tc.record_error_at(.duplicate_decl, 'duplicate method `${method}`, `${method}` is an enum type built-in method', id, token.new_span(node.pos.id, node.pos.offset, node.pos.offset + method.len))
			}
		}
	}
	if raw_return_shape.has(.result_type) {
		alias_name_id := raw_return_syntax.raw_base()
		alias_target_shape := flat.source_type_shape(tc.type_aliases.type_id(alias_name_id) or {
			tc.type_aliases.type_id(tc.qualify_type_name(alias_name_id)) or { u32(0) }
		})
		if alias_target_shape.has(.option_type) {
			tc.record_error_at(.return_mismatch, 'the fn returns type `${flat.source_type_name(raw_return_type_id)}`, but type `${flat.source_type_name(alias_name_id)}` is an Option alias, you can not mix them', id, tc.fn_return_type_diagnostic_pos(node))
		}
	}
	operator := node.value.all_after_last('.')
	if node.value.contains('.') && operator in ['+', '-', '*', '**', '/', '%', '<', '==']
		&& !tc.operator_method_receiver_can_overload(node) {
		tc.record_error_at(.call_arg_mismatch, 'operator methods are only allowed for struct and type alias', id, tc.fn_declaration_diagnostic_pos(node))
		return
	}
	if !node.value.contains('.')
		|| operator !in ['+', '-', '*', '/', '%', '==', '!=', '<', '<=', '>', '>=', '<<', '>>',
			'&', '|', '^'] {
		return
	}
	mut param_ids := []flat.NodeId{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.node(child_id).kind == .param {
			param_ids << child_id
		}
	}
	if param_ids.len != 2 {
		tc.record_error_at(.call_arg_mismatch, 'operator methods should have exactly 1 argument', id, tc.fn_declaration_diagnostic_pos(node))
	}
	mut operator_params_match := param_ids.len == 2
	if param_ids.len > 0 {
		receiver_id := param_ids[0]
		receiver := tc.a.node(receiver_id)
		if receiver.is_mut {
			tc.record_error_at(.call_arg_mismatch, 'receiver cannot be `mut` for operator overloading', receiver_id, tc.operator_receiver_without_mut_pos(node))
		}
		if param_ids.len > 1 {
			param_id := param_ids[1]
			param := tc.a.node(param_id)
			if param.is_mut {
				tc.record_error_at(.call_arg_mismatch, 'argument cannot be `mut` for operator overloading', id, tc.fn_declaration_diagnostic_pos(node))
			}
			raw_receiver_type := tc.parse_type(receiver.typ)
			raw_param_type := tc.parse_type(param.typ)
			receiver_type := unwrap_pointer(raw_receiver_type)
			param_type := unwrap_pointer(raw_param_type)
			receiver_type_id := receiver_type.source_type_id()
			param_type_id := param_type.source_type_id()
			if !receiver.is_mut && !param.is_mut && receiver_type_id == param_type_id
				&& raw_receiver_type.source_type_id() != raw_param_type.source_type_id() {
				operator_params_match = false
				tc.record_error_at(.call_arg_mismatch, 'the receiver type `${receiver.typ_text()}` should be the same type as the operand `${param.typ_text()}`', id, tc.fn_declaration_diagnostic_pos(node))
			}
			if receiver_type_id != param_type_id {
				operator_params_match = false
				tc.record_error_at(.call_arg_mismatch, 'expected `${receiver_type.name()}` not `${param_type.name()}` - both operands must be the same type for operator overloading', param_id, tc.type_diagnostic_pos_id(param_id, param_type.source_type_id()))
			}
		}
	}
	parsed_return_type := tc.parse_type(node.typ)
	return_type := unalias_type(parsed_return_type)
	if return_type is OptionType || return_type is ResultType {
		tc.record_error_at(.return_mismatch, 'return type cannot be Option or Result', id, tc.fn_return_type_diagnostic_pos(node))
	}
	if node.children_count > 0 && operator in ['+', '-', '*', '/', '%', '<<', '>>', '&', '|', '^'] {
		receiver := tc.a.child_node(&node, 0)
		receiver_type := tc.parse_type(receiver.typ)
		if receiver_type is Alias && (infix_power_type_is_numeric(receiver_type.base_type)
			|| unalias_type(receiver_type.base_type) is String)
			&& parsed_return_type.source_type_id() != receiver_type.source_type_id()
			&& operator_params_match {
			tc.record_error_at(.return_mismatch, 'operator `${operator}` methods on primitive aliases should return `${receiver_type.name()}`', id, tc.fn_return_type_diagnostic_pos(node))
		}
	}
}

// operator_method_receiver_can_overload reports whether the operator method
// `node` has a receiver whose operators can be overloaded. Nothing lowers an
// operator method of an enum or an interface: `a + b` and `a == b` kept the
// builtin operator (integer arithmetic for an enum, invalid C or the builtin
// equality for an interface). An alias of an enum can still overload
// operators, as in V 0.5.2. Sum types are not rejected: their `==` is lowered.
fn (tc &TypeChecker) operator_method_receiver_can_overload(node flat.Node) bool {
	if node.children_count == 0 {
		return true
	}
	receiver := tc.a.child_node(&node, 0)
	if receiver.kind != .param || receiver.op != .dot {
		return true
	}
	receiver_type := unwrap_all_pointers(tc.parse_type(receiver.typ))
	return receiver_type !is Enum && receiver_type !is Interface
}

fn (tc &TypeChecker) receiver_collection_payload_is_local(typ Type) bool {
	clean := unwrap_pointer(typ)
	return match clean {
		Alias {
			tc.source_module_declares_type(clean.source_type_id())
		}
		Struct {
			tc.source_module_declares_type(clean.source_type_id())
		}
		Interface {
			tc.source_module_declares_type(clean.source_type_id())
		}
		Enum {
			tc.source_module_declares_type(clean.source_type_id())
		}
		SumType {
			tc.source_module_declares_type(clean.source_type_id())
		}
		Array {
			tc.receiver_collection_payload_is_local(clean.elem_type)
		}
		ArrayFixed {
			tc.receiver_collection_payload_is_local(clean.elem_type)
		}
		Map {
			tc.receiver_collection_payload_is_local(clean.value_type)
		}
		OptionType {
			tc.receiver_collection_payload_is_local(clean.base_type)
		}
		ResultType {
			tc.receiver_collection_payload_is_local(clean.base_type)
		}
		else {
			false
		}
	}
}

fn (tc &TypeChecker) source_module_declares_type(type_name_id u32) bool {
	qualified_base := flat.source_type_syntax(type_name_id).generic_base()
	base_syntax := flat.source_type_syntax(qualified_base)
	current_module := if tc.cur_module in ['', 'main'] { 'main' } else { tc.cur_module }
	if flat.source_type_shape(qualified_base).has(.dotted) {
		if !source_type_id_is_name(base_syntax.qualifier(), current_module) {
			return false
		}
	}
	base_name := flat.source_type_name(base_syntax.unqualified())
	// Ownership is indexed by module, independently of the method's source file.
	decl_name := qualify_decl_name_in_module(base_name, current_module)
	if declaration := tc.declaration_visibility[decl_name] {
		decl_module := if declaration.module_name in ['', 'main'] {
			'main'
		} else {
			declaration.module_name
		}
		return decl_module == current_module
			&& declaration.kind in [.struct_decl, .type_decl, .interface_decl, .enum_decl]
	}
	return false
}

fn (tc &TypeChecker) operator_receiver_without_mut_pos(node flat.Node) token.Pos {
	text, pos := tc.fn_receiver_source_text_pos(node)
	if text.starts_with('(mut ') && pos.end - pos.offset > 6 {
		return token.new_span(pos.id, pos.offset + 5, pos.end - 1)
	}
	return pos
}

// comptime_skipped_body_uses reports whether `name` is spelled inside a `$if`
// branch or a `$match` arm of `node` that this build does not take. Such a body
// is skipped at the token level and never parsed, so no node of it reaches the
// walks above, and reporting the name as unused would be wrong for the build
// that does take the branch. The parser records what it skipped over, which is
// what keeps strings, comments and interpolations out of the answer: by then
// the scanner has already decided what is a name.
fn (tc &TypeChecker) comptime_skipped_body_uses(node flat.Node, name string) bool {
	if name == '' || tc.a.comptime_skipped_names.len == 0 {
		return false
	}
	file := tc.a.source_files[node.pos.id] or { return false }
	return '${file.name}:${node.pos.offset}|${name}' in tc.a.comptime_skipped_names
}

// comptime_skipped_body_reads reports whether `name` is read inside a skipped
// compile-time branch. Unlike comptime_skipped_body_uses, write-only plain
// assignment targets do not count.
fn (tc &TypeChecker) comptime_skipped_body_reads(node flat.Node, name string) bool {
	if name == '' || tc.a.comptime_skipped_read_names.len == 0 {
		return false
	}
	file := tc.a.source_files[node.pos.id] or { return false }
	return '${file.name}:${node.pos.offset}|${name}' in tc.a.comptime_skipped_read_names
}

// comptime_skipped_body_uses_goto_label reports whether a skipped compile-time
// branch jumps to `name`.
fn (tc &TypeChecker) comptime_skipped_body_uses_goto_label(node flat.Node, name string) bool {
	if name == '' || tc.a.comptime_skipped_goto_labels.len == 0 {
		return false
	}
	file := tc.a.source_files[node.pos.id] or { return false }
	return '${file.name}:${node.pos.offset}|${name}' in tc.a.comptime_skipped_goto_labels
}

fn (mut tc TypeChecker) record_unused_fn_vars(node flat.Node) {
	if tc.node_is_from_translated_file(node) || is_regular_v_test_file(tc.cur_file) {
		return
	}
	for diagnostic in tc.errors {
		if diagnostic.msg == 'expecting `:=` (e.g. `mut x :=`)' {
			return
		}
	}
	if tc.checker_fixture_mode {
		tc.record_lambda_capture_errors(node)
	}
	mut candidates := []UnusedFnVarCandidate{}
	mut candidate_names := map[string]bool{}
	mut stack := []flat.NodeId{}
	mut mut_option_params := map[string]bool{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		child := tc.a.node(child_id)
		if child.kind != .param {
			stack << child_id
		} else if child.is_mut && child.value.len > 0 && param_source_type_is_option(child.typ) {
			mut_option_params[child.value] = true
		}
	}
	// `if mut v := a` over a `mut a ?T` parameter binds the caller's payload, so
	// assigning to `v` is a use (transform `mut_optional_param_payload_ref`).
	mut payload_ref_guards := map[int]bool{}
	for stack.len > 0 {
		id := stack.pop()
		current := tc.a.node(id)
		if current.kind == .if_expr && current.children_count > 0 && mut_option_params.len > 0 {
			cond_id := tc.a.child(current, 0)
			if tc.guard_binds_mut_param_payload(cond_id, mut_option_params) {
				payload_ref_guards[int(cond_id)] = true
			}
		}
		if current.kind == .decl_assign && !payload_ref_guards[int(id)] {
			lhs_ids := tc.multi_assign_lhs_ids(current)
			rhs_count := tc.multi_assign_rhs_count(current)
			for lhs_index, lhs_id in lhs_ids {
				lhs := tc.a.node(lhs_id)
				if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_'
					|| lhs.value.starts_with('_') {
					continue
				}
				rhs_id := if rhs_count == 1 {
					tc.multi_assign_rhs_id(current, 0)
				} else if lhs_index < rhs_count {
					tc.multi_assign_rhs_id(current, lhs_index)
				} else {
					flat.empty_node
				}
				candidates << UnusedFnVarCandidate{
					name:   lhs.value
					lhs_id: lhs_id
					rhs_id: rhs_id
				}
				candidate_names[lhs.value] = true
			}
		} else if current.kind == .for_in_stmt && current.children_count >= 3 {
			for i in 0 .. 2 {
				lhs_id := tc.a.child(current, i)
				lhs := tc.a.node(lhs_id)
				if lhs.kind != .ident || lhs.value.len == 0 || lhs.value.starts_with('_') {
					continue
				}
				candidates << UnusedFnVarCandidate{
					name:    lhs.value
					lhs_id:  lhs_id
					rhs_id:  tc.a.child(current, 2)
					loop_id: id
				}
				candidate_names[lhs.value] = true
			}
		}
		for i in 0 .. current.children_count {
			stack << tc.a.child(current, i)
		}
	}
	if candidates.len == 0 {
		return
	}
	used_names := tc.fn_body_read_names(node, candidate_names)
	for candidate in candidates {
		if candidate.loop_id != flat.empty_node {
			loop := tc.a.node(candidate.loop_id)
			header := loop.value.int()
			body := flat.Node{
				...*loop
				children_start: loop.children_start + header
				children_count: loop.children_count - header
			}
			// A use in a different loop with the same binding name does not count.
			if tc.fn_body_read_names(body, {
				candidate.name: true
			})[candidate.name] {
				continue
			}
			value_id := tc.a.child(loop, 1)
			// Assigning through a mutable element changes the original collection.
			if loop.op == .amp && (value_id == flat.empty_node || value_id == candidate.lhs_id)
				&& tc.fn_body_uses_ident(body, candidate.name) {
				continue
			}
		} else if used_names[candidate.name] {
			continue
		}
		if tc.expr_calls_fn_with_duplicate_parameters(candidate.rhs_id) {
			continue
		}
		if tc.expr_subtree_has_error_except(candidate.rhs_id, .if_branch_mismatch)
			&& !tc.expr_subtree_allows_unused_warning(candidate.rhs_id) {
			continue
		}
		if tc.comptime_skipped_body_reads(node, candidate.name) {
			continue
		}
		tc.record_warning_at(.unknown_ident, 'unused variable: `${candidate.name}`', candidate.lhs_id, tc.node_value_diagnostic_pos(candidate.lhs_id))
	}
}

fn param_source_type_is_option(source_id u32) bool {
	shape := flat.source_type_shape(source_id)
	if !shape.has(.padded) && !shape.has(.mutable_type) && !shape.has(.pointer) {
		return shape.has(.option_type)
	}
	mut clean := trimmed_source_type_id(source_id)
	if flat.source_type_shape(clean).has(.mutable_type) {
		clean = trimmed_source_type_id(flat.source_type_syntax(clean).raw_base())
	}
	return flat.source_type_shape(flat.source_type_syntax(clean).pointer_raw_base()).has(.option_type)
}

// guard_binds_mut_param_payload reports whether `cond_id` is `mut v := a` with `a` one of
// `params`.
fn (tc &TypeChecker) guard_binds_mut_param_payload(cond_id flat.NodeId, params map[string]bool) bool {
	if !tc.valid_node_id(cond_id) {
		return false
	}
	cond := tc.a.node(cond_id)
	if cond.kind != .decl_assign || cond.children_count != 2 {
		return false
	}
	lhs := tc.a.child_node(cond, 0)
	if lhs.kind != .ident || !lhs.is_mut {
		return false
	}
	mut rhs := tc.a.child_node(cond, 1)
	for rhs.kind == .paren && rhs.children_count == 1 {
		rhs = tc.a.child_node(rhs, 0)
	}
	return rhs.kind == .ident && params[rhs.value]
}

fn (tc &TypeChecker) expr_calls_fn_with_duplicate_parameters(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .call && node.children_count > 0 {
		callee := tc.a.child_node(node, 0)
		if callee.kind == .ident {
			name := (tc.cached_resolved_call(id) or { callee.value }).all_after_last('.')
			if decl_index := tc.fn_decl_short_name_ids[name] {
				decl := tc.a.node(flat.NodeId(decl_index))
				mut names := map[string]bool{}
				for i in 0 .. decl.children_count {
					param := tc.a.child_node(decl, i)
					if param.kind != .param || param.value.len == 0 || param.value == '_' {
						continue
					}
					if names[param.value] {
						return true
					}
					names[param.value] = true
				}
			}
		}
	}
	if node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
		return false
	}
	for i in 0 .. node.children_count {
		if tc.expr_calls_fn_with_duplicate_parameters(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) record_lambda_capture_errors(fn_node flat.Node) {
	mut declarations := map[string]flat.NodeId{}
	mut stack := []flat.NodeId{}
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	for stack.len > 0 {
		id := stack.pop()
		node := tc.a.node(id)
		if node.kind == .lambda_expr {
			continue
		}
		if node.kind == .decl_assign {
			for lhs_id in tc.multi_assign_lhs_ids(node) {
				lhs := tc.a.node(lhs_id)
				if lhs.kind == .ident && lhs.value.len > 0 && lhs.value != '_'
					&& lhs.value !in declarations {
					declarations[lhs.value] = lhs_id
				}
			}
		}
		for i in 0 .. node.children_count {
			stack << tc.a.child(node, i)
		}
	}
	stack.clear()
	for i in 0 .. fn_node.children_count {
		child_id := tc.a.child(&fn_node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	for stack.len > 0 {
		id := stack.pop()
		node := tc.a.node(id)
		if node.kind == .lambda_expr && node.children_count > 0 {
			mut params := map[string]bool{}
			for i in 0 .. node.children_count - 1 {
				param := tc.a.child_node(node, i)
				if param.kind == .ident {
					params[param.value] = true
				}
			}
			body_id := tc.a.child(node, node.children_count - 1)
			if capture_id := tc.lambda_capture_ident(body_id, params, declarations) {
				capture := tc.a.node(capture_id)
				undefined_message := 'undefined variable `${capture.value}`'
				capture_pos := tc.node_value_diagnostic_pos(capture_id)
				if !tc.errors.any(it.msg == undefined_message && it.pos.id == capture_pos.id
					&& it.pos.offset == capture_pos.offset && it.pos.end == capture_pos.end) {
					tc.errors << tc.make_type_error_at(.unknown_ident, undefined_message, capture_id, capture_pos)
				}
				value_message := '`${capture.value}` used as value'
				if !tc.errors.any(it.msg == value_message && it.pos.id == node.pos.id
					&& it.pos.offset == node.pos.offset && it.pos.end == node.pos.end) {
					tc.errors << tc.make_type_error_at(.return_mismatch, value_message, id, node.pos)
				}
			}
		}
		for i in 0 .. node.children_count {
			stack << tc.a.child(node, i)
		}
	}
}

fn (tc &TypeChecker) lambda_capture_ident(id flat.NodeId, params map[string]bool, declarations map[string]flat.NodeId) ?flat.NodeId {
	if !tc.valid_node_id(id) {
		return none
	}
	node := tc.a.node(id)
	if node.kind == .ident && !params[node.value] {
		if declaration_id := declarations[node.value] {
			if tc.a.node(declaration_id).pos.offset < node.pos.offset {
				return id
			}
		}
	}
	if node.kind == .lambda_expr {
		return none
	}
	for i in 0 .. node.children_count {
		if capture := tc.lambda_capture_ident(tc.a.child(node, i), params, declarations) {
			return capture
		}
	}
	return none
}

fn (mut tc TypeChecker) record_unused_top_level_vars(node flat.Node) {
	if tc.node_is_from_translated_file(node) {
		return
	}
	for i in 0 .. node.children_count {
		child := tc.a.child_node(&node, i)
		if child.kind != .decl_assign {
			continue
		}
		for j := 0; j + 1 < child.children_count; j += 2 {
			lhs_id := tc.a.child(child, j)
			lhs := tc.a.node(lhs_id)
			if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_'
				|| lhs.value.starts_with('_') {
				continue
			}
			if tc.top_level_file_reads_ident(node, lhs.value, lhs_id) {
				continue
			}
			rhs_id := tc.a.child(child, j + 1)
			rhs := tc.a.node(rhs_id)
			generic_interface_cast := rhs.kind == .cast_expr
				&& (rhs.source_value_id() in tc.interface_generic_params
					|| tc.qualify_type_name(rhs.source_value_id()) in tc.interface_generic_params)
			if tc.expr_subtree_has_error(rhs_id) && !tc.expr_contains_nil_deref(rhs_id)
				&& !generic_interface_cast {
				continue
			}
			tc.record_warning_at(.unknown_ident, 'unused variable: `${lhs.value}`', lhs_id, tc.node_value_diagnostic_pos(lhs_id))
		}
	}
}

fn (tc &TypeChecker) expr_contains_nil_deref(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind == .prefix && node.op == .mul && node.children_count > 0
		&& tc.a.child_node(node, 0).kind == .nil_literal {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.expr_contains_nil_deref(tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) top_level_file_reads_ident(node flat.Node, name string, decl_id flat.NodeId) bool {
	mut stack := []flat.NodeId{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if is_top_level_statement_kind(tc.a.node(child_id).kind) {
			stack << child_id
		}
	}
	for stack.len > 0 {
		id := stack.pop()
		current := tc.a.node(id)
		if current.kind == .lambda_expr {
			continue
		}
		if id != decl_id && current.kind == .ident && current.value == name {
			return true
		}
		for i in 0 .. current.children_count {
			if i % 2 == 0 && current.kind == .decl_assign {
				continue
			}
			if i == 0 && current.kind == .assign {
				lhs := tc.a.child_node(current, i)
				if lhs.kind == .ident {
					continue
				}
			}
			stack << tc.a.child(current, i)
		}
	}
	return false
}

fn (tc &TypeChecker) expr_subtree_has_error(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	root := tc.a.node(id)
	for diagnostic in tc.errors {
		if diagnostic.node == id {
			return true
		}
		if diagnostic.pos.id == root.pos.id && diagnostic.pos.offset >= root.pos.offset
			&& diagnostic.pos.end <= root.pos.end {
			return true
		}
	}
	return tc.expr_subtree_has_node_error(id)
}

// expr_subtree_has_node_error reports errors attached to an expression's node IDs.
// Source positions alone cannot distinguish separate generic instantiations.
pub fn (tc &TypeChecker) expr_subtree_has_node_error(id flat.NodeId) bool {
	if tc.errors.len == 0 || !tc.valid_node_id(id) {
		return false
	}
	mut stack := []flat.NodeId{}
	stack << id
	for stack.len > 0 {
		current_id := stack.pop()
		for diagnostic in tc.errors {
			if diagnostic.node == current_id {
				return true
			}
		}
		current := tc.a.node(current_id)
		for i in 0 .. current.children_count {
			stack << tc.a.child(current, i)
		}
	}
	return false
}

fn (tc &TypeChecker) expr_subtree_has_undefined_ident_error(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	for diagnostic in tc.errors {
		if diagnostic.kind != .unknown_ident
			|| (!diagnostic.msg.starts_with('undefined variable:')
				&& !diagnostic.msg.starts_with('undefined ident:')
				&& !(diagnostic.msg.starts_with('module `')
					&& diagnostic.msg.ends_with('is not a value'))) {
			continue
		}
		if diagnostic.node == id {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) expr_subtree_has_undefined_variable_error(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	root := tc.a.node(id)
	for diagnostic in tc.errors {
		if diagnostic.kind != .unknown_ident || !diagnostic.msg.starts_with('undefined variable:') {
			continue
		}
		if diagnostic.node == id {
			return true
		}
		if diagnostic.pos.id == root.pos.id && diagnostic.pos.offset >= root.pos.offset
			&& diagnostic.pos.end <= root.pos.end {
			return true
		}
	}
	return false
}

fn (tc &TypeChecker) expr_subtree_has_no_value_error(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	root := tc.a.node(id)
	return tc.errors.any(it.msg.contains('does not return a value') && (it.node == id
		|| (it.pos.id == root.pos.id && it.pos.offset >= root.pos.offset
			&& it.pos.end <= root.pos.end)))
}

fn (tc &TypeChecker) expr_subtree_has_error_except(id flat.NodeId, ignored TypeErrorKind) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	root := tc.a.node(id)
	for diagnostic in tc.errors {
		if diagnostic.kind == ignored || diagnostic.msg == 'cannot type cast an Option'
			|| diagnostic.msg.starts_with('expression requires a non empty `or {}` block') {
			continue
		}
		if diagnostic.node == id {
			return true
		}
		if diagnostic.pos.id == root.pos.id && diagnostic.pos.offset >= root.pos.offset
			&& diagnostic.pos.end <= root.pos.end {
			return true
		}
	}
	mut stack := []flat.NodeId{}
	stack << id
	for stack.len > 0 {
		current_id := stack.pop()
		for diagnostic in tc.errors {
			if diagnostic.kind != ignored && diagnostic.msg != 'cannot type cast an Option'
				&& !diagnostic.msg.starts_with('expression requires a non empty `or {}` block')
				&& diagnostic.node == current_id {
				return true
			}
		}
		current := tc.a.node(current_id)
		for i in 0 .. current.children_count {
			stack << tc.a.child(current, i)
		}
	}
	return false
}

fn (tc &TypeChecker) expr_subtree_has_map_void_return_error(id flat.NodeId) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	root := tc.a.node(id)
	return tc.errors.any(it.msg.starts_with('type mismatch, `')
		&& it.msg.ends_with('` does not return anything') && it.pos.id == root.pos.id
		&& it.pos.offset >= root.pos.offset && it.pos.end <= root.pos.end)
}

fn (tc &TypeChecker) expr_subtree_allows_unused_warning(id flat.NodeId) bool {
	if tc.expr_subtree_has_map_void_return_error(id) {
		return true
	}
	if !tc.valid_node_id(id) {
		return false
	}
	root := tc.a.node(id)
	return tc.errors.any(it.pos.id == root.pos.id && it.pos.offset >= root.pos.offset
		&& it.pos.end <= root.pos.end && (it.msg == 'map value cannot be only `none`'
		|| it.msg == 'cannot assign global variable to shared variable'
		|| it.msg == 'cannot take the address of a literal value'
		|| it.msg.starts_with('ambiguous field `')
		|| it.msg.starts_with('invalid empty map initialisation syntax')
		|| it.msg.starts_with('invalid map value: expected ')
		|| (it.msg.starts_with('type mismatch, `') && it.msg.ends_with('` must return a bool'))
		|| (it.msg.contains('` is a generic fn, you should pass its concrete types, e.g. ')
			&& it.msg.ends_with('[int]')) || (it.msg.starts_with('generic struct `')
		&& it.msg.contains('` must specify type parameter'))))
}

fn (tc &TypeChecker) fn_body_read_names(node flat.Node, candidate_names map[string]bool) map[string]bool {
	leave_lambda := flat.NodeId(-2)
	mut used_names := map[string]bool{}
	mut shadow_depth := map[string]int{}
	mut shadow_names := []string{}
	mut stack := []flat.NodeId{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	for stack.len > 0 {
		id := stack.pop()
		if id == leave_lambda {
			shadow_depth[shadow_names.pop()]--
			continue
		}
		current := tc.a.node(id)
		if current.kind == .lambda_expr {
			if tc.checker_fixture_mode {
				continue
			}
			if current.children_count > 0 {
				for i in 0 .. current.children_count - 1 {
					param := tc.a.child_node(current, i)
					if param.kind == .ident && candidate_names[param.value] {
						shadow_depth[param.value]++
						shadow_names << param.value
						stack << leave_lambda
					}
				}
				stack << tc.a.child(current, current.children_count - 1)
			}
			continue
		}
		if current.kind == .ident && candidate_names[current.value]
			&& shadow_depth[current.value] == 0 {
			used_names[current.value] = true
		}
		if current.kind == .directive && current.value == 'string_interp_format' {
			for name, _ in candidate_names {
				if shadow_depth[name] == 0
					&& string_interp_format_uses_ident(current.typ_text(), name) {
					used_names[name] = true
				}
			}
		}
		if current.kind in [.sql_expr, .comptime_if, .array_init] {
			if current.kind == .comptime_if {
				metadata := current.generic_params()
				if metadata.len > 1 && metadata[0] == '__v3_comptime_match'
					&& candidate_names[metadata[1]] && shadow_depth[metadata[1]] == 0 {
					used_names[metadata[1]] = true
				}
			}
			for name, _ in candidate_names {
				if shadow_depth[name] > 0 || used_names[name] {
					continue
				}
				if (current.kind == .sql_expr && sql_text_contains_ident(current.value, name))
					|| (current.kind == .comptime_if
						&& type_text_contains_symbol(current.value, name)) {
					used_names[name] = true
					continue
				}
				if current.kind == .array_init {
					if bound_id := fixed_array_bound_id(current.typ) {
						if source_type_id_is_name(bound_id, name)
							|| source_words_contain_name(flat.source_type_syntax(bound_id).symbols(), name) {
							used_names[name] = true
						}
					}
				}
			}
		}
		if current.kind == .comptime_for && candidate_names[current.typ_text()]
			&& shadow_depth[current.typ_text()] == 0 {
			used_names[current.typ_text()] = true
		}
		mut write_only_lhs_ids := []flat.NodeId{}
		if current.kind == .assign && current.op == .assign {
			write_only_lhs_ids = tc.multi_assign_lhs_ids(current)
		}
		for i in 0 .. current.children_count {
			if current.kind == .for_in_stmt && i < 2 {
				continue
			}
			if i % 2 == 0 && current.kind == .decl_assign {
				lhs := tc.a.child_node(current, i)
				if lhs.kind == .ident {
					continue
				}
			}
			child_id := tc.a.child(current, i)
			if child_id in write_only_lhs_ids {
				lhs := tc.a.node(child_id)
				if lhs.kind == .ident {
					continue
				}
			}
			stack << child_id
		}
	}
	return used_names
}

fn (mut tc TypeChecker) record_unused_fn_params(node flat.Node) {
	if tc.node_is_from_translated_file(node) || node.op == .arrow
		|| node.value in tc.a.disabled_fns
		|| (is_regular_v_test_file(tc.cur_file) && is_v_test_fn_name(node.value)) {
		return
	}
	for i in 0 .. node.children_count {
		param_id := tc.a.child(&node, i)
		param := tc.a.node(param_id)
		if param.kind != .param || param.op == .dot || param.value.len == 0 || param.value == '_'
			|| param.value.starts_with('_') {
			continue
		}
		if tc.fn_body_uses_ident(node, param.value) {
			continue
		}
		if tc.fn_body_reflects_param_type(node, param.typ) {
			continue
		}
		if tc.comptime_skipped_body_uses(node, param.value) {
			continue
		}
		mut has_param_error := false
		for diagnostic in tc.errors {
			if diagnostic.node == param_id
				&& !diagnostic.msg.starts_with('duplicate of an import symbol ')
				&& !diagnostic.msg.starts_with('generic type name ')
				&& !diagnostic.msg.starts_with('invalid use of reserved type ') {
				if diagnostic.msg.starts_with('generic ')
					&& diagnostic.msg.contains(' in fn declaration must specify the generic type names') {
					continue
				}
				has_param_error = true
				break
			}
		}
		if has_param_error {
			continue
		}
		tc.record_notice_at(.unknown_ident, 'unused parameter: `${param.value}`', param_id, tc.node_value_diagnostic_pos(param_id))
	}
}

fn (tc &TypeChecker) fn_body_reflects_param_type(node flat.Node, param_type_id u32) bool {
	if param_type_id == u32(0) || !node.generic_params().any(source_type_id_is_name(param_type_id, it)) {
		return false
	}
	mut stack := []flat.NodeId{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	for stack.len > 0 {
		id := stack.pop()
		child := tc.a.node(id)
		if child.kind == .comptime_for && child.typ == param_type_id {
			return true
		}
		if child.kind == .comptime_if && comptime_cond_mentions_type(child.value, flat.source_type_name(param_type_id)) {
			return true
		}
		for i in 0 .. child.children_count {
			stack << tc.a.child(child, i)
		}
	}
	return false
}

// comptime_cond_mentions_type reports whether the text of a comptime `$if`
// condition mentions `type_name` as a whole token outside quoted literals,
// e.g. `T is $function` for a generic parameter `T`. A body that specialises on
// the type of the parameter alone still needs it passed, even when the body never names it;
// such bodies are the usual shape of test helpers like `assert_function[T](f T)`.
fn comptime_cond_mentions_type(condition string, type_name string) bool {
	if condition.len == 0 || type_name.len == 0 {
		return false
	}
	mut j := 0
	for j < condition.len {
		if condition[j] == `'` || condition[j] == `"` {
			j = comptime_cond_skip_string(condition, j)
			continue
		}
		start := j
		for j < condition.len && comptime_cond_name_char(condition[j]) {
			j++
		}
		if j > start {
			if condition[start..j] == type_name {
				return true
			}
			continue
		}
		j++
	}
	return false
}

fn (mut tc TypeChecker) record_unused_fn_labels(node flat.Node) {
	mut labels := []flat.NodeId{}
	mut used := map[string]bool{}
	mut stack := []flat.NodeId{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	for stack.len > 0 {
		id := stack.pop()
		current := tc.a.node(id)
		if current.kind == .label_stmt {
			labels << id
		} else if current.kind == .goto_stmt {
			used[current.value] = true
		} else if current.kind == .asm_stmt {
			for label in inline_asm_goto_labels(current.value) {
				used[label] = true
			}
		}
		for i in 0 .. current.children_count {
			stack << tc.a.child(current, i)
		}
	}
	labels.sort(a < b)
	for label_id in labels {
		label := tc.a.node(label_id)
		if tc.label_starts_loop(label_id) {
			continue
		}
		if !used[label.value]
			&& !tc.comptime_skipped_body_uses_goto_label(node, label.value) {
			tc.record_warning_at(.unknown_ident, 'label `${label.value}` defined and not used', label_id, tc.a.node(label_id).pos)
		}
	}
}

struct AsmGotoLockScan {
mut:
	label_scopes    map[string][]int
	asm_gotos       []flat.NodeId
	asm_goto_scopes map[int][]int
}

// check_asm_goto_lock_scopes reports an `asm goto` whose target label sits in a
// different `lock`/`rlock` scope than the block itself. The C backend cannot lower a
// jump that enters or leaves a lock scope (the scope's unlock/cleanup would be
// skipped), so it otherwise emits an `#error` into the generated C with no V source
// position; this turns that into a positioned compiler diagnostic.
fn (mut tc TypeChecker) check_asm_goto_lock_scopes(node flat.Node) {
	mut scan := AsmGotoLockScan{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.node(child_id).kind != .param {
			tc.collect_asm_goto_lock_scopes(child_id, []int{}, mut scan)
		}
	}
	tc.report_asm_goto_lock_crossings(scan)
}

// report_asm_goto_lock_crossings emits a diagnostic for every collected `asm goto`
// whose target label resolves to a different `lock`/`rlock` scope path than the
// block. A target not declared in this function scope resolves to the empty path,
// matching the C backend (`goto_label_lock_scopes[label] or { [] }`).
fn (mut tc TypeChecker) report_asm_goto_lock_crossings(scan AsmGotoLockScan) {
	for asm_id in scan.asm_gotos {
		asm_node := tc.a.node(asm_id)
		active := scan.asm_goto_scopes[int(asm_id)]
		for target in inline_asm_goto_labels(asm_node.value) {
			target_scope := scan.label_scopes[target] or { []int{} }
			if !asm_goto_lock_scopes_equal(target_scope, active) {
				tc.record_error_at(.compile_error, asm_goto_lock_scope_error(target), asm_id,
					asm_node.pos)
				break
			}
		}
	}
}

fn asm_goto_lock_scope_error(target string) string {
	return '`asm goto` cannot jump to label `${target}`: it is in a different `lock`/`rlock` scope, and the C backend cannot lower a jump that enters or leaves a lock scope'
}

// collect_asm_goto_lock_scopes walks a function body, recording the `lock`/`rlock`
// scope path (a stack of enclosing `lock_expr` node ids) at every label declaration
// and at every `asm goto` block, so report_asm_goto_lock_crossings can compare them.
fn (mut tc TypeChecker) collect_asm_goto_lock_scopes(id flat.NodeId, scopes []int, mut scan AsmGotoLockScan) {
	node := tc.a.node(id)
	if node.kind in [.fn_decl, .c_fn_decl, .fn_literal] {
		// A nested function or closure is lowered to its own C function with a
		// fresh lock stack (`collect_fn_prelude_scan` runs per function), so scan
		// and report its body independently against an empty scope path -- the
		// enclosing function's locks are not active inside it.
		mut nested := AsmGotoLockScan{}
		for i in 0 .. node.children_count {
			child_id := tc.a.child(node, i)
			if tc.a.node(child_id).kind != .param {
				tc.collect_asm_goto_lock_scopes(child_id, []int{}, mut nested)
			}
		}
		tc.report_asm_goto_lock_crossings(nested)
		return
	}
	mut cur := scopes.clone()
	// `gen_lock_enter` skips a `lock {}` / `rlock {}` with no lock objects
	// (`lock_count = children_count - 1 <= 0`), so it never becomes an active
	// scope at runtime -- do not treat it as one here either.
	if node.kind == .lock_expr && node.children_count > 1 {
		cur << int(id)
	}
	if node.kind == .label_stmt && node.value.len > 0 {
		scan.label_scopes[node.value] = cur.clone()
	} else if node.kind == .asm_stmt && inline_asm_goto_labels(node.value).len > 0 {
		scan.asm_gotos << id
		scan.asm_goto_scopes[int(id)] = cur.clone()
	}
	for i in 0 .. node.children_count {
		tc.collect_asm_goto_lock_scopes(tc.a.child(node, i), cur, mut scan)
	}
}

fn asm_goto_lock_scopes_equal(a []int, b []int) bool {
	if a.len != b.len {
		return false
	}
	for i, scope in a {
		if b[i] != scope {
			return false
		}
	}
	return true
}

fn (tc &TypeChecker) fn_body_uses_ident(node flat.Node, name string) bool {
	mut stack := []flat.NodeId{}
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.node(child_id).kind != .param {
			stack << child_id
		}
	}
	for stack.len > 0 {
		id := stack.pop()
		child := tc.a.node(id)
		if child.kind == .ident && child.value == name {
			return true
		}
		if child.kind == .sql_expr && sql_text_contains_ident(child.value, name) {
			return true
		}
		if child.kind == .directive && child.value == 'string_interp_format'
			&& string_interp_format_uses_ident(child.typ_text(), name) {
			return true
		}
		for i in 0 .. child.children_count {
			stack << tc.a.child(child, i)
		}
	}
	return false
}

fn string_interp_format_uses_ident(format string, name string) bool {
	if name.len == 0 {
		return false
	}
	mut i := 0
	for i < format.len {
		if format[i] != `(` {
			i++
			continue
		}
		end_offset := format[i + 1..].index_u8(`)`)
		if end_offset < 0 {
			return false
		}
		mut candidate := format[i + 1..i + 1 + end_offset].trim_space()
		if candidate.starts_with('-') {
			candidate = candidate[1..].trim_space()
		}
		if candidate == name {
			return true
		}
		i += end_offset + 2
	}
	return false
}

fn sql_text_contains_ident(text string, name string) bool {
	if name == '' {
		return false
	}
	for token in text.split(' ') {
		if token == name {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) fn_has_deferred_generic_return(node flat.Node, generic_params map[u32]bool) bool {
	if tc.type_contains_open_generic_placeholder(tc.fn_context.return_type)
		&& tc.fn_body_contains_return(node) {
		return true
	}
	mut last_stmt := flat.empty_node
	for i := int(node.children_count) - 1; i >= 0; i-- {
		child_id := tc.a.child(&node, i)
		child := tc.a.nodes[int(child_id)]
		if child.kind == .param {
			continue
		}
		last_stmt = child_id
		break
	}
	if last_stmt == flat.empty_node {
		return false
	}
	if tc.stmt_is_generic_comptime_return(last_stmt, generic_params) {
		return true
	}
	mode := if tc.fn_context.return_type is ResultType {
		'!'
	} else if tc.fn_context.return_type is OptionType {
		'?'
	} else {
		return false
	}
	if !type_contains_unknown(tc.fn_context.return_type) {
		return false
	}
	return tc.stmt_is_terminal_void_propagation(last_stmt, mode)
}

// fn_body_contains_return reports whether the body of the function `node`
// holds a `return` statement. Without one, no instantiation returns a value
// either, so the missing return is reported for the declaration itself
// instead of deferred to its instances.
fn (tc &TypeChecker) fn_body_contains_return(node flat.Node) bool {
	for i in 0 .. node.children_count {
		child_id := tc.a.child(&node, i)
		if tc.a.node(child_id).kind == .param {
			continue
		}
		if tc.subtree_contains_return(child_id) {
			return true
		}
	}
	return false
}

// fn_body_terminates_with_resolved_noreturn reports whether the body of the
// function `node` terminates without falling through once user-defined
// `@[noreturn]` callees are resolved. The syntactic check that runs before it
// only recognizes builtin `panic`/`exit`: an open generic body has not been
// checked yet, so its resolved-call cache is empty and a `die()` tail call
// looks like fallthrough. Resolving every call in the body first populates
// that cache, and the existing syntactic check then judges the body exactly
// as the checked body of a non-generic function does, including `if`/`match`
// control flow whose every branch ends in such a call.
fn (mut tc TypeChecker) fn_body_terminates_with_resolved_noreturn(node flat.Node, fn_id flat.NodeId) bool {
	tc.precache_body_calls_for_termination(fn_id)
	return tc.fn_body_definitely_returns(node)
}

// precache_body_calls_for_termination resolves every call under `fn_id` so a
// later syntactic termination check sees user-defined `@[noreturn]` callees.
// Only the resolved-call name cache is populated; no diagnostics are recorded.
fn (mut tc TypeChecker) precache_body_calls_for_termination(fn_id flat.NodeId) {
	if !tc.valid_node_id(fn_id) {
		return
	}
	mut stack := [fn_id]
	for stack.len > 0 {
		id := stack.pop()
		node := tc.a.node(id)
		if node.kind == .call {
			_ = tc.call_never_returns_resolving(id)
		}
		for i in 0 .. node.children_count {
			child := tc.a.child(node, i)
			if tc.valid_node_id(child) {
				stack << child
			}
		}
	}
}

fn (mut tc TypeChecker) stmt_is_generic_comptime_return(id flat.NodeId, generic_params map[u32]bool) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind != .comptime_if
		|| !comptime_condition_references_generic_param(node.value, generic_params) {
		return false
	}
	// A returning branch only makes completeness specialization-dependent. The
	// monomorphizer rechecks the selected, pruned branch before emitting it.
	for i in 0 .. node.children_count {
		if tc.generic_comptime_branch_terminates(tc.a.child(&node, i)) {
			return true
		}
	}
	return false
}

fn (mut tc TypeChecker) generic_comptime_branch_terminates(id flat.NodeId) bool {
	if tc.stmt_definitely_returns(id) {
		return true
	}
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	match node.kind {
		.block, .comptime_if {
			for i in 0 .. node.children_count {
				if tc.generic_comptime_branch_terminates(tc.a.child(&node, i)) {
					return true
				}
			}
		}
		.expr_stmt, .paren, .call {
			return tc.expr_never_returns_resolving(id)
		}
		else {}
	}
	return false
}

fn comptime_condition_references_generic_param(cond string, generic_params map[u32]bool) bool {
	for param_id, _ in generic_params {
		// The condition is source text that spells the type parameter.
		param := flat.source_type_name(param_id)
		mut offset := 0
		for offset + param.len <= cond.len {
			if cond[offset..offset + param.len] == param {
				before_ok := offset == 0 || !comptime_cond_name_char(cond[offset - 1])
				after := offset + param.len
				after_ok := after >= cond.len || !comptime_cond_name_char(cond[after])
				if before_ok && after_ok {
					return true
				}
			}
			offset++
		}
	}
	return false
}

fn (mut tc TypeChecker) stmt_is_terminal_void_propagation(id flat.NodeId, mode string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.nodes[int(id)]
	if node.kind == .or_expr {
		return node.value == mode && tc.resolve_type(id) is Void
	}
	if node.kind in [.expr_stmt, .paren] && node.children_count == 1 {
		return tc.stmt_is_terminal_void_propagation(tc.a.child(&node, 0), mode)
	}
	return false
}

// prewarm_shared_type_cache forces the lazily-built type_cache indexes that
// fn-body checking commonly needs, so freezing the cache as the shared base
// hands every fork a complete index instead of each rebuilding its own.
fn (mut tc TypeChecker) prewarm_shared_type_cache() {
	if isnil(tc.type_cache) {
		return
	}
	tc.prepare_tail_decl_ids()
	_ = tc.local_fn_decl_exists('__v3_prewarm__')
	_ = tc.unique_qualified_type_name(checker_source_v3_prewarm) or { u32(0) }
	_ = tc.source_struct_has_non_builtin_error_embed(checker_source_v3_prewarm, '', '')
}

// install_type_cache_overlay freezes the master's warm type cache as the
// shared read-only base for the parallel-check region and gives the master a
// private overlay, so its own writes cannot race worker reads of the base.
fn (mut tc TypeChecker) install_type_cache_overlay() {
	if isnil(tc.type_cache) {
		return
	}
	tc.prewarm_shared_type_cache()
	tc.type_cache = new_type_cache_with_base(tc.type_cache.parse_enabled, tc.type_cache)
	if !isnil(tc.resolution_type_views) {
		// Cached parse views still point at the cache that is now the shared base.
		tc.reset_resolution_type_view_cache()
	}
}

// restore_type_cache_base folds the master's private overlay back into the
// frozen base once every thread has joined, and reattaches the base as the
// live cache (post-check phases mutate and invalidate it in place).
fn (mut tc TypeChecker) restore_type_cache_base() {
	if isnil(tc.type_cache) {
		return
	}
	mut overlay := tc.type_cache
	if isnil(overlay.base) {
		return
	}
	mut base := overlay.base
	base.parse_hits += overlay.parse_hits
	base.parse_misses += overlay.parse_misses
	base.c_hits += overlay.c_hits
	base.c_misses += overlay.c_misses
	for k, v in overlay.parse_entries {
		base.parse_entries[k] = v
	}
	for k, v in overlay.c_entries {
		base.c_entries[k] = v
	}
	for owner_id, fields in overlay.struct_field_entries {
		for field_name, typ in fields.values {
			base.remember_struct_field_entry(owner_id, field_name, typ)
		}
	}
	for owner_id, fields in overlay.struct_field_misses {
		for field_name, _ in fields.values { base.remember_struct_field_miss(owner_id, field_name) }
	}
	for k, v in overlay.ierror_compat_entries {
		base.ierror_compat_entries[k] = v
	}
	for owner_id, contexts in overlay.ierror_scoped_compat_entries {
		for scope, value in contexts.values {
			base.remember_ierror_compat_entry(SourceTypeQueryKey{ owner_id: owner_id, scope: scope }, value)
		}
	}
	for k, v in overlay.interface_impl_entries {
		base.interface_impl_entries[k] = flat.TypeTextList{ ids: v.ids.clone() }
	}
	if overlay.source_error_embed_indexed && !base.source_error_embed_indexed {
		base.clear_source_error_embed_entries()
		base.source_error_embed_entries = overlay.source_error_embed_entries.move()
		base.source_error_embed_indexed = true
		base.source_error_embed_shared = overlay.source_error_embed_shared
		overlay.source_error_embed_shared = false
	}
	if overlay.ierror_impl_names_set && !base.ierror_impl_names_set {
		base.ierror_impl_names = overlay.ierror_impl_names
		base.ierror_impl_names_set = true
	}
	if overlay.short_type_name_index_built && !base.short_type_name_index_built {
		base.short_type_name_index = overlay.short_type_name_index.move()
		base.short_type_name_index_built = true
	}
	if overlay.local_fn_decl_indexed_len > base.local_fn_decl_indexed_len {
		base.local_fn_decl_index = overlay.local_fn_decl_index.move()
		base.local_fn_decl_indexed_len = overlay.local_fn_decl_indexed_len
		base.local_fn_decl_last_module = overlay.local_fn_decl_last_module
	}
	tc.type_cache = base
	if !isnil(tc.resolution_type_views) {
		tc.reset_resolution_type_view_cache()
	}
}

fn (tc &TypeChecker) fork_for_parallel_check() &TypeChecker {
	mut w := tc.fork_program_view(tc.a, map[int][]SymbolId{})
	// Semantic forks need their live ancestors' visited instances for recursive
	// forwarding. Completed declaration summaries remain read-only in each fork.
	w.checked_comptime_method_calls = clone_checked_comptime_method_calls(tc.checked_comptime_method_calls)
	w.comptime_method_calls_by_decl = tc.comptime_method_calls_by_decl.clone()
	precomputed := tc.precomputed_check_cache()
	// Parallel checker workers may populate this cache concurrently, so each
	// worker (and each disposable scoped batch) owns mutable result/miss maps while
	// sharing the declaration index that collect completed before checking starts.
	w.visible_mutation_cache = &VisibleMutationCache{
		decls:            tc.visible_mutation_cache.decls
		global_decls:     tc.visible_mutation_cache.global_decls
		decl_misses:      map[string]bool{}
		results:          map[u64]bool{}
		rebind_results:   map[u64]bool{}
		decl_index_ready: tc.visible_mutation_cache.decl_index_ready
	}
	w.scope_parallel_check_workers = tc.scope_parallel_check_workers
	w.capture_items = tc.capture_items
	if !isnil(tc.source_type_keyword_memo) {
		w.source_type_keyword_memo = &SourceTypeKeywordMemo{}
	}
	// The node-indexed cache arrays are intentionally SHARED with the master
	// (the fork copies the slice headers): each work item owns the disjoint
	// node id range [range_lo, fn_idx], and while parallel_check_sparse is set
	// a checker touches the shared arrays only for ids inside its current
	// item's range — no other thread reads or writes those slots. Everything
	// out of range goes through the private sparse maps below and is merged
	// after join.
	w.parallel_check_sparse = true
	w.check_range_lo = -1
	w.check_range_hi = -1
	w.sparse_resolved_call_names = map[int]string{}
	w.sparse_resolved_fn_values = map[int]string{}
	w.smartcast_call_operands = map[int]u32{}
	w.sparse_statement_nodes = map[int]bool{}
	w.sparse_expr_type_values = map[int]Type{}
	w.sparse_checking_nodes = map[int]bool{}
	w.method_values_by_fn = map[int][]string{}
	w.fn_context = new_function_check_context()
	w.generic_method_value_info = map[u32]map[string]CallInfo{}
	w.smartcasts = map[string]Type{}
	w.ownership_time_ns = 0
	if check_memos_enabled() {
		w.import_info_cache = &ImportInfoCache{}
		w.qualify_name_cache = &QualifyNameCache{}
	}
	$if ownership ? {
		w.ownership_fork_for_parallel_check(tc)
	}
	// The master's frozen pre-region cache (the overlay's base) is shared
	// read-only across all forks; each fork writes to its own maps.
	w.type_cache = new_type_cache_with_base(if !isnil(tc.type_cache) {
		tc.type_cache.parse_enabled
	} else {
		false
	}, if !isnil(tc.type_cache) {
		tc.type_cache.base
	} else {
		unsafe { nil }
	})
	if !isnil(precomputed) {
		if precomputed.short_type_name_index_built {
			w.type_cache.short_type_name_index = precomputed.short_type_name_index
		}
		w.type_cache.short_type_name_index_built = precomputed.short_type_name_index_built
		if precomputed.local_fn_decl_indexed_len != 0 {
			w.type_cache.local_fn_decl_index = precomputed.local_fn_decl_index
		}
		w.type_cache.local_fn_decl_indexed_len = precomputed.local_fn_decl_indexed_len
		w.type_cache.local_fn_decl_last_module = precomputed.local_fn_decl_last_module
		if precomputed.source_error_embed_indexed {
			w.type_cache.source_error_embed_entries = precomputed.source_error_embed_entries
		}
		w.type_cache.source_error_embed_indexed = precomputed.source_error_embed_indexed
		w.type_cache.source_error_embed_shared = precomputed.source_error_embed_indexed
	}
	if tc.scope_parallel_check_workers {
		// Shared interner growth from a helper arena would leave compilation-wide
		// tables pointing into freed storage. Scoped helpers therefore intern into
		// private tables and promote their compact results during merge.
		w.type_interner = new_type_interner()
		w.symbols = new_symbol_interner()
		w.type_cache.base = unsafe { nil }
		if !isnil(precomputed) {
			// Only immutable semantic values cross the arena boundary. The full
			// cache also contains TypeIds belonging to another private interner.
			unsafe { w.type_cache.struct_field_shared = precomputed.struct_field_shared }
			unsafe { w.type_cache.struct_field_complete = precomputed.struct_field_complete }
		}
	}
	return w
}

// precomputed_check_cache returns the immutable indexes warmed before the
// parallel region. Scoped forks can share these maps without also inheriting
// the large, context-sensitive parse cache.
fn (tc &TypeChecker) precomputed_check_cache() &TypeCache {
	if isnil(tc.type_cache) {
		return unsafe { nil }
	}
	if tc.type_cache.source_error_embed_indexed || tc.type_cache.short_type_name_index_built
		|| tc.type_cache.local_fn_decl_indexed_len > 0 || tc.type_cache.struct_field_shared.len > 0 {
		return tc.type_cache
	}
	mut fallback := tc.type_cache.base
	for !isnil(fallback) {
		if fallback.source_error_embed_indexed || fallback.short_type_name_index_built
			|| fallback.local_fn_decl_indexed_len > 0 || fallback.struct_field_shared.len > 0 {
			return fallback
		}
		fallback = fallback.base
	}
	return unsafe { nil }
}

struct CheckCloneChunkArgs {
	tc        voidptr
	items_ptr voidptr
mut:
	miss []int
}

// A chunk or batch has thousands of distinct live types; with 512 slots most
// probes collided and went on to hash the type for the interner.
struct CheckTypePromotionCache {
mut:
	values [4096]&Type
	set    [4096]bool
}

// CheckNamePromotionCache maps a still-alive worker-arena name instance to
// the single persistent CachedName already published for it. Resolved call
// names repeat across thousands of nodes, so this avoids one string clone and
// one box per node. Never retain it across arena frees.
struct CheckNamePromotionCache {
mut:
	ptrs   [1024]voidptr
	lens   [1024]int
	values [1024]&CachedName
}

@[inline]
fn promote_cached_name_value(name &CachedName, mut cache CheckNamePromotionCache) &CachedName {
	value := name.value
	slot := int((u64(voidptr(value.str)) >> 4) & 1023)
	if cache.ptrs[slot] == voidptr(value.str) && cache.lens[slot] == value.len {
		return cache.values[slot]
	}
	promoted := cached_name(value.clone())
	cache.ptrs[slot] = voidptr(value.str)
	cache.lens[slot] = value.len
	cache.values[slot] = promoted
	return promoted
}

@[direct_array_access; inline]
fn (tc &TypeChecker) cached_check_type_promotion(typ &Type, mut cache CheckTypePromotionCache, promote_missing bool, frozen_interner bool) ?&Type {
	// Slot selection stays shallow; structural verification below guards collisions
	// and borrowed metadata that changed since a previous lookup. A pointer alone
	// does not identify a type: a freed slot or a reused stack value can hold a
	// different payload at the same address (see the parallel checker tests).
	slot := int(canonical_intern_cache_key(typ) & u64(cache.set.len - 1))
	if cache.set[slot] && semantic_types_equal(cache.values[slot], typ) {
		return cache.values[slot]
	}
	canonical := tc.probe_check_type_promotion(typ, frozen_interner) or {
		if !promote_missing {
			return none
		}
		tc.promote_check_type(*typ)
	}
	cache.values[slot] = canonical
	cache.set[slot] = true
	return canonical
}

@[inline]
fn (tc &TypeChecker) probe_check_type_promotion(typ &Type, frozen_interner bool) ?&Type {
	if frozen_interner {
		if isnil(tc.type_interner) {
			return none
		}
		return tc.type_interner.probe_frozen(typ)
	}
	return tc.probe_intern_type(typ)
}

// check_clone_chunk_thread promotes one chunk's node-cache payloads out of
// the (still alive) worker scopes: name clones land in the pool thread's
// persistent arena, and expr types are rebound via a read-only interner probe.
// Types the interner does not know yet are recorded and interned serially in
// chunk order afterwards, so interner ids match the serial merge exactly.
fn check_clone_chunk_thread(arg voidptr) voidptr {
	mut a := unsafe { &CheckCloneChunkArgs(arg) }
	mut tc := unsafe { &TypeChecker(a.tc) }
	items := unsafe { &[]CheckWorkItem(a.items_ptr) }
	mut cache := CheckTypePromotionCache{}
	mut names := CheckNamePromotionCache{}
	for item in *items {
		for idx in item.range_lo .. item.fn_idx + 1 {
			if idx < tc.resolved_call_set.len && tc.resolved_call_set[idx] {
				tc.resolved_call_names[idx] = promote_cached_name_value(tc.resolved_call_names[idx], mut names)
			}
			if idx < tc.expr_type_set.len && tc.expr_type_set[idx] {
				if canonical := tc.cached_check_type_promotion(tc.expr_type_values[idx], mut cache, false, true) {
					tc.expr_type_values[idx] = canonical
				} else {
					a.miss << idx
				}
			}
		}
	}
	return unsafe { nil }
}

// CheckChunkPromotion is what a worker of a scoped parallel check leaves to the
// master when it promotes the node caches of its bodies out of its arena itself,
// chunk by chunk, while the other workers still check theirs. The master's
// type interner is frozen until the pool joins, so the worker only probes it,
// and lists the types it does not hold for the master to intern, in the order
// in which a promotion after the join would have.
@[heap]
struct CheckChunkPromotion {
mut:
	done bool
	// The expression types that the master's interner does not hold: the node
	// `nodes[i]` has the type `types[type_of[i]]`, and `types` lists each of the
	// worker's canonical types once, in the order of its first node.
	nodes   []i32
	type_of []i32
	types   []&Type
	// The calls of the bodies that may return a Result (see
	// call_may_return_result), in node order within each chunk.
	result_calls []i32
	// The hashes of the names of the worker's symbols (see CheckSymbolDedupe).
	symbol_hashes []u32
	// names_pending is set when a chunk's call names could not be given
	// persistent storage right after the chunk: the task then promotes those of
	// all its chunks at its end.
	names_pending bool
	missing       map[u64]i32
	cache         CheckChunkPromotionCache
}

// CheckChunkPromotionCache maps the worker's canonical types to what a probe of
// the master's interner found: its canonical type, or else the position of the
// type among those the master does not hold. A worker's interner keeps one
// instance of a type, alive until the worker's arena is released, so the
// pointer identifies it. It has several slots for each type of a large program:
// a type that loses its slot is probed for again, in tables that every worker
// reads.
struct CheckChunkPromotionCache {
mut:
	ptrs   [16384]voidptr
	values [16384]voidptr
	misses [16384]i32
}

// promote_check_chunk promotes the node caches of the bodies `items`, which the
// calling worker of a parallel check has checked and merged into its
// accumulator, to `tc`, the master, which the worker may only read. `scope` is
// the worker's arena, current at the call: what is left to the master is listed
// in it, and the names go to the thread's persistent arena under it.
fn (mut tc TypeChecker) promote_check_chunk(items []CheckWorkItem, mut p CheckChunkPromotion, scope voidptr) {
	tc.promote_check_chunk_types(items, mut p)
	if p.names_pending {
		return
	}
	$if prealloc {
		if scope != unsafe { nil } {
			state := unsafe { prealloc_scope_suspend(scope) }
			if state == unsafe { nil } {
				p.names_pending = true
				return
			}
			tc.promote_check_chunk_call_names(items)
			unsafe { prealloc_scope_resume(scope, state) }
			return
		}
	}
	tc.promote_check_chunk_call_names(items)
}

// promote_check_chunk_types rebinds the expression types of the nodes of `items`
// to the canonical ones of `tc`, the master, whose interner the caller, a worker
// of a parallel check, may only read. The types it does not hold are left as
// they are, and listed in `p`, as are the calls that may return a Result.
@[direct_array_access]
fn (mut tc TypeChecker) promote_check_chunk_types(items []CheckWorkItem, mut p CheckChunkPromotion) {
	if isnil(tc.type_interner) {
		return
	}
	user_code_start := tc.a.user_code_start
	for item in items {
		for idx in item.range_lo .. item.fn_idx + 1 {
			if idx < tc.expr_type_set.len && tc.expr_type_set[idx] {
				typ := tc.expr_type_values[idx]
				key := u64(voidptr(typ))
				slot := int((key * u64(0x9e3779b97f4a7c15)) >> 50)
				if p.cache.ptrs[slot] != voidptr(typ) {
					mut value := unsafe { nil }
					mut miss := i32(0)
					if known := p.missing[key] {
						miss = known
					} else if canonical := tc.type_interner.probe_frozen_quiet(typ) {
						value = voidptr(canonical)
					} else {
						miss = i32(p.types.len)
						p.missing[key] = miss
						p.types << typ
					}
					p.cache.ptrs[slot] = voidptr(typ)
					p.cache.values[slot] = value
					p.cache.misses[slot] = miss
				}
				if p.cache.values[slot] != unsafe { nil } {
					tc.expr_type_values[idx] = unsafe { &Type(p.cache.values[slot]) }
				} else {
					p.nodes << i32(idx)
					p.type_of << p.cache.misses[slot]
				}
			}
			if idx >= user_code_start && tc.a.nodes[idx].kind == .call
				&& tc.call_may_return_result(idx) {
				p.result_calls << i32(idx)
			}
		}
	}
}

// promote_check_chunk_call_names gives the resolved call names of the nodes of
// `items` storage in the current arena, as check_clone_chunk_thread does.
@[direct_array_access]
fn (mut tc TypeChecker) promote_check_chunk_call_names(items []CheckWorkItem) {
	mut names := CheckNamePromotionCache{}
	for item in items {
		for idx in item.range_lo .. item.fn_idx + 1 {
			if idx < tc.resolved_call_set.len && tc.resolved_call_set[idx] {
				tc.resolved_call_names[idx] = promote_cached_name_value(tc.resolved_call_names[idx], mut
					names)
			}
		}
	}
}

// intern_promoted_expr_types interns the expression types that a worker's
// promotion left to the master (see CheckChunkPromotion), each when its first
// node comes up, and rebinds their nodes. A node that a merge has written since
// holds a canonical type already.
@[direct_array_access]
fn (mut tc TypeChecker) intern_promoted_expr_types(p &CheckChunkPromotion) {
	if p.nodes.len == 0 {
		return
	}
	mut cache := CheckTypePromotionCache{}
	// Every slot starts nil and is filled below; nothing reads one before that.
	mut canonical := unsafe { []voidptr{len: p.types.len} }
	for i, node in p.nodes {
		idx := int(node)
		slot := p.type_of[i]
		typ := p.types[slot]
		if voidptr(tc.expr_type_values[idx]) != voidptr(typ) {
			continue
		}
		if canonical[slot] == unsafe { nil } {
			promoted := tc.cached_check_type_promotion(typ, mut cache, true, false) or {
				tc.promote_check_type(*typ)
			}
			canonical[slot] = voidptr(promoted)
		}
		tc.expr_type_values[idx] = unsafe { &Type(canonical[slot]) }
	}
}

fn (mut tc TypeChecker) intern_expr_type_misses(indexes []int) {
	mut cache := CheckTypePromotionCache{}
	for idx in indexes {
		tc.expr_type_values[idx] = tc.cached_check_type_promotion(tc.expr_type_values[idx], mut cache, true, false) or {
			tc.promote_check_type(*tc.expr_type_values[idx])
		}
	}
}

// A batch repeats the same types on thousands of nodes. Clone only the first
// instance into the accumulator's arena, before releasing the batch's storage.
// The accumulator is private to this lane (or the joined master during merge).
fn (tc &TypeChecker) promote_check_type(typ Type) &Type {
	if isnil(tc.type_interner) {
		return new_type_reference(Type(clone_owned_type(typ)))
	}
	if canonical := tc.probe_intern_type(typ) {
		return canonical
	}
	canonical := tc.intern_type_reference(typ)
	return canonical
}

fn par_check_clone_enabled() bool {
	return os.getenv('V3_NO_PAR_CK_CLONE') == ''
}

@[direct_array_access]
fn (mut tc TypeChecker) clone_parallel_worker_node_caches(items []CheckWorkItem) {
	mut cache := CheckTypePromotionCache{}
	mut names := CheckNamePromotionCache{}
	for item in items {
		for idx in item.range_lo .. item.fn_idx + 1 {
			if idx < tc.resolved_call_set.len && tc.resolved_call_set[idx] {
				tc.resolved_call_names[idx] = promote_cached_name_value(tc.resolved_call_names[idx], mut names)
			}
			if idx < tc.expr_type_set.len && tc.expr_type_set[idx] {
				tc.expr_type_values[idx] = tc.cached_check_type_promotion(tc.expr_type_values[idx], mut cache, true, false) or {
					tc.promote_check_type(*tc.expr_type_values[idx])
				}
			}
		}
	}
}

fn clone_parallel_type_error(err TypeError) TypeError {
	mut details := []string{cap: err.details.len}
	for detail in err.details {
		details << detail.clone()
	}
	return TypeError{
		msg:              err.msg.clone()
		kind:             err.kind
		node:             err.node
		file:             err.file.clone()
		node_kind:        err.node_kind.clone()
		node_value:       err.node_value.clone()
		node_pos:         err.node_pos.clone()
		pos:              err.pos
		details:          details
		severity:         err.severity.clone()
		diagnostic_order: err.diagnostic_order
	}
}

fn clone_parallel_call_info(info CallInfo) CallInfo {
	return CallInfo{
		name:                 info.name.clone()
		params:               clone_owned_types(info.params)
		shared_params:        info.shared_params.clone()
		return_type:          clone_owned_type(info.return_type)
		has_receiver:         info.has_receiver
		is_variadic:          info.is_variadic
		is_c_variadic:        info.is_c_variadic
		params_known:         info.params_known
		has_implicit_veb_ctx: info.has_implicit_veb_ctx
		arg_offset:           info.arg_offset
	}
}

fn (mut tc TypeChecker) merge_parallel_check_worker(w &TypeChecker) {
	tc.merge_parallel_check_worker_scoped(w, false)
}

fn (mut tc TypeChecker) merge_parallel_check_worker_scoped(w &TypeChecker, scoped bool) {
	mut no_dedupe := &CheckSymbolDedupe(unsafe { nil })
	tc.merge_parallel_check_worker_hashed(w, scoped, []u32{}, mut no_dedupe)
}

// CheckSymbolDedupe finds the id that the merge of an earlier worker of a
// parallel check gave a symbol, by a hash of the name that the workers compute
// for their own symbols before the pool joins. The workers intern into private
// tables, so nearly every symbol reaches the master once per worker: a lookup
// here replaces a locked interner probe that hashes the name again.
@[heap]
struct CheckSymbolDedupe {
mut:
	// (hash << 32) | id by open addressing; 0 is an empty slot.
	slots []u64
	used  int
}

// new_check_symbol_dedupe sizes the table for workers that bring `n_symbols`
// symbols in all, most of them several times; it stops taking symbols when it
// is half full.
fn new_check_symbol_dedupe(n_symbols int) &CheckSymbolDedupe {
	mut n_slots := 1024
	for n_slots < n_symbols && n_slots < (1 << 22) {
		n_slots <<= 1
	}
	return &CheckSymbolDedupe{
		slots: []u64{len: n_slots}
	}
}

@[direct_array_access; inline]
fn (d &CheckSymbolDedupe) find(hash u32, name string, symbols &SymbolInterner) SymbolId {
	mask := u32(d.slots.len - 1)
	mut slot := hash & mask
	for {
		entry := d.slots[slot]
		if entry == 0 {
			return SymbolId(0)
		}
		if u32(entry >> 32) == hash {
			id := u32(entry)
			if symbols.names[int(id) - 1] == name {
				return SymbolId(id)
			}
		}
		slot = (slot + 1) & mask
	}
	return SymbolId(0)
}

@[direct_array_access; inline]
fn (mut d CheckSymbolDedupe) add(hash u32, id SymbolId) {
	if id == 0 || d.used * 2 >= d.slots.len {
		return
	}
	mask := u32(d.slots.len - 1)
	mut slot := hash & mask
	for d.slots[slot] != 0 {
		slot = (slot + 1) & mask
	}
	d.slots[slot] = (u64(hash) << 32) | u64(id)
	d.used++
}

// merge_parallel_check_worker_hashed is merge_parallel_check_worker_scoped for a
// worker whose symbols come with the hashes of their names, `hashes[i]` for the
// worker's symbol `i` (see CheckSymbolDedupe).
fn (mut tc TypeChecker) merge_parallel_check_worker_hashed(w &TypeChecker, scoped bool, hashes []u32, mut dedupe CheckSymbolDedupe) {
	if w.item_marks.len > 0 {
		if !isnil(tc.incremental) {
			tc.incremental_capture(w, scoped)
		} else if tc.capture_items {
			// A thread of a parallel check merges the batches it checked: their
			// marks go on, placed in its own lists, to the check that captures
			// what each body reported.
			for mark in w.item_marks {
				tc.item_marks << IncrementalItemMark{
					fn_idx:  mark.fn_idx
					errors:  tc.errors.len + mark.errors
					notices: tc.notices.len + mark.notices
					pending: tc.pending_ierror_errors.len + mark.pending
				}
			}
		}
	}
	// Scoped checkers use a private symbol interner. Translate each distinct
	// spelling once per worker, then replay dependency edges with O(1) ids; the
	// old per-edge name+intern path repeated the same locked hash probes across
	// thousands of call sites.
	mut symbol_remap := []SymbolId{}
	if scoped && !isnil(w.symbols) {
		worker_symbols := unsafe { w.symbols }
		symbol_remap = []SymbolId{len: worker_symbols.names.len + 1}
		if !isnil(dedupe) && !isnil(tc.symbols) && hashes.len == worker_symbols.names.len {
			// A symbol that an earlier worker brought has its id already; the others
			// are interned in the order in which interning all of them adds them.
			for index, name in worker_symbols.names {
				mut id := dedupe.find(hashes[index], name, tc.symbols)
				if id == 0 {
					id, _ = tc.intern_scoped_symbol(name)
					dedupe.add(hashes[index], id)
				}
				symbol_remap[index + 1] = id
			}
		} else {
			for index, name in worker_symbols.names {
				id, _ := tc.intern_scoped_symbol(name)
				symbol_remap[index + 1] = id
			}
		}
	}
	for err in w.errors {
		tc.errors << if scoped { clone_parallel_type_error(err) } else { err }
	}
	for notice in w.notices {
		tc.notices << if scoped { clone_parallel_type_error(notice) } else { notice }
	}
	for pending in w.pending_ierror_errors {
		tc.pending_ierror_errors << if scoped {
			PendingIerrorError{
				err:      clone_parallel_type_error(pending.err)
				fn_qname: pending.fn_qname.clone()
			}
		} else {
			pending
		}
	}
	if !isnil(tc.type_cache) && !isnil(w.type_cache) {
		tc.type_cache.parse_hits += w.type_cache.parse_hits
		tc.type_cache.parse_misses += w.type_cache.parse_misses
		tc.type_cache.c_hits += w.type_cache.c_hits
		tc.type_cache.c_misses += w.type_cache.c_misses
	}
	tc.ownership_time_ns += w.ownership_time_ns
	$if ownership ? {
		tc.ownership_merge_parallel_check_worker(w)
	}
	for idx, name in w.sparse_resolved_call_names {
		owned_name := if scoped { name.clone() } else { name }
		if tc.parallel_check_sparse {
			tc.sparse_resolved_call_names[idx] = owned_name
		} else {
			tc.resolved_call_names[idx] = cached_name(owned_name)
			tc.resolved_call_set[idx] = true
			tc.note_check_tail_write(idx)
		}
	}
	for idx, name in w.sparse_resolved_fn_values {
		owned_name := if scoped { name.clone() } else { name }
		tc.sparse_resolved_fn_values[idx] = owned_name
		tc.record_sparse_fn_value_filter_key(idx)
	}
	for idx, name in w.smartcast_call_operands {
		tc.smartcast_call_operands[idx] = name
	}
	for idx, _ in w.sparse_statement_nodes {
		if tc.parallel_check_sparse {
			tc.sparse_statement_nodes[idx] = true
		} else {
			tc.statement_nodes[idx] = true
		}
	}
	for idx, typ in w.sparse_expr_type_values {
		tc.invalidate_checked_type_id(idx)
		owned_type := if scoped {
			*tc.promote_check_type(typ)
		} else {
			typ
		}
		if tc.parallel_check_sparse {
			tc.sparse_expr_type_values[idx] = owned_type
		} else {
			tc.expr_type_values[idx] = tc.intern_type_reference(owned_type)
			tc.expr_type_set[idx] = true
			tc.note_check_tail_write(idx)
		}
	}
	for fn_idx, dependencies in w.direct_dependencies_by_fn {
		if fn_idx !in tc.direct_dependencies_by_fn {
			if scoped {
				mut owned := []SymbolId{cap: dependencies.len}
				for dependency in dependencies {
					dependency_index := int(dependency)
					if dependency_index > 0 && dependency_index < symbol_remap.len {
						owned << symbol_remap[dependency_index]
					} else {
						id, _ := tc.intern_scoped_symbol(w.symbol_name(dependency))
						owned << id
					}
				}
				if owned.len > 0 {
					tc.direct_dependencies_by_fn[fn_idx] = owned
				}
			} else if dependencies.len > 0 {
				tc.direct_dependencies_by_fn[fn_idx] = dependencies
			}
			continue
		}
		mut merged := tc.direct_dependencies_by_fn[fn_idx] or { []SymbolId{} }
		for dependency in dependencies {
			owned_dependency := if scoped {
				dependency_index := int(dependency)
				if dependency_index > 0 && dependency_index < symbol_remap.len {
					symbol_remap[dependency_index]
				} else {
					id, _ := tc.intern_scoped_symbol(w.symbol_name(dependency))
					id
				}
			} else {
				dependency
			}
			if owned_dependency !in merged {
				merged << owned_dependency
			}
		}
		if merged.len > 0 {
			tc.direct_dependencies_by_fn[fn_idx] = merged
		}
	}
	for fn_idx, values in w.method_values_by_fn {
		if values.len == 0 {
			continue
		}
		if fn_idx in tc.method_values_by_fn {
			for value in values {
				tc.method_values_by_fn[fn_idx] << if scoped { value.clone() } else { value }
			}
		} else {
			mut owned_values := []string{cap: values.len}
			for value in values {
				owned_values << if scoped { value.clone() } else { value }
			}
			tc.method_values_by_fn[fn_idx] = owned_values
		}
	}
	for owner_id, methods in w.generic_method_value_info {
		for method, info in methods {
			owned_method := if scoped { method.clone() } else { method }
			tc.generic_method_value_info[owner_id][owned_method] = if scoped {
				clone_parallel_call_info(info)
			} else {
				info
			}
		}
	}
	for inferred in w.inferred_c_globals {
		if inferred.name in tc.c_globals {
			continue
		}
		if scoped {
			tc.remember_inferred_c_global(inferred.name.clone(), clone_owned_type(inferred.typ))
		} else {
			tc.remember_inferred_c_global(inferred.name, inferred.typ)
		}
	}
}

fn (mut tc TypeChecker) free_parallel_check_worker_cache() {
	unsafe {
		if !isnil(tc.type_cache) {
			mut cache := tc.type_cache
			cache.parse_entries.free()
			cache.c_entries.free()
			cache.free_struct_field_entries()
			cache.free_ierror_compat_entries()
			cache.interface_impl_entries.free()
			if !cache.source_error_embed_shared {
				cache.free_source_error_embed_entries()
			}
		}
	}
}

struct TailDeclScanArgs {
	a     &flat.FlatAst = unsafe { nil }
	start int
	end   int
mut:
	ids []i32
}

const min_parallel_tail_decl_scan = 65_536

// prepare_tail_decl_ids finds the declaration nodes appended after collect built
// the top-level index (transform appends about a million expression nodes, and
// only a handful of declarations among them). The lazy index builders consult
// this list instead of walking the whole tail. It runs only while prewarming a
// frozen cache, when the persistent pool is idle.
fn (mut tc TypeChecker) prepare_tail_decl_ids() {
	mut cache := tc.type_cache
	start := tc.top_level_idx_nodes_len
	end := if isnil(tc.a) { 0 } else { tc.a.nodes.len }
	pool := checker_worker_pool(tc.a)
	// Only a base cache builds the lazy declaration indexes (overlays defer to it).
	if !isnil(cache.base) || start <= 0 || end - start < min_parallel_tail_decl_scan
		|| isnil(pool) || pool.size() == 0 {
		return
	}
	if cache.tail_decl_start == start && cache.tail_decl_end == end {
		return
	}
	n := int_min(pool.size() + 1, 16)
	mut args := []TailDeclScanArgs{cap: n}
	for i in 0 .. n {
		args << TailDeclScanArgs{
			a:     tc.a
			start: start + (end - start) * i / n
			end:   start + (end - start) * (i + 1) / n
		}
	}
	mut tasks := []workers.Task{cap: n}
	for i in 0 .. n {
		tasks << workers.Task{
			run:        tail_decl_scan_thread
			arg:        unsafe { voidptr(&args[i]) }
			force_sync: i == 0
		}
	}
	pool.run(tasks)
	mut total := 0
	for arg in args {
		total += arg.ids.len
	}
	mut ids := []i32{cap: total}
	for arg in args {
		ids << arg.ids
	}
	cache.tail_decl_ids = ids
	cache.tail_decl_start = start
	cache.tail_decl_end = end
}

fn tail_decl_scan_thread(arg voidptr) voidptr {
	mut a := unsafe { &TailDeclScanArgs(arg) }
	for i in a.start .. a.end {
		kind := a.a.nodes[i].kind
		if kind == .file || kind == .module_decl || kind == .fn_decl || kind == .struct_decl {
			a.ids << i32(i)
		}
	}
	return unsafe { nil }
}

// tail_decl_ids_for returns the precomputed declaration ids of [start, end), and
// whether they were prepared for exactly that range.
fn (tc &TypeChecker) tail_decl_ids_for(start int, end int) ([]i32, bool) {
	cache := tc.type_cache
	if isnil(cache) || cache.tail_decl_start != start || cache.tail_decl_end != end {
		return []i32{}, false
	}
	return cache.tail_decl_ids, true
}

// min_parallel_walk_fn_names is the number of function signature keys from which
// the pool takes their short names (see arm_walk_fn_short_names_listing_decls):
// reading every key costs a few ms in a large program, and nothing in a small one.
const min_parallel_walk_fn_names = 16_384

// WalkFnNamesArgs is one pool task of arm_walk_fn_short_names_listing_decls: the
// short names of one signature table, or the declarations of the walk.
struct WalkFnNamesArgs {
	tc          voidptr // &TypeChecker, which the tasks only read
	list_decls  bool
	param_table bool
	mask        u32
mut:
	scope voidptr
	names map[string]bool
	bits  []u64
	decls &SelectedFnDecls = unsafe { nil }
}

fn walk_fn_names_thread(arg voidptr) voidptr {
	mut a := unsafe { &WalkFnNamesArgs(arg) }
	tc := unsafe { &TypeChecker(a.tc) }
	a.scope = check_worker_scope_begin(true)
	if a.list_decls {
		a.decls = tc.selected_file_fn_decl_list()
	} else {
		mut names := map[string]bool{}
		names.reserve(u32(if a.param_table { tc.fn_param_types.len } else { tc.fn_ret_types.len }))
		mut bits := []u64{len: int((a.mask + 1) >> 6)}
		tc.collect_walk_fn_short_names(a.param_table, mut names, mut bits, a.mask)
		a.names = names.move()
		a.bits = bits
	}
	check_worker_scope_leave(a.scope)
	return unsafe { nil }
}

// arm_walk_fn_short_names_listing_decls is arm_walk_fn_short_names for a walk
// that scans the bodies on the pool. Reading every signature key takes a while
// in a large program, so the pool takes the two tables side by side there, and
// lists the declarations to scan (see selected_file_fn_decl_list) meanwhile:
// those are returned, or nil when the walk is to list them itself. The tasks
// only read the checker, which does nothing else until they join. Their arenas
// are appended to `scopes` for the caller to free after the walk.
fn (mut tc TypeChecker) arm_walk_fn_short_names_listing_decls(mut scopes []voidptr) &SelectedFnDecls {
	pool := checker_worker_pool(tc.a)
	count := tc.fn_ret_types.len + tc.fn_param_types.len
	if isnil(pool) || pool.size() == 0 || count < min_parallel_walk_fn_names {
		tc.arm_walk_fn_short_names()
		return unsafe { nil }
	}
	mask := walk_fn_short_names_mask(count)
	// The pool may have taken them with the indexes of the check already.
	mut taken := tc.take_prepared_walk_fn_names(mask)
	if isnil(taken) {
		taken = &PreparedWalkFnNames{
			args: []WalkFnNamesArgs{cap: 3}
		}
		for job in 0 .. 3 {
			taken.args << WalkFnNamesArgs{
				tc:          voidptr(tc)
				list_decls:  job == 2
				param_table: job == 1
				mask:        mask
			}
		}
		mut tasks := []workers.Task{cap: 3}
		for job in 0 .. 3 {
			tasks << workers.Task{
				run:        walk_fn_names_thread
				arg:        unsafe { voidptr(&taken.args[job]) }
				force_sync: job == 0
			}
		}
		pool.run(tasks)
	}
	for arg in taken.args {
		if arg.scope != unsafe { nil } {
			scopes << arg.scope
		}
	}
	mut bits := unsafe { taken.args[0].bits }
	param_bits := taken.args[1].bits
	for i in 0 .. bits.len {
		bits[i] |= param_bits[i]
	}
	tc.walk_fn_short_names = &WalkFnShortNames{
		ret:   taken.args[0].names
		param: taken.args[1].names
		bloom: &ConstSelectorBloom{
			count: count
			mask:  mask
			bits:  bits
		}
	}
	return taken.args[2].decls
}

// SelectedFnScanArgs is one pool task of collect_selected_file_called_fns_walk_parallel.
struct SelectedFnScanArgs {
	worker voidptr // &TypeChecker fork used only by this task
	decls  voidptr // &SelectedFnDecls
	scan   voidptr // &SelectedFnScan
	queue  chan int
	// The declarations of the chunk `c` of the queue are
	// order[bounds[c] .. bounds[c + 1]] (see selected_fn_scan_chunks).
	order  voidptr // &[]i32
	bounds voidptr // &[]i32
mut:
	scope voidptr
}

// SelectedFnScan is what the pool found in the bodies of the scanned declarations
// (see SelectedFnDecls), and the declarations the selected files reach.
struct SelectedFnScan {
mut:
	names []string // the qualified name of each declaration
	// The functions each declaration's body calls: the indexes of those that are
	// declarations themselves, and the names of the others.
	callee_decls [][]i32
	other_names  [][]string
	reached      []bool
	// The reached declarations and the names they call that are not declarations.
	reached_count int
}

fn selected_fn_scan_thread(arg voidptr) voidptr {
	mut a := unsafe { &SelectedFnScanArgs(arg) }
	a.scope = check_worker_scope_begin(true)
	mut w := unsafe { &TypeChecker(a.worker) }
	decls := unsafe { &SelectedFnDecls(a.decls) }
	mut scan := unsafe { &SelectedFnScan(a.scan) }
	w.cur_scope = w.file_scope
	mut smartcast_keys := &SmartcastKeyFilter{}
	order := unsafe { &[]i32(a.order) }
	bounds := unsafe { &[]i32(a.bounds) }
	for {
		chunk := <-a.queue or { break }
		for pos in unsafe { bounds[chunk] } .. unsafe { bounds[chunk + 1] } {
			i := int(unsafe { order[pos] })
			w.selected_file_called_fns = map[string]bool{}
			w.selected_file_worklist = []string{}
			w.collect_selected_decl_called_fns(decls.list[i], mut smartcast_keys)
			// The worklist holds each name the body reaches once.
			mut callees := []i32{cap: w.selected_file_worklist.len}
			mut others := []string{}
			for name in w.selected_file_worklist {
				if di := decls.index[name] {
					callees << i32(di)
				} else {
					others << name
				}
			}
			unsafe {
				scan.callee_decls[i] = callees
				scan.other_names[i] = others
			}
		}
	}
	check_worker_scope_leave(a.scope)
	return unsafe { nil }
}

// collect_selected_file_called_fns_walk_parallel finds what
// collect_selected_file_called_fns_walk does. Scanning a body depends only on its
// declaration's file and module, so the pool scans every candidate body once,
// each task on its own fork of `master`, and the walk then follows the calls from
// the roots by declaration index. The candidates are `listed_decls`, or those of
// selected_file_fn_decl_list when it is nil. It leaves the names the roots call
// in the called set, and in `scan` the declarations reached from them, whose
// names and calls complete the set. The arenas backing `scan` are appended to `body_scopes`
// for the caller to free once it no longer needs the names. It returns false
// without a pool.
fn (mut tc TypeChecker) collect_selected_file_called_fns_walk_parallel(master &TypeChecker, listed_decls &SelectedFnDecls, mut body_scopes []voidptr, mut scan SelectedFnScan) bool {
	pool := checker_worker_pool(tc.a)
	if isnil(pool) || pool.size() == 0 {
		return false
	}
	saved_file := tc.cur_file
	saved_module := tc.cur_module
	saved_scope := tc.cur_scope
	saved_scope_pool_index := tc.scope_pool_index
	saved_memo := tc.body_resolve_memo
	tc.body_resolve_memo = unsafe { nil }
	defer { tc.body_resolve_memo = saved_memo }
	mut cfsw := time.new_stopwatch()
	tc.collect_selected_file_root_called_fns()
	roots_us := cfsw.elapsed().microseconds()
	decls := if isnil(listed_decls) { tc.selected_file_fn_decl_list() } else { listed_decls }
	decls_us := cfsw.elapsed().microseconds()
	n_decls := decls.list.len
	scan.names = decls.names
	scan.callee_decls = [][]i32{len: n_decls}
	scan.other_names = [][]string{len: n_decls}
	order, bounds := selected_fn_scan_chunks(decls, pool.size() + 1)
	n_chunks := bounds.len - 1
	n_jobs := int_max(1, int_min(pool.size() + 1, n_chunks))
	queue := chan int{cap: int_max(1, n_chunks)}
	for chunk in 0 .. n_chunks {
		queue <- chunk
	}
	queue.close()
	mut args := []SelectedFnScanArgs{cap: n_jobs}
	for _ in 0 .. n_jobs {
		mut worker := master.fork_for_parallel_check()
		if tc.building_v_fast {
			// As the walk of a compiler build always did: resolving a receiver reads
			// the diagnostics reported so far. The master is idle until the scans join.
			worker.errors = master.errors
		}
		args << SelectedFnScanArgs{
			worker: voidptr(worker)
			decls:  voidptr(decls)
			scan:   voidptr(scan)
			queue:  queue
			order:  unsafe { voidptr(&order) }
			bounds: unsafe { voidptr(&bounds) }
		}
	}
	mut tasks := []workers.Task{cap: n_jobs}
	for job in 0 .. n_jobs {
		tasks << workers.Task{
			run:        selected_fn_scan_thread
			arg:        unsafe { voidptr(&args[job]) }
			force_sync: job == 0
		}
	}
	pool.run(tasks)
	scan_us := cfsw.elapsed().microseconds()
	for arg in args {
		if arg.scope != unsafe { nil } {
			body_scopes << arg.scope
		}
	}
	// Follow the calls from the roots by declaration index: a walk by name
	// reaches the same declarations, in another order.
	mut reached := []bool{len: n_decls}
	mut stack := []int{cap: 1024}
	for name in tc.selected_file_worklist {
		if di := decls.index[name] {
			stack << di
		}
	}
	tc.selected_file_worklist.clear()
	mut reached_count := 0
	for stack.len > 0 {
		di := stack.pop()
		if reached[di] {
			continue
		}
		reached[di] = true
		reached_count += 1 + scan.other_names[di].len
		for callee in scan.callee_decls[di] {
			if !reached[callee] {
				stack << int(callee)
			}
		}
	}
	scan.reached = reached
	scan.reached_count = reached_count
	master.timing_profile('  [ttime]     ck cf roots    ${f64(roots_us) / 1000.0:7.2f} ms, decls ${f64(decls_us - roots_us) / 1000.0:.2f} ms (${n_decls}), scan ${f64(scan_us - decls_us) / 1000.0:.2f} ms, closure ${f64(cfsw.elapsed().microseconds() - scan_us) / 1000.0:.2f} ms')
	tc.cur_file = saved_file
	tc.cur_module = saved_module
	tc.cur_scope = saved_scope
	tc.scope_pool_index = saved_scope_pool_index
	return true
}
