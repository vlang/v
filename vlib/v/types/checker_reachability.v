module types

import v.flat
import v.workers

const min_parallel_selected_fn_bodies = 64
const min_parallel_selected_fn_cost = 4096
const max_selected_fn_batch_bodies = 256
const max_selected_fn_batch_cost = 8192

struct SelectedFnFrontierScanArgs {
	master   voidptr
	frontier voidptr
	start    int
	end      int
mut:
	names []string
}

struct SelectedFnFrontierWorkerArgs {
	batches voidptr
	queue   chan int
}

fn selected_fn_frontier_scan_batch(arg voidptr) {
	mut args := unsafe { &SelectedFnFrontierScanArgs(arg) }
	master := unsafe { &TypeChecker(args.master) }
	frontier := unsafe { &[]SelectedFnDecl(args.frontier) }
	scratch := check_worker_scope_begin(true)
	mut worker := master.fork_for_parallel_check()
	// Program views normally share the diagnostic closure. Each scan discovers
	// only direct edges into its own set; the master combines them after join.
	worker.selected_file_called_fns = map[string]bool{}
	worker.selected_file_worklist = []string{}
	// Type resolution consults prior diagnostics for erroneous expressions.
	// This pass only reads them, and the master stays idle until all scans join.
	worker.errors = master.errors
	mut smartcast_keys := &SmartcastKeyFilter{}
	for i in args.start .. args.end {
		worker.collect_selected_decl_called_fns(unsafe { frontier[i] }, mut smartcast_keys)
	}
	// The master, idle until every scan joins, enqueues only the names it does
	// not know yet.
	mut fresh := []string{cap: worker.selected_file_worklist.len}
	for name in worker.selected_file_worklist {
		if name !in master.selected_file_called_fns {
			fresh << name
		}
	}
	check_worker_scope_leave(scratch)
	// Resolution can create qualified names in the disposable arena. Publish
	// copies in the worker's persistent arena before releasing its checker.
	mut names := []string{cap: fresh.len}
	for name in fresh {
		names << name.clone()
	}
	args.names = names
	check_worker_scope_free(scratch)
	return
}

fn selected_fn_frontier_scan_thread(arg voidptr) voidptr {
	args := unsafe { &SelectedFnFrontierWorkerArgs(arg) }
	batches := unsafe { &[]SelectedFnFrontierScanArgs(args.batches) }
	for {
		i := <-args.queue or { break }
		selected_fn_frontier_scan_batch(unsafe { voidptr(&batches[i]) })
	}
	return unsafe { nil }
}

fn (tc &TypeChecker) selected_file_reachability_parallel_available() bool {
	pool := unsafe { checker_worker_pool(tc.a) }
	return tc.building_v_fast && tc.scope_parallel_check_workers && !isnil(pool)
		&& pool.size() > 0
}

fn (mut tc TypeChecker) collect_selected_file_frontier_parallel(frontier []SelectedFnDecl) bool {
	if !tc.selected_file_reachability_parallel_available()
		|| frontier.len < min_parallel_selected_fn_bodies {
		return false
	}
	pool := unsafe { checker_worker_pool(tc.a) }
	mut total_cost := i64(0)
	for decl in frontier {
		total_cost += decl.cost
	}
	if total_cost < min_parallel_selected_fn_cost {
		return false
	}
	// More than one bounded batch per worker lets the pool absorb large bodies
	// without retaining a whole reachable-program checker arena on every core.
	jobs := int_min(pool.size() + 1, max_scoped_check_jobs)
	batch_cost := int_min(max_selected_fn_batch_cost,
		int_max(int(total_cost / (jobs * 2)), min_parallel_selected_fn_cost / 2))
	mut args := []SelectedFnFrontierScanArgs{cap: frontier.len}
	mut start := 0
	for start < frontier.len {
		mut end := start
		mut cost := 0
		for end < frontier.len && end - start < max_selected_fn_batch_bodies {
			cost += frontier[end].cost
			end++
			if cost >= batch_cost {
				break
			}
		}
		args << SelectedFnFrontierScanArgs{
			master:   voidptr(tc)
			frontier: unsafe { voidptr(&frontier) }
			start:    start
			end:      end
		}
		start = end
	}
	queue := chan int{cap: args.len}
	for i in 0 .. args.len {
		queue <- i
	}
	queue.close()
	n_jobs := int_min(jobs, args.len)
	mut worker_args := []SelectedFnFrontierWorkerArgs{cap: n_jobs}
	mut tasks := []workers.Task{cap: n_jobs}
	for i in 0 .. n_jobs {
		worker_args << SelectedFnFrontierWorkerArgs{
			batches: unsafe { voidptr(&args) }
			queue:   queue
		}
		tasks << workers.Task{
			run:        selected_fn_frontier_scan_thread
			arg:        unsafe { voidptr(&worker_args[i]) }
			force_sync: i == 0
		}
	}
	pool.run(tasks)
	for arg in args {
		for name in arg.names {
			tc.enqueue_selected_file_fn(name)
		}
	}
	return true
}

// The direct-mapped tables of a SelectedWalkMemo have a power of two of slots,
// 2^selected_walk_min_bits for a small program and 2^selected_walk_max_bits
// for a large one; the table of callees has a quarter of them.
const selected_walk_min_bits = 8
const selected_walk_max_bits = 13

// SelectedWalkEnqueued is what enqueue_selected_file_fn did with `name`: `decl`
// is its index in the scanned declarations, or -1 for a name that went to the
// called set, while the walk was at `generation` (see SelectedFnEdges).
struct SelectedWalkEnqueued {
	name       string
	decl       i32
	generation int
}

// SelectedWalkMemo holds answers one reachability walk can reuse, as it asks
// about the same few thousand methods in every body. It belongs to one walker
// (a fork has none until it makes its own) and to one walk: the signature
// tables it was computed from do not change during a walk, and the strings it
// keeps stay alive as long as it does.
@[heap]
struct SelectedWalkMemo {
mut:
	// selected_file_declared_method_name by receiver type name and method
	// name id: the key, and the name found ('' for none).
	method_keys  []u64
	method_names []string
	enqueued     []SelectedWalkEnqueued
	// 64 less the number of bits of a slot of each table.
	method_shift  u32
	enqueue_shift u32
}

// new_selected_walk_memo returns the memo of a walk over a program that
// declares `fn_count` functions, whose tables are sized by that.
fn new_selected_walk_memo(fn_count int) &SelectedWalkMemo {
	mut bits := selected_walk_min_bits
	for bits < selected_walk_max_bits && (1 << bits) < fn_count / 2 {
		bits++
	}
	return &SelectedWalkMemo{
		method_keys:   []u64{len: 1 << bits}
		method_names:  []string{len: 1 << bits}
		enqueued:      []SelectedWalkEnqueued{len: 1 << (bits - 2)}
		method_shift:  u32(64 - bits)
		enqueue_shift: u32(64 - (bits - 2))
	}
}

@[inline]
fn (memo &SelectedWalkMemo) enqueue_slot(name string) int {
	// Allocations are at least 8 bytes apart.
	address := u64(voidptr(name.str))
	return int(((address >> 3) * u64(0x9e3779b97f4a7c15)) >> memo.enqueue_shift)
}

// selected_file_declared_method_name_memo is selected_file_declared_method_name,
// which depends only on the receiver's type name and the method name unless the
// method is `hex` (see method_can_be_called_on_receiver), remembered for the walk.
@[direct_array_access]
fn (tc &TypeChecker) selected_file_declared_method_name_memo(base_type Type, type_name u32, method string) ?string {
	mut memo := tc.selected_walk
	if isnil(memo) || method == 'hex' {
		return tc.selected_file_declared_method_name(base_type, type_name, method)
	}
	// Every method of a receiver has its name interned (see
	// add_receiver_method_suffix_index): one that is not resolves to nothing new.
	method_id := flat.source_type_existing_id(method) or {
		return tc.selected_file_declared_method_name(base_type, type_name, method)
	}
	key := (u64(type_name) << 32) | u64(method_id)
	slot := int((key * u64(0x9e3779b97f4a7c15)) >> memo.method_shift)
	if memo.method_keys[slot] == key {
		name := memo.method_names[slot]
		if name.len == 0 {
			return none
		}
		return name
	}
	mut name := ''
	if found := tc.selected_file_declared_method_name(base_type, type_name, method) {
		name = found
	}
	memo.method_keys[slot] = key
	memo.method_names[slot] = name
	if name.len == 0 {
		return none
	}
	return name
}
