// vtest vflags: -prealloc -gc none
module c

import v.flat
import v.types

// Read the TLS slot without calling a helper that could allocate a new root.
#define V_CGEN_HAS_PREALLOC_ROOT (g_memory_block != 0)

fn probe_checker_signature_thread(arg voidptr) bool {
	_ = checker_signature_support_thread(arg)
	$if prealloc {
		return C.V_CGEN_HAS_PREALLOC_ROOT == 0
	}
	return true
}

fn probe_optional_selection_thread(arg voidptr) bool {
	_ = optional_support_selection_thread(arg)
	$if prealloc {
		return C.V_CGEN_HAS_PREALLOC_ROOT == 0
	}
	return true
}

struct UnscopedSignatureProbe {
	worker  voidptr
	ready   chan bool
	release chan bool
}

fn probe_unscoped_signature_thread(arg voidptr) {
	a := unsafe { &UnscopedSignatureProbe(arg) }
	_ = checker_signature_support_thread(a.worker)
	$if prealloc {
		a.ready <- (C.V_CGEN_HAS_PREALLOC_ROOT != 0)
		_ = <-a.release
		// The consumer has read the unscoped results and no longer needs them.
		unsafe { prealloc_thread_cleanup() }
	}
}

fn test_signature_thread_releases_its_root_after_transferring_the_scope() {
	$if prealloc {
		mut ast := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&ast)
		tc.fn_ret_types['result'] = tc.parse_type(flat.source_type_id('?int'))
		mut worker := FlatGen.new()
		worker.a = &ast
		worker.tc = &tc
		worker.scope_parallel_workers = true
		t := spawn probe_checker_signature_thread(voidptr(&worker))
		cleaned := t.wait()
		assert cleaned
		assert worker.worker_scope != unsafe { nil }
		assert worker.needed_optional_types.ids.len > 0
		// Published data remains readable after the producer's root is gone.
		for name, payload_id in worker.needed_optional_types.ids {
			assert name.len > 0
			assert payload_id != 0
		}
		cgen_worker_scope_free(worker.worker_scope)
	}
}

fn test_optional_selection_thread_keeps_transferred_metadata_scopes_alive() {
	$if prealloc {
		for already_ready in [false, true] {
			mut ast := flat.FlatAst.new()
			mut tc := types.TypeChecker.new(&ast)
			tc.fn_ret_types['result'] = tc.parse_type(flat.source_type_id('?int'))
			mut worker := FlatGen.new()
			worker.a = &ast
			worker.tc = &tc
			worker.scope_parallel_workers = true
			worker.decl_types_ready = already_ready
			args := OptionalSelectionArgs{
				worker: voidptr(&worker)
				items:  chan []FlatFnGenItem{cap: 1}
			}
			t := spawn probe_optional_selection_thread(voidptr(&args))
			args.items <- []FlatFnGenItem{}
			cleaned := t.wait()
			assert cleaned
			assert worker.optional_types_ready
			assert worker.worker_scope != unsafe { nil }
			if !already_ready {
				assert worker.needed_optional_types.ids.len > 0
				assert worker.parallel_worker_scopes.len == 1
				for name, payload_id in worker.needed_optional_types.ids {
					assert name.len > 0
					assert payload_id != 0
				}
			}
			worker.free_parallel_worker_scopes()
			cgen_worker_scope_free(worker.worker_scope)
		}
	}
}

fn test_signature_thread_keeps_unscoped_result_storage() {
	$if prealloc {
		mut ast := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&ast)
		tc.fn_ret_types['result'] = tc.parse_type(flat.source_type_id('?int'))
		mut worker := FlatGen.new()
		worker.a = &ast
		worker.tc = &tc
		worker.scope_parallel_workers = false
		args := UnscopedSignatureProbe{
			worker:  voidptr(&worker)
			ready:   chan bool{cap: 1}
			release: chan bool{cap: 1}
		}
		t := spawn probe_unscoped_signature_thread(voidptr(&args))
		defer {
			args.release <- true
			t.wait()
		}
		root_is_live := <-args.ready
		assert root_is_live
		assert worker.worker_scope == unsafe { nil }
		assert worker.needed_optional_types.ids.len > 0
		for name, payload_id in worker.needed_optional_types.ids {
			assert name.len > 0
			assert payload_id != 0
		}
	}
}
