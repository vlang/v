module transform

import v.flat
import v.types

// A worker transforms its functions with the flags of the whole program.
fn test_the_asts_of_workers_keep_the_flags_of_the_program() {
	for flag in [false, true] {
		mut a := &flat.FlatAst{
			guard_exhaustive_match: flag
			batch_renamed_types:    !flag
		}
		tc := types.TypeChecker.new(a)
		t := new_transformer_view(a, &tc, map[string]bool{})
		for worker in [t.ast_base_clone_with_storage([]flat.Node{}, []flat.NodeId{}),
			shared_region_view(mut a, 0, 0, 0, 0)] {
			assert worker.guard_exhaustive_match == flag
			assert worker.batch_renamed_types == !flag
		}
	}
}

// A worker judges a function declared in a module cache header by the sources
// the header stands for, as the master does. Otherwise a module's C would
// depend on which thread transformed it, and its cached object would not match.
fn test_the_asts_of_workers_keep_the_sources_of_cached_headers() {
	mut a := &flat.FlatAst{}
	a.cached_header_sources['/cache/strings_0.vh'] = '/v/vlib/strings/builder.c.v'
	tc := types.TypeChecker.new(a)
	t := new_transformer_view(a, &tc, map[string]bool{})
	for worker in [t.ast_base_clone_with_storage([]flat.Node{}, []flat.NodeId{}),
		shared_region_view(mut a, 0, 0, 0, 0)] {
		assert worker.cached_header_sources['/cache/strings_0.vh'] == '/v/vlib/strings/builder.c.v'
	}
}
