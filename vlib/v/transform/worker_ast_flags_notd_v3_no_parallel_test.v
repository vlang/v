module transform

import v.flat
import v.types

// A worker transforms its functions with the flags of the whole program.
fn test_the_asts_of_workers_keep_the_flags_of_the_program() {
	for flag in [false, true] {
		a := &flat.FlatAst{
			guard_exhaustive_match: flag
			batch_renamed_types:    !flag
		}
		tc := types.TypeChecker.new(a)
		t := new_transformer_view(a, &tc, map[string]bool{})
		for worker in [t.ast_base_clone_with_storage([]flat.Node{}, []flat.NodeId{}),
			shared_region_view(a, 0, 0, 0, 0)] {
			assert worker.guard_exhaustive_match == flag
			assert worker.batch_renamed_types == !flag
		}
	}
}
