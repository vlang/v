module c

import v.flat

fn selection_candidate(id int, name string, file string, specialization bool) FlatFnGenCandidate {
	return FlatFnGenCandidate{
		item: FlatFnGenItem{
			node_id:                   flat.NodeId(id)
			c_name:                    name
			file:                      file
			is_program_specialization: specialization
		}
	}
}

fn test_fn_selection_groups_by_name_and_preserves_source_priority() {
	candidates := [
		selection_candidate(1, 'z', 'a.v', true),
		selection_candidate(2, 'a', 'a.v', false),
		selection_candidate(3, 'z', 'b.c.v', false),
		selection_candidate(4, 'a', 'b.v', true),
		selection_candidate(5, 'a', 'c.v', true),
		selection_candidate(6, 'm', 'c.v', false),
		selection_candidate(7, '', 'a.v', false),
		selection_candidate(7, '', 'a.v', false),
	]
	mut g := FlatGen.new()
	mut keys := []FlatFnGenItemSortKey{}
	for i, candidate in candidates {
		keys << FlatFnGenItemSortKey{candidate.item.c_name, i}
	}
	mut destinations := []FnGenDestination{len: candidates.len}
	assert select_fn_gen_destinations(candidates, g.sorted_fn_gen_item_keys(keys), mut destinations) == 5
	assert destinations.map(it.index) == [0, 0, 5, 3, 0, 4, 1, 2]
	assert destinations[2].specialization
	assert destinations[3].specialization
	assert !destinations[5].specialization
}

fn test_fn_range_contexts_across_file_and_module_boundaries() {
	$if !v3_no_parallel ? {
		mut g := FlatGen.new()
		g.a = &flat.FlatAst{}
		mut ids := []i32{}
		for node in [flat.Node{ kind: .file, value: 'a.v' },
			flat.Node{ kind: .module_decl, value: 'a' }, flat.Node{ kind: .fn_decl },
			flat.Node{ kind: .fn_decl }, flat.Node{ kind: .fn_decl },
			flat.Node{ kind: .file, value: 'b.v' }, flat.Node{ kind: .module_decl, value: 'b' },
			flat.Node{ kind: .module_decl, value: 'c' }, flat.Node{ kind: .fn_decl },
			flat.Node{ kind: .fn_decl }] {
			ids << i32(g.a.add_node(node))
		}
		for default_module in ['', 'main'] {
			files, modules := g.fn_range_contexts(ids, 5, default_module)
			assert files == ['', 'a.v', 'a.v', 'b.v', 'b.v']
			assert modules == [default_module, 'a', 'a', default_module, 'c']
		}
	}
}
