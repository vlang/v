// vtest build: macos && arm64

module arm64

import os
import v.parser
import v.pref
import v.ssa
import v.types

$if macos && arm64 {
	import v.transform
}

fn test_native_cloned_array_fields_survive_return_statement_deferred_restoration() {
	$if macos && arm64 {
		source := r'module main
fn C.exit(int)
struct OwnershipDropEntry {
    name string
    type_name string
    optional_wrapper bool
}
struct Generator {
mut:
    cur_return_node_id int = -1
    ownership_return_index int
    ownership_seen_return_sources map[string]bool
    ownership_propagation_index int
    cur_return_drops []OwnershipDropEntry
    pending_return_scope_drops []OwnershipDropEntry
}
fn (mut g Generator) gen_node(id int, returning bool) {
    if !returning {
        return
    } else {
        old_return_node_id := g.cur_return_node_id
        old_return_drops := g.cur_return_drops.clone()
        g.cur_return_node_id = id
        g.cur_return_drops = [OwnershipDropEntry{name: "temporary", type_name: "int"}]
        defer {
            g.cur_return_node_id = old_return_node_id
            g.cur_return_drops = old_return_drops
        }
        if id % 2 == 0 { return }
        if id % 3 == 0 { return }
    }
}
fn record_order(mut sequence []int, register bool, early bool) {
    defer { sequence << 1 }
    if register { defer(fn) { sequence << 2 } }
    defer { sequence << 3 }
    if early { return }
}
fn main() {
    mut empty := Generator{}
    for id in 1 .. 8 {
        empty.gen_node(id, false)
        if empty.cur_return_node_id != -1 || empty.cur_return_drops.len != 0 { C.exit(1) }
        empty.gen_node(id, true)
        if empty.cur_return_node_id != -1 || empty.cur_return_drops.len != 0 { C.exit(1) }
    }
    mut generator := Generator{
        cur_return_node_id: 9822
        ownership_return_index: 17
        ownership_seen_return_sources: {"seen": true}
        ownership_propagation_index: 19
        cur_return_drops: [OwnershipDropEntry{name: "original", type_name: "string", optional_wrapper: true}]
        pending_return_scope_drops: [OwnershipDropEntry{name: "pending", type_name: "int"}]
    }
    for id in 1 .. 8 {
        generator.gen_node(id, false)
        if generator.cur_return_node_id != 9822 || generator.cur_return_drops.len != 1 { C.exit(2) }
        generator.gen_node(id, true)
        if generator.cur_return_node_id != 9822 || generator.cur_return_drops.len != 1 { C.exit(2) }
        entry := generator.cur_return_drops[0]
        if entry.name != "original" || entry.type_name != "string" || !entry.optional_wrapper { C.exit(3) }
        if generator.ownership_return_index != 17 || generator.ownership_propagation_index != 19
            || !generator.ownership_seen_return_sources["seen"] { C.exit(4) }
        if generator.pending_return_scope_drops.len != 1
            || generator.pending_return_scope_drops[0].name != "pending" { C.exit(5) }
    }
    for register in [false, true] {
        for early in [false, true] {
            mut sequence := [99]
            record_order(mut sequence, register, early)
            if register {
                if sequence.len != 4 || sequence[0] != 99 || sequence[1] != 3 || sequence[2] != 2 || sequence[3] != 1 { C.exit(6) }
            } else {
                if sequence.len != 3 || sequence[0] != 99 || sequence[1] != 3 || sequence[2] != 1 { C.exit(7) }
            }
        }
    }
}
'
		for building_v in [false, true] {
			path := os.join_path(os.vtmp_dir(), 'arm64_array_deferred_clone_${building_v}_${os.getpid()}.v')
			output := path.all_before_last('.')
			defer {
				os.rm(path) or {}
				os.rm(output) or {}
			}
			os.write_file(path, source)!
			mut preferences := pref.new_preferences()
			preferences.backend = 'arm64'
			mut p := parser.Parser.new(preferences)
			mut a := p.parse_file(path)
			assert p.diagnostics.len == 0, p.diagnostics.str()
			mut tc := types.TypeChecker.new(a)
			tc.building_v_fast = building_v
			tc.collect(a)
			if !building_v {
				tc.annotate_types()
			}
			assert tc.errors.len == 0, tc.errors.str()
			if building_v {
				_, _, errors := transform.transform_with_used_opt_config_scoped_workers_checked(mut a, tc, map[string]bool{}, false, true, false, true)
				assert errors.len == 0, errors.str()
			} else {
				transform.transform(mut a, tc)
			}
			m := ssa.build_with_used(a, map[string]bool{}, tc)
			mut g := Gen.new(m)
			g.gen()
			g.write_and_link(output)
			result := os.exec([output])
			assert result.exit_code == 0, 'exit ${result.exit_code}: ${result.output}'
		}
	}
}

fn test_native_array_fixtures() {
	$if macos && arm64 {
		dir := os.join_path(os.vtmp_dir(), 'arm64_array_batch_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		os.cp(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', 'native_array.vv'), path)!
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		// The full transformer marks array appends before SSA sees the infix node.
		for i, node in a.nodes {
			if node.kind == .infix && node.op == .left_shift && node.children_count == 2 {
				if typ := tc.expr_type(a.child(&node, 0)) {
					if typ.name().starts_with('[]') {
						a.nodes[i].value = 'push'
					}
				}
			}
		}
		m := ssa.build_with_used(a, map[string]bool{}, tc)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		for name in ['managed', 'bulk', 'builder'] {
			result := os.exec([output, name])
			assert result.exit_code == 0, 'fixture ${name}: ${result.exit_code}: ${result.output}'
		}
	}
}
