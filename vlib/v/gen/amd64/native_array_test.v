module amd64

import os
import v.parser
import v.pref
import v.ssa
import v.types

fn test_native_array_fixtures() {
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_array_batch_${os.getpid()}')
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
