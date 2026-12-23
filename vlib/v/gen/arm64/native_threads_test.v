// vtest build: macos && arm64

module arm64

import os
import v.flat
import v.parser
import v.pref
import v.ssa
import v.types

fn test_native_threads_fixtures() {
	$if macos && arm64 {
		dir := os.join_path(os.vtmp_dir(), 'arm64_threads_batch_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		os.cp(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', 'native_threads.vv'), path)!
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		// Only the send probe uses a detached spawn.
		mut detached_count := 0
		for i, node in a.nodes {
			if node.kind == .spawn_expr {
				call := a.node(a.child(&node, 0))
				callee := a.node(a.child(call, 0))
				if callee.value == 'send' {
					a.nodes[i].flags |= flat.node_flag_detached_spawn
					detached_count++
				}
			}
		}
		assert detached_count == 1
		m := ssa.build_with_used(a, map[string]bool{}, tc)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		for name in ['aggregate', 'detached', 'callback'] {
			result := os.exec([output, name])
			assert result.exit_code == 0, 'fixture ${name}: ${result.exit_code}: ${result.output}'
		}
	}
}
