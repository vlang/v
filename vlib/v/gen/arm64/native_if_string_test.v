// vtest build: macos && arm64

module arm64

import os
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types

fn test_native_if_string_fixtures() {
	$if macos && arm64 {
		dir := os.join_path(os.vtmp_dir(), 'arm64_if_string_batch_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		output := os.join_path(dir, 'program')
		os.cp(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', 'native_if_string.vv'), path)!
		mut preferences := pref.new_preferences()
		preferences.backend = 'arm64'
		mut p := parser.Parser.new(preferences)
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		transform.transform(mut a, tc)
		m := ssa.build_with_options(a, map[string]bool{}, tc, ssa.BuildOptions{
			target: ssa.TargetData{ os: 'macos', arch: 'arm64' }
		})
		assert m.instrs.any(it.op == .inline_string_init)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		for name in ['string_branches', 'pointer_staging'] {
			result := os.exec([output, name])
			assert result.exit_code == 0, 'fixture ${name}: ${result.exit_code}: ${result.output}'
		}
	}
}
