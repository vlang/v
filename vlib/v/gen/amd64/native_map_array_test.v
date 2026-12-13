module amd64

$if linux && amd64 {
	import os
	import v.parser
	import v.pref
	import v.ssa
	import v.transform
	import v.types
}

fn test_native_lowered_runtime_fixtures() {
	$if linux && amd64 {
		dir := os.join_path(os.vtmp_dir(), 'amd64_lowered_runtime_${os.getpid()}')
		os.mkdir_all(dir)!
		defer { os.rmdir_all(dir) or {} }
		path := os.join_path(dir, 'main.v')
		prepared_path := os.join_path(dir, 'prepared.v')
		fixtures := os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata')
		os.cp(os.join_path(fixtures, 'amd64_lowered_runtime.vv'), path)!
		os.cp(os.join_path(fixtures, 'amd64_lowered_runtime_prepared.vv'), prepared_path)!
		for building_v in [false, true] {
			output := os.join_path(dir, 'program_${building_v}')
			mut preferences := pref.new_preferences()
			preferences.backend = 'amd64'
			mut p := parser.Parser.new(preferences)
			mut a := p.parse_files([path, prepared_path])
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
			result := os.exec([output, 'local_cases'])
			assert result.exit_code == 0, 'building_v=${building_v}: ${result.exit_code}: ${result.output}'
			assert result.output.split_into_lines() == ['map_array', 'mut_container', 'optional_pointer',
				'tuple_option', 'pointer_array', 'end'], result.output

			closure := os.exec(['env', 'MallocScribble=1', output, 'closure'])
			assert closure.exit_code == 0, 'closure, building_v=${building_v}: ${closure.exit_code}: ${closure.output}'
			assert closure.output.contains('parent survived spawn'), closure.output
		}
	}
}
