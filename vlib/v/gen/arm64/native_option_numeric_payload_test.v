// vtest build: macos && arm64

module arm64

$if macos && arm64 {
	import os
	import v.parser
	import v.pref
	import v.ssa
	import v.transform
	import v.types
}

fn test_native_option_numeric_payloads_keep_their_values() {
	$if macos && arm64 {
		source := r'module main
fn C.exit(int)
fn of32(ok bool) ?f32 { if ok { return 0.25 } return none }
fn of64(ok bool, x f32) ?f64 { if ok { return x } return none }
fn oi128(ok bool) ?i128 { if ok { return -5 } return none }
fn ou128(ok bool) ?u128 { if ok { return 7 } return none }
fn oint(ok bool) ?int { if ok { return -3 } return none }
fn main() {
    if (of32(true) or { 9 }) != f32(0.25) { C.exit(1) }
    if (of32(false) or { 9 }) != f32(9) { C.exit(2) }
    if (of64(true, f32(0.5)) or { 9 }) != 0.5 { C.exit(3) }
    if (oi128(true) or { 0 }) != i128(-5) { C.exit(6) }
    if (oi128(false) or { 1 }) != i128(1) { C.exit(7) }
    if (ou128(true) or { 0 }) != u128(7) { C.exit(8) }
    if (oint(true) or { 0 }) != -3 { C.exit(4) }
}
'
		for building_v in [false, true] {
			path := os.join_path(os.vtmp_dir(), 'arm64_option_numeric_${building_v}_${os.getpid()}.v')
			output := path.all_before_last('.')
			defer {
				os.rm(path) or {}
				os.rm(output) or {}
			}
			os.write_file(path, source) or { panic(err) }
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
			assert result.exit_code == 0, 'building_v=${building_v} exit ${result.exit_code}: ${result.output}'
		}
	}
}
