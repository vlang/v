module amd64

$if linux && amd64 {
	import os
	import v.parser
	import v.pref
	import v.ssa
	import v.types
}

fn test_native_mut_fixed_array_parameters_preserve_element_sizes_and_values() {
	$if linux && amd64 {
		source := 'module main
fn C.exit(int)
struct Cache {
mut:
    pointers [4096]voidptr
    values [4096]string
    canary i64
}
fn cache_value(value string, slot int, mut pointers [4096]voidptr, mut values [4096]string) string {
    if pointers[slot] == voidptr(value.str) && values[slot].len == value.len {
        return values[slot]
    }
    pointers[slot] = voidptr(value.str)
    values[slot] = value
    return value
}
fn forward(value string, slot int, mut pointers [4096]voidptr, mut values [4096]string) string {
    return cache_value(value, slot, mut pointers, mut values)
}
fn main() {
    mut cache := Cache{canary: 123456789}
    first := "first string"
    second := "second string"
    if forward(first, 17, mut cache.pointers, mut cache.values) != first { C.exit(1) }
    if forward(second, 18, mut cache.pointers, mut cache.values) != second { C.exit(2) }
    if forward(first, 17, mut cache.pointers, mut cache.values) != first { C.exit(3) }
    if cache.values[17] != first || cache.values[18] != second { C.exit(4) }
    if forward(second, 4095, mut cache.pointers, mut cache.values) != second { C.exit(5) }
    if cache.canary != 123456789 || cache.values[4095] != second { C.exit(6) }
}
'
		path := os.join_path(os.vtmp_dir(), 'amd64_mut_fixed_array_${os.getpid()}.v')
		output := path.all_before_last('.')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.write_file(path, source) or { panic(err) }
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		m := ssa.build_with_used(a, map[string]bool{}, tc)
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		result := os.exec([output])
		assert result.exit_code == 0, result.output
	}
}
