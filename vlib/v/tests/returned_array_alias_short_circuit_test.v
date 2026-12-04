import os

fn test_return_alias_in_short_circuit_result_fallback() {
	path := os.join_path(os.vtmp_dir(), 'v3_return_alias_short_circuit_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	source := 'type Mapper = fn ([]int) []int
type MapperOrInt = Mapper | int
fn helper(values []int) []int { return values.clone() }
fn passthrough(values []int) []int { return values }
fn gate() !bool { return error("closed") }
fn nested_and(values []int, helper MapperOrInt) []int {
	if helper is Mapper && (gate() or { return helper(values) }) {}
	return values.clone()
}
fn nested_or(values []int, helper MapperOrInt) []int {
	if helper !is Mapper || (gate() or { return helper(values) }) {}
	return values.clone()
}
fn main() {
	and_original := [1, 2]
	mut and_alias := nested_and(and_original, MapperOrInt(Mapper(passthrough)))
	and_alias[0] = 9
	or_original := [1, 2]
	mut or_alias := nested_or(or_original, MapperOrInt(Mapper(passthrough)))
	or_alias[0] = 9
}
'
	os.write_file(path, source)!
	result := os.exec([@VEXE, '-check', path])
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: ')
		&& it.contains('immutable'))
	for assignment in ['and_alias[0] = 9', 'or_alias[0] = 9'] {
		offset := source.index(assignment) or { panic('missing ${assignment} in the fixture') }
		line := source[..offset].count('\n') + 1
		location := '${os.file_name(path)}:${line}:'
		assert diagnostics.any(it.contains(location)), result.output
	}
}
