// vtest ownership
import os

fn test_autofree_struct_named_c_array_fields() {
	dir := os.join_path(os.vtmp_dir(), 'autofree_struct_c_array_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	input := os.join_path(dir, 'main.v')
	binary := os.join_path(dir, 'program' + $if windows { '.exe' } $else { '' })
	// Keep the exact name C even when this test runner is compiled in a batch.
	for marker in ['', ' implements IClone'] {
		os.write_file(input, 'struct C${marker} {
	n string
}
type Cs = []C
struct DirectArray {
	cs []C
}
struct AliasedArray {
	cs Cs
}
fn direct_array_length(n int) int {
	value := DirectArray{cs: [C{"y".repeat(n)}]}
	length := value.cs.len
	return length
}
fn aliased_array_length(n int) int {
	value := AliasedArray{cs: Cs([C{"z".repeat(n)}])}
	length := value.cs.len
	return length
}
fn main() {
	assert direct_array_length(5) == 1
	assert aliased_array_length(7) == 1
	println("ok")
}
')!
		result := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-o', binary, 'run',
			input])
		assert result.exit_code == 0, '${marker}: ${result.output}'
		assert result.output.trim_space() == 'ok', result.output
	}
}
