import os
import v.tempname

fn test_map_container_key_types() ! {
	dir := os.join_path(os.vtmp_dir(), 'map_keys_${tempname.unique_token()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	args := [@VEXE, '-nocolor', '-o', os.join_path(dir, 'out.c'), path]
	for key in ['[]int', 'map[int]int', '[2][]int', 'Ints', 'Table'] {
		for generic in [false, true] {
			body := if generic {
				'fn make_map[K]() { _ := map[K]int{} }\nfn main() { make_map[${key}]() }'
			} else {
				'fn main() { _ := map[${key}]int{} }'
			}
			os.write_file(path, 'type Ints = []int\ntype Table = map[int]int\n' + body)!
			result := os.exec(args)
			assert result.exit_code != 0, body
			assert result.output.contains('map key type `') && result.output.contains('not supported'), result.output
		}
	}
	os.write_file(path, 'fn main() { _ := map[[2]int][]map[int]int{} }')!
	valid := os.exec(args)
	assert valid.exit_code == 0, valid.output
}
