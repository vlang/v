// vtest ownership
import os

const filter_cleanup_source = r'
fn count(keys []int) int {
	nums := keys.filter(it < 100)
	return nums.len
}

fn read(values []int) int {
	return values.len
}

fn sorted_count(keys []int) int {
	mut nums := keys.filter(it < 100)
	nums.sort()
	assert nums[0] == 1
	return read(nums)
}

fn selected(keys []int) []int {
	return keys.filter(it < 100)
}

fn check_returned(keys []int) {
	nums := selected(keys)
	assert nums.len == 2
	assert nums[0] == 3
}

fn check_strings(keys []string) {
	names := keys.filter(it.len < 3)
	assert names.len == 2
	assert names[0] == "a"
}

fn main() {
	keys := [3, 1, 101]
	rejected := [101, 102]
	names := ["a".repeat(1), "b".repeat(2), "c".repeat(3)]
	eprintln("BEGIN local")
	assert count(keys) == 2
	eprintln("END local")
	eprintln("BEGIN empty")
	assert count(rejected) == 0
	eprintln("END empty")
	eprintln("BEGIN sorted")
	assert sorted_count(keys) == 2
	eprintln("END sorted")
	eprintln("BEGIN returned")
	check_returned(keys)
	eprintln("END returned")
	eprintln("BEGIN strings")
	check_strings(names)
	eprintln("END strings")
	assert keys[0] == 3
	assert keys[1] == 1
	assert rejected.len == 2
	assert names[0] == "a"
	assert names[1] == "bb"
}
'

fn test_filter_locals_release_their_independent_storage() {
	root := os.join_path(os.vtmp_dir(), 'filter_cleanup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, filter_cleanup_source)!
	for mode in [['-no-parallel'], []string{}] {
		result := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
			'-autofree', '-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		for region, expected in {
			'local':    1
			'empty':    1
			'sorted':   1
			'returned': 1
			'strings':  3
		} {
			trace := result.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${result.output}'
		}
	}
}
