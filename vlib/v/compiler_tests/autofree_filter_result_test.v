import os

const autofree_filter_result_source = r"fn plain(keys []int) int {
 nums := keys.filter(it < 100)
 return nums.len
}
fn sorted(keys []int) int {
 mut nums := keys.filter(it < 100)
 nums.sort()
 assert nums.len == 2 && nums[0] == 1 && nums[1] == 3
 return nums.len
}
fn length(values []int) int { return values.len }
fn passed(keys []int) int {
 nums := keys.filter(it < 100)
 n := length(nums)
 assert nums[0] == 3
 return n
}
fn make_filtered(keys []int) []int { return keys.filter(it < 100) }
fn returned(keys []int) {
 nums := make_filtered(keys)
 assert nums.len == 2 && nums[0] == 3 && nums[1] == 1
}
fn make_filtered_local(keys []int) []int {
 nums := keys.filter(it < 100)
 return nums
}
fn returned_local(keys []int) {
 nums := make_filtered_local(keys)
 assert nums.len == 2 && nums[0] == 3
}
fn aliased(keys []int) {
 nums := keys.filter(it < 100)
 alias := nums
 assert alias.len == 2 && alias[0] == 3
 assert nums.len == 2 && nums[1] == 1
}
fn chained(keys []int) int {
 nums := keys.filter(it < 100).filter(it > 1)
 assert nums.len == 1 && nums[0] == 3
 return nums.len
}
fn filtered_strings(words []string) {
 chosen := words.filter(it.len > 1)
 assert chosen[0] == 'ab'
 assert chosen[1] == 'cd'
}
fn borrowed(keys []int) int {
 nums := &keys
 return nums.len
}
@[manualfree]
fn manual(keys []int) {
 nums := keys.filter(it < 100)
 assert nums.len == 2
 unsafe { nums.free() }
}
type NumberList = []int
fn (values NumberList) filter(keep bool) []int {
 if keep { return values }
 return []int{}
}
fn custom_filter(values NumberList) {
 { alias := values.filter(true) assert alias[0] == 3 }
 assert values[0] == 3
}
fn main() {
 keys := [3, 1, 200]
 eprintln('BEGIN plain')
 assert plain(keys) == 2
 eprintln('END plain')
 eprintln('BEGIN sorted')
 assert sorted(keys) == 2
 eprintln('END sorted')
 eprintln('BEGIN passed')
 assert passed(keys) == 2
 eprintln('END passed')
 eprintln('BEGIN returned')
 returned(keys)
 eprintln('END returned')
 eprintln('BEGIN localreturn')
 returned_local(keys)
 eprintln('END localreturn')
 eprintln('BEGIN alias')
 aliased(keys)
 eprintln('END alias')
 eprintln('BEGIN chained')
 assert chained(keys) == 1
 eprintln('END chained')
 eprintln('BEGIN borrowed')
 assert borrowed(keys) == 3
 eprintln('END borrowed')
 eprintln('BEGIN manual')
 manual(keys)
 eprintln('END manual')
 words := ['ab'.clone(), 'cd'.clone(), 'x'.clone()]
 eprintln('BEGIN strings')
 filtered_strings(words)
 eprintln('END strings')
 assert words[0] == 'ab'
 assert words[1] == 'cd'
 assert keys == [3, 1, 200]
 values := NumberList([3, 1, 200])
 custom_filter(values)
 assert values[0] == 3
}
"

fn test_autofree_releases_filter_results_and_preserves_sources() {
	root := os.join_path(os.vtmp_dir(), 'autofree_filter_result_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_filter_result_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'plain':       1
			'sorted':      1
			'passed':      1
			'returned':    1
			'localreturn': 1
			'alias':       2
			'chained':     2
			'borrowed':    0
			'manual':      1
			'strings':     3
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

fn test_autofree_filter_clones_owned_elements_and_rejects_missing_clone() {
	root := os.join_path(os.vtmp_dir(), 'autofree_filter_elements_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, '@[has_globals]
module main
__global clones int
__global frees int
struct Tracked { id int data []int }
fn (value Tracked) clone() Tracked {
 unsafe { clones++ }
 return Tracked{value.id, value.data.clone()}
}
fn (value &Tracked) free() {
 unsafe { frees++ value.data.free() }
}
fn filtered(values []Tracked) {
 selected := values.filter(it.id < 3)
 assert selected.len == 2
 assert selected[0].data[0] == 11
 assert selected[1].data[0] == 22
}
fn main() {
 values := [Tracked{1, [11]}, Tracked{2, [22]}, Tracked{3, [33]}]
 filtered(values)
 assert unsafe { clones } == 2
 assert unsafe { frees } == 2
 assert values[0].data[0] == 11
 assert values[1].data[0] == 22
 assert values[2].data[0] == 33
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
	os.write_file(source, 'interface Resource {
 data []int
}
struct Payload { data []int }
fn main() {
 values := [Resource(Payload{[1]})]
 selected := values.filter(it.data.len > 0)
 assert selected.len == 1
}
')!
	bad := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none', '-o',
		os.join_path(root, 'rejected'), source])
	assert bad.exit_code != 0, bad.output
	assert bad.output.contains('cannot filter array elements'), bad.output
	assert bad.output.contains('has no `clone()` method'), bad.output
}
