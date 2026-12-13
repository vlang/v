import os

const autofree_map_result_source = "struct Person {
	name string
}

fn same(s string) string {
	return s
}

fn names(nums []int) int {
	strs := nums.map(it.str())
	return strs.len
}

fn make_names(nums []int) []string {
	return nums.map(it.str())
}

fn returned(nums []int) {
	strs := make_names(nums)
	assert strs.len == 3 && strs[0] == '1' && strs[2] == '3'
}

fn interpolated(nums []int) {
	strs := nums.map('n\${it}')
	assert strs[2] == 'n3'
}

fn borrowed(words []string) {
	copies := words.map(it)
	assert copies[0] == 'ab' && copies[1] == 'cd'
}

fn passthrough(words []string) {
	copies := words.map(same(it))
	assert copies[0] == 'ab' && copies[1] == 'cd'
}

fn fields(people []Person) {
	got := people.map(it.name)
	assert got[0] == 'ann' && got[1] == 'bob'
}

fn captured(nums []int, word string) {
	got := nums.map(word)
	assert got.len == 3 && got[2] == 'w'
}

fn interpolated_borrow(nums []int, word string) {
	got := nums.map('\${word}')
	assert got.len == 3 && got[0] == 'borrowed' && got[2] == 'borrowed'
}

fn mapped_bytes(words []string) {
	got := words.map(it.bytes())
	assert got.len == 2
	assert got[0].len == 2 && got[0][0] == 97 && got[1][1] == 100
}

fn lengths(nums []int) int {
	sizes := nums.map(it.str()).map(it.len)
	return sizes.len
}

fn main() {
	nums := [1, 2, 3]
	eprintln('BEGIN names')
	n := names(nums)
	eprintln('END names')
	assert n == 3
	eprintln('BEGIN returned')
	returned(nums)
	eprintln('END returned')
	eprintln('BEGIN interpolated')
	interpolated(nums)
	eprintln('END interpolated')
	words := ['ab'.clone(), 'cd'.clone()]
	eprintln('BEGIN borrowed')
	borrowed(words)
	eprintln('END borrowed')
	eprintln('BEGIN passthrough')
	passthrough(words)
	eprintln('END passthrough')
	eprintln('BEGIN mapped_bytes')
	mapped_bytes(words)
	eprintln('END mapped_bytes')
	people := [Person{'ann'.clone()}, Person{'bob'.clone()}]
	eprintln('BEGIN fields')
	fields(people)
	eprintln('END fields')
	word := 'w'.repeat(1)
	eprintln('BEGIN captured')
	captured(nums, word)
	eprintln('END captured')
	shared_word := 'borrowed'.clone()
	eprintln('BEGIN interpolated_borrow')
	interpolated_borrow(nums, shared_word)
	eprintln('END interpolated_borrow')
	assert shared_word == 'borrowed'
	eprintln('BEGIN lengths')
	l := lengths(nums)
	eprintln('END lengths')
	assert l == 3
	assert words[0] == 'ab' && words[1] == 'cd'
	assert people[1].name == 'bob'
	assert word == 'w'
}
"

const autofree_allocation_prefixes = ['_v_malloc ', 'malloc_noscan ', 'malloc_uncollectable ',
	'vcalloc ', 'vcalloc_noscan ']

fn autofree_map_allocations(trace string) int {
	mut count := 0
	for line in trace.split_into_lines() {
		for prefix in autofree_allocation_prefixes {
			if line.starts_with(prefix) {
				count++
				break
			}
		}
	}
	return count
}

// A fresh mapped value is pushed without a clone, a borrowed one is cloned, and
// the result is released with its elements, so every region frees what it allocates.
fn test_autofree_releases_map_results_and_fresh_mapped_values() {
	root := os.join_path(os.vtmp_dir(), 'autofree_map_result_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_map_result_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'-d', 'trace_free', '-d', 'trace_malloc', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'names':               4
			'returned':            4
			'interpolated':        4
			'borrowed':            3
			'passthrough':         3
			'mapped_bytes':        3
			'fields':              3
			'captured':            4
			'interpolated_borrow': 4
			'lengths':             5
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			assert autofree_map_allocations(trace) == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
