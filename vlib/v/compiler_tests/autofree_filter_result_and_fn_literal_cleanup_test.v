import arrays.parallel
import os
import v.tempname

const autofree_modes = [['-no-parallel'], []string{}]

fn run_autofree_modes(source string, flags []string, args ...string) []os.Result {
	return parallel.amap(autofree_modes, fn [source, flags, args] (mode []string) os.Result {
		name := if mode.len > 0 { 'serial' } else { 'parallel' }
		output := os.join_path(os.dir(source), name + $if windows { '.exe' } $else { '' })
		// The cleanup cases share a build per mode but need separate free traces.
		if args.len > 0 && os.is_file(output) {
			return os.exec([output, ...args])
		}
		return os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			...flags, ...mode, '-o', output, 'run', source, ...args])
	}, workers: 2)
}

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
	for i, out in run_autofree_modes(source, ['-d', 'trace_free']) {
		mode := autofree_modes[i]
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
	for i, out in run_autofree_modes(source, []string{}) {
		mode := autofree_modes[i]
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

const autofree_cleanup_root = os.join_path(os.vtmp_dir(), 'autofree_cleanup_cases_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(autofree_cleanup_root) or {}
}

fn run_autofree_cleanup_case(name string) ![]os.Result {
	source := os.join_path(autofree_cleanup_root, 'main.v')
	if !os.is_file(source) {
		os.mkdir_all(autofree_cleanup_root)!
		os.write_file(source, autofree_fn_literal_cleanup_source + autofree_array_append_branch_source)!
	}
	return run_autofree_modes(source, ['-no-memory-limit', '-d', 'trace_free'], name)
}

const autofree_array_append_branch_source = '
fn check_if() {
	mut values := []string{cap: 6}
	eprintln("BEGIN if")
	for i in 0 .. 3 {
		values << if i % 2 == 0 { make(i + 1) } else { make(i + 2) }
	}
	eprintln("END if")
	assert values == ["a", "b", "aaa", "bbb", "aaa", "bbb"]
}

fn check_else_if() {
	mut values := []string{cap: 6}
	eprintln("BEGIN else_if")
	for i in 0 .. 3 {
		values << if i == 0 { make(1) } else if i == 1 { make(2) } else { make(3) }
	}
	eprintln("END else_if")
	assert values == ["a", "b", "aa", "bb", "aaa", "bbb"]
}

fn check_match() {
	mut values := []string{cap: 6}
	eprintln("BEGIN match")
	for i in 0 .. 3 {
		values << match i {
			0 { make(1) }
			1 { make(2) }
			else { make(3) }
		}
	}
	eprintln("END match")
	assert values == ["a", "b", "aa", "bb", "aaa", "bbb"]
}

fn check_nested() {
	mut values := []string{cap: 8}
	eprintln("BEGIN nested")
	for i in 0 .. 4 {
		values << (if i < 2 {
			if i == 0 { make(1) } else { make(2) }
		} else {
			match i {
				2 {
					n := i + 1
					make(n)
				}
				else { make(4) }
			}
		})
	}
	eprintln("END nested")
	assert values == ["a", "b", "aa", "bb", "aaa", "bbb", "aaaa", "bbbb"]
}

struct OptionalStrings {
mut:
	values ?[]string
}

fn check_optional() ! {
	mut holder := OptionalStrings{
		values: []string{cap: 12}
	}
	eprintln("BEGIN optional")
	for i in 0 .. 3 {
		holder.values or { return error("none") } << if i % 2 == 0 { make(i + 1) } else { make(i + 2) }
	}
	for i in 0 .. 3 {
		holder.values or { return error("none") } << (match i {
			0 { make(1) }
			1 { make(2) }
			else { make(3) }
		})
	}
	eprintln("END optional")
	values := holder.values or { return error("none") }
	assert values == ["a", "b", "aaa", "bbb", "aaa", "bbb", "a", "b", "aa", "bb", "aaa", "bbb"]
}

fn borrow(values []int) []int {
	return values
}

fn mixed_return(values []int, fresh bool) []int {
	if fresh {
		return [5, 6]
	}
	return values
}

fn nested_return(values []int, first bool, second bool) []int {
	return if first {
		if second {
			return values
		}
		[5, 6]
	} else {
		[7, 8]
	}
}

fn make_ints(n int) []int {
	return [n, n + 1]
}

fn check_borrowed(flag bool) {
	first := [1, 2]
	second := [3, 4]
	mut values := []int{cap: 16}
	values << if flag { first } else { second }
	values << match flag {
		true { first }
		else { second }
	}
	values << if flag { borrow(first) } else { borrow(second) }
	values << match flag {
		true { borrow(first) }
		else { borrow(second) }
	}
	values << if flag { mixed_return(first, false) } else { mixed_return(second, false) }
	values << match flag {
		true { mixed_return(first, false) }
		else { mixed_return(second, false) }
	}
	values << if flag { nested_return(first, true, true) } else { nested_return(second, true, true) }
	values << match flag {
		true { nested_return(first, true, true) }
		else { nested_return(second, true, true) }
	}
	assert first == [1, 2]
	assert second == [3, 4]
	assert values.len == 16
	for i in 0 .. 8 {
		assert values[i * 2] == if flag { 1 } else { 3 }
		assert values[i * 2 + 1] == if flag { 2 } else { 4 }
	}
}

fn check_mixed_borrowed(flag bool) {
	first := [1, 2]
	second := [3, 4]
	mut values := []int{cap: 4}
	values << if flag { first } else { make_ints(5) }
	values << match flag {
		true { second }
		else { make_ints(7) }
	}
	assert first == [1, 2]
	assert second == [3, 4]
	assert values == [1, 2, 3, 4]
}

fn check_append_branches() {
	check_if()
	check_else_if()
	check_match()
	check_nested()
	check_optional() or { panic(err) }
	check_borrowed(true)
	check_borrowed(false)
	check_mixed_borrowed(true)
}
'

fn test_autofree_releases_array_buffers_from_append_branches() {
	for i, out in run_autofree_cleanup_case('append')! {
		mode := autofree_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		// Capacity is reserved before each region, so each append frees exactly the
		// returned array buffer. Its string elements stay alive in the destination.
		for region, expected in {
			'if':       3
			'else_if':  3
			'match':    3
			'nested':   4
			'optional': 6
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const autofree_fn_literal_cleanup_source = r"@[has_globals]
module main

__global shared_text string
__global shared_values []string

struct T {
mut:
 n int
}
fn make(n int) []string { return ['a'.repeat(n), 'b'.repeat(n)] }
fn run(mut t T, f fn (mut t T) !) { f(mut t) or {} }
fn named(mut t T) ! {
 names := make(3)
 t.n += names.len
}
fn check_original() {
 mut t := T{}
 k := 3
 eprintln('BEGIN named')
 run(mut t, named)
 eprintln('END named')
 eprintln('BEGIN capture')
 run(mut t, fn [k] (mut t T) ! {
  names := make(k)
  t.n += names.len
 })
 eprintln('END capture')
 eprintln('BEGIN anon')
 run(mut t, fn (mut t T) ! {
  names := make(2)
  t.n += names.len
 })
 eprintln('END anon')
 eprintln('BEGIN literal')
 run(mut t, fn (mut t T) ! {
  names := ['a'.repeat(t.n), 'b'.repeat(t.n + 1)]
  t.n += names.len
 })
 eprintln('END literal')
 eprintln('BEGIN string')
 run(mut t, fn (mut t T) ! {
  name := 'c'.clone()
  t.n += name.len
 })
 eprintln('END string')
 assert t.n == 9
 value := 'captured'.clone()
 callback := fn [value] () {
  local := value.clone()
  assert local == 'captured'
  assert value == 'captured'
 }
 eprintln('BEGIN retainedcapture')
 callback()
 callback()
 eprintln('END retainedcapture')
}

fn fail() ! { return error('expected') }
fn named_error(mut t T) ! {
 names := make(3)
 t.n += names.len
 fail()!
}
fn wrap(value string) []string { return [value] }
fn wrap_array(value []string) [][]string { return [value] }
fn choose(n int) []string {
 if n > 0 { return ['c'.repeat(n)] }
 return ['d'.clone()]
}
fn wrap_global() []string { return [shared_text] }
fn mixed_array(fresh bool, values []string) []string {
 if fresh { return ['fresh'.clone()] }
 return values
}
fn mixed_global(mode int) []string {
 if mode == 0 { return ['fresh'.clone()] }
 if mode == 1 { return shared_values.clone() }
 return shared_values
}
fn mixed_elements(fresh bool, value string) []string {
 if fresh { return ['fresh'.clone()] }
 return [value]
}
fn invoke(f fn () []string) {
 eprintln('BEGIN returned')
 values := f()
 assert values[0] == 'aa'
 assert values[1] == 'bb'
 eprintln('END returned')
}
fn check_paths() {
 mut t := T{}
 eprintln('BEGIN early')
 run(mut t, fn (mut t T) ! {
  names := make(2)
  if t.n == 0 { t.n += names.len; return }
  assert false
 })
 eprintln('END early')
 eprintln('BEGIN namederror')
 run(mut t, named_error)
 eprintln('END namederror')
 eprintln('BEGIN error')
 run(mut t, fn (mut t T) ! {
  names := make(2)
  t.n += names.len
  fail()!
 })
 eprintln('END error')
 eprintln('BEGIN loops')
 run(mut t, fn (mut t T) ! {
  for i in 0 .. 2 {
   values := make(2)
   t.n += values.len
   if i == 0 { continue }
   break
  }
 })
 eprintln('END loops')
 eprintln('BEGIN nested')
 outer := fn () {
  inner := fn () {
   local := make(2)
   assert local[1] == 'bb'
  }
  inner()
 }
 outer()
 eprintln('END nested')
 borrowed := make(2)
 callback := fn (values []string) {
  assert values[0] == 'aa'
  local := values[1].clone()
  assert local == 'bb'
 }
 eprintln('BEGIN borrowed')
 callback(borrowed)
 callback(borrowed)
 assert borrowed[1] == 'bb'
 eprintln('END borrowed')
 branch_callback := fn (n int) {
  values := choose(n)
  assert values.len == 1
 }
 eprintln('BEGIN branches')
 branch_callback(0)
 branch_callback(2)
 eprintln('END branches')
 eprintln('BEGIN sourcealias')
 source := 'source'.clone()
 {
  wrapped := wrap(source)
  assert wrapped[0] == 'source'
 }
 assert source == 'source'
 {
  wrapped := wrap_array(borrowed)
  assert wrapped[0][1] == 'bb'
 }
 assert borrowed[0] == 'aa'
 assert borrowed[1] == 'bb'
 shared_text = 'global'.clone()
 shared_values = make(2)
 {
  wrapped := wrap_global()
  assert wrapped[0] == 'global'
 }
 assert shared_text == 'global'
 {
  wrapped := mixed_array(false, borrowed)
  assert wrapped[0] == 'aa'
 }
 assert borrowed[0] == 'aa'
 eprintln('BEGIN mixedglobal')
 {
  wrapped := mixed_global(2)
  assert wrapped[0] == 'aa'
 }
 eprintln('END mixedglobal')
 assert shared_values[0] == 'aa'
 {
  wrapped := mixed_elements(false, source)
  assert wrapped[0] == 'source'
 }
 assert source == 'source'
 eprintln('END sourcealias')
 eprintln('BEGIN returncall')
 invoke(fn () []string {
  values := make(2)
  return values
 })
 eprintln('END returncall')
}

fn main() {
 match arguments()[1] {
  'append' { check_append_branches() }
  'literal' {
   check_original()
   check_paths()
  }
  else { panic('unknown cleanup case') }
 }
}
"

fn test_autofree_preserves_literal_cleanup_identity() {
	for i, out in run_autofree_cleanup_case('literal')! {
		mode := autofree_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'named':           3
			'capture':         3
			'anon':            3
			'literal':         3
			'string':          1
			'retainedcapture': 2
			'early':           3
			'error':           3
			'namederror':      3
			'loops':           6
			'nested':          3
			'borrowed':        2
			'branches':        4
			'mixedglobal':     0
			'returned':        0
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
