import os

const autofree_owned_aggregate_source = r"struct Box {
 data []int
 text string
}
fn owned_array() {
 a := [1, 2, 3]
 assert a[1] == 2
}
fn nested_arrays() {
 a := [[1, 2], [3]]
 assert a[0][1] == 2
}
fn boxed_alias(n int) {
 a := Box{[1, 2], 'x'.repeat(n)}
 b := a
 assert a.text == 'xx'
 assert b.data[1] == 2
}
fn identity(a Box) Box { return a }
fn returned_alias(n int) {
 a := Box{[1, 2], 'y'.repeat(n)}
 if n > 0 {
  b := identity(a)
  assert b.data[1] == 2
 }
 assert a.text == 'yy'
}
fn return_alias(n int) Box {
 a := Box{[1, 2], 'z'.repeat(n)}
 return identity(a)
}
fn returned_local(n int) {
 a := return_alias(n)
 assert a.text == 'zz'
 assert a.data[1] == 2
}
fn reverse_alias(n int) {
 mut b := Box{[1, 2], 'q'.repeat(n)}
 if n > 0 {
  a := Box{[1, 2], 'r'.repeat(n)}
  b = identity(a)
 }
 assert b.text == 'rr'
 assert b.data[1] == 2
}
fn direct_nested_alias(n int) {
 a := Box{[1, 2], 'd'.repeat(n)}
 if n > 0 {
  b := a
  assert b.text == 'dd'
 }
 assert a.data[1] == 2
 assert a.text == 'dd'
}
fn borrowed_pointer(n int) {
 a := Box{[1, 2], 'p'.repeat(n)}
 if n > 0 {
  b := &a
  assert b.text == 'pp'
 }
 assert a.text == 'pp'
}
fn main() {
 eprintln('BEGIN directnested')
 direct_nested_alias(2)
 eprintln('END directnested')
 eprintln('BEGIN pointer')
 borrowed_pointer(2)
 eprintln('END pointer')
 eprintln('BEGIN reverse')
 reverse_alias(2)
 eprintln('END reverse')
 eprintln('BEGIN returnedlocal')
 returned_local(2)
 eprintln('END returnedlocal')
 eprintln('BEGIN array')
 owned_array()
 eprintln('END array')
 eprintln('BEGIN nested')
 nested_arrays()
 eprintln('END nested')
 eprintln('BEGIN alias')
 boxed_alias(2)
 eprintln('END alias')
 eprintln('BEGIN returned')
 returned_alias(2)
 eprintln('END returned')
}
"

fn test_autofree_drops_owned_aggregate_storage_and_retains_aliases() {
	root := os.join_path(os.vtmp_dir(), 'autofree_owned_aggregates_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_owned_aggregate_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'array':         1
			'nested':        3
			'alias':         4
			'returned':      4
			'reverse':       6
			'returnedlocal': 2
			'directnested':  4
			'pointer':       2
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const autofree_owned_field_read_source = r"struct Plain {
mut:
	values []string
}

struct Optional {
mut:
	values ?[]string
}

fn plain_read(n int) {
	mut holder := Plain{
		values: []string{cap: 4}
	}
	holder.values << 'a'.repeat(n)
	values := holder.values
	holder.values << 'b'.repeat(n)
	assert values == ['aa']
	assert holder.values == ['aa', 'bb']
}

fn optional_read(n int) ! {
	mut holder := Optional{
		values: []string{cap: 4}
	}
	holder.values or { return error('none') } << 'c'.repeat(n)
	values := holder.values or { return error('none') }
	holder.values or { return error('none') } << 'd'.repeat(n)
	assert values == ['cc']
	assert holder.values or { return error('none') } == ['cc', 'dd']
}

fn branch_read(n int, flag bool) {
	mut holder := Plain{
		values: []string{cap: 4}
	}
	holder.values << 'e'.repeat(n)
	values := if flag { holder.values } else { ['f'.repeat(n)] }
	holder.values << 'g'.repeat(n)
	assert values == if flag { ['ee'] } else { ['ff'] }
	assert holder.values == ['ee', 'gg']
}

fn main() {
	plain_read(2)
	optional_read(2) or { panic(err) }
	branch_read(2, true)
	branch_read(2, false)
	println('done')
}
"

fn test_autofree_clones_owned_field_reads_of_live_aggregates() {
	root := os.join_path(os.vtmp_dir(), 'autofree_owned_field_read_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_owned_field_read_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'done', '${mode}: ${out.output}'
	}
}
