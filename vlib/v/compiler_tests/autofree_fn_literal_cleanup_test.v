import os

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
 check_original()
 check_paths()
}
"

fn test_autofree_preserves_literal_cleanup_identity() {
	root := os.join_path(os.vtmp_dir(), 'autofree_fn_literal_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_fn_literal_cleanup_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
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
