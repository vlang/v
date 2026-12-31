import os

// With -autofree, `all << name` copies `name` too if `all` has an alias type, such as
// `type Names = []string`. The array must not keep memory that the end of the scope frees.
const autofree_alias_array_append_source = "import os
type Names = []string
type Items = []It
type Nested = []Names
type Str = string
type Strs = []Str
struct It { name string }
struct Ho { mut: all Names items Items }
fn (mut h Ho) add(name string) { h.all << name }
fn add(mut a Names, name string) { a << name }
fn mk(n int, i int) string { return 'k'.repeat(n) + '\${i}' }
fn use(a Names, n int, w int) { pad := [mk(n, 7), mk(n, 8), mk(n, 9)]
	assert a.len == w && pad.len == 3
	 for i, x in a {
	assert x == mk(n, i), x
	 } }
fn uit(a Items, n int, w int) { pad := [mk(n, 7), mk(n, 8), mk(n, 9)]
	assert a.len == w && pad.len == 3
	 for i, x in a {
	assert x.name == mk(n, i), x.name
	 } }
fn r_local(n int) { mut a := Names([]string{}) for i in 0 .. 3 { s := mk(n, i) a << s } use(a, n, 3) }
fn r_fresh(n int) { mut a := Names([]string{}) for i in 0 .. 3 { a << mk(n, i) } use(a, n, 3) }
fn r_struct(n int) { mut a := Items([]It{}) for i in 0 .. 3 { s := It{mk(n, i)} a << s } uit(a, n, 3) }
fn r_loop(n int) { src := [It{mk(n, 0)}, It{mk(n, 1)}] mut a := Items([]It{}) for x in src { a << x } uit(a, n, 2)
	assert src[1].name == mk(n, 1)
	 }
fn r_many(n int) { src := [mk(n, 0), mk(n, 1)] mut a := Names([]string{}) a << src use(a, n, 2)
	assert src[1] == mk(n, 1)
	 }
fn r_many2(n int) { src := Names([mk(n, 0), mk(n, 1)]) mut a := []string{} a << src use(a, n, 2)
	assert src[1] == mk(n, 1)
	 }
fn r_many3(n int) { src := Names([mk(n, 0), mk(n, 1)]) mut a := Names([]string{}) a << src use(a, n, 2)
	assert src[1] == mk(n, 1)
	 }
fn r_nested(n int) { mut o := Nested([]Names{}) for _ in 0 .. 2 { x := Names([mk(n, 0), mk(n, 1)]) o << x } use(o[0], n, 2) use(o[1], n, 2) }
fn r_field(n int) { mut h := Ho{} for i in 0 .. 3 { s := mk(n, i) h.all << s h.items << It{s} } use(h.all, n, 3) uit(h.items, n, 3) }
fn r_mut(n int) { mut a := Names([]string{}) mut h := Ho{} for i in 0 .. 3 { s := mk(n, i) add(mut a, s) h.add(s) } use(a, n, 3) use(h.all, n, 3) }
fn r_elem(n int) { src := [mk(n, 0), mk(n, 1)] mut a := Names([]string{}) a << src[0] a << src[1] use(a, n, 2)
	assert src[1] == mk(n, 1)
	 }
fn main() {
	n := os.args.len + 5
	for _ in 0 .. 3 { r_local(n) }
	for _ in 0 .. 3 { r_fresh(n) }
	for _ in 0 .. 3 { r_struct(n) }
	for _ in 0 .. 3 { r_loop(n) }
	for _ in 0 .. 3 { r_many(n) }
	for _ in 0 .. 3 { r_many2(n) }
	for _ in 0 .. 3 { r_many3(n) }
	for _ in 0 .. 3 { r_nested(n) }
	for _ in 0 .. 3 { r_field(n) }
	for _ in 0 .. 3 { r_mut(n) }
	for _ in 0 .. 3 { r_elem(n) }
	println('ok')
}
"

fn test_autofree_alias_array_append() {
	root := os.join_path(os.vtmp_dir(), 'autofree_alias_array_append_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_alias_array_append_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
