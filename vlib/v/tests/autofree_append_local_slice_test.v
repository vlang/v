import os

// With -autofree, `out << f()` frees the array that `f` returns as a slice of a local array,
// after its items are appended.
const autofree_append_local_slice_source = "import os
fn octets(v u8) []u8 {
	b := [v, v]!
	return b[..]
}
fn part(v u8) []u8 {
	mut b := [4]u8{}
	b[1] = v
	return b[1..3]
}
fn dyn(v u8) []u8 { b := [v, v] return b[..] }
fn dyn2(v u8) []u8 { return [v, v] }
fn cond(v u8) []u8 { b := [v, v]! if v > 9 { return []u8{} } return b[..] }
struct Bu { mut: out []u8 }
fn (mut b Bu) add(v u8) { b.out << octets(v) }
fn wrap(v u8) []u8 { return octets(v) }
fn ln(a []u8) int { return a.len }
fn opt(v u8) ![]u8 { b := [v, v]! if v > 90 { return error('big') } return b[..] }
fn param(b []u8) []u8 { return b[..1] }
fn alias(b []u8) []u8 { c := b return c[..1] }
@[manualfree]
fn manual(b []u8) []u8 { c := unsafe { b } return unsafe { c[..1] } }
struct Inner {
	n [4]u8
}

struct Outer {
	inner Inner
}

union Bits {
mut:
	u u32
	b [4]u8
}

fn bits(v u8) []u8 {
	unsafe {
		mut u := Bits{
			u: u32(v) * 0x01010101
		}
		return u.b[..]
	}
}

fn deep(v u8) []u8 {
	o := Outer{Inner{[v, v, v, v]!}}
	return o.inner.n[1..3]
}

fn main() {
	keep := [u8(1), 2, 3]
	n := os.args.len + 5
	k := u8(n)
	mut out := []u8{cap: 200}
	mut b := Bu{out: []u8{cap: 200}}
	mut t := 0
	mut fields := []u8{cap: 100}
	eprintln('BEGIN bits')
	for _ in 0 .. 3 { fields << bits(k) }
	eprintln('END bits')
	eprintln('BEGIN deep')
	for _ in 0 .. 3 { fields << deep(k) }
	eprintln('END deep')
	assert fields.len == 18 && fields.all(it == k)
	eprintln('BEGIN octets')
	for _ in 0 .. 3 { out << octets(k) }
	eprintln('END octets')
	eprintln('BEGIN part')
	for _ in 0 .. 3 { out << part(k) }
	eprintln('END part')
	eprintln('BEGIN dyn')
	for _ in 0 .. 3 { out << dyn(k) }
	eprintln('END dyn')
	eprintln('BEGIN dyn2')
	for _ in 0 .. 3 { out << dyn2(k) }
	eprintln('END dyn2')
	eprintln('BEGIN cond')
	for _ in 0 .. 3 { out << cond(k) }
	eprintln('END cond')
	eprintln('BEGIN field')
	for _ in 0 .. 3 { b.add(k) }
	eprintln('END field')
	eprintln('BEGIN wrap')
	for _ in 0 .. 3 { out << wrap(k) }
	eprintln('END wrap')
	eprintln('BEGIN local')
	for _ in 0 .. 3 { a := octets(k) t += a.len }
	eprintln('END local')
	eprintln('BEGIN len')
	for _ in 0 .. 3 { t += octets(k).len }
	eprintln('END len')
	eprintln('BEGIN arg')
	for _ in 0 .. 3 { t += ln(octets(k)) }
	eprintln('END arg')
	eprintln('BEGIN loop')
	for _ in 0 .. 3 { for x in octets(k) { t += int(x) } }
	eprintln('END loop')
	eprintln('BEGIN optp')
	for _ in 0 .. 3 { p := fn (mut o []u8, k u8) ! { o << opt(k)! } p(mut out, k) or {} }
	eprintln('END optp')
	for _ in 0 .. 3 { out << param(keep) out << alias(keep) out << manual(keep) }
	assert keep == [u8(1), 2, 3]
	assert out.len == 51
	assert out[0] == k && out[35] == k
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_append_local_slice() {
	root := os.join_path(os.vtmp_dir(), 'autofree_append_local_slice_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_append_local_slice_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['bits', 'deep', 'octets', 'part', 'dyn', 'dyn2', 'cond', 'field', 'wrap',
			'local', 'len', 'arg', 'loop', 'optp'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
