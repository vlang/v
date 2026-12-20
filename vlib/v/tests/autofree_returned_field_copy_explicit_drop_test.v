import os

// A method with a value receiver that returns an array field returns a deep copy
// of it. When the element type contains a type with its own free() but no
// reference, or a clone() of its own, the caller frees the copy. When that free()
// can reach a `&T` field, which the copy shares with the source, or releases a
// resource found through a handle that the copy shares, the caller must not drop the copy.
const autofree_returned_field_copy_explicit_drop_source = "@[has_globals]
module main

__global ref_frees int
__global handle_pool []&int

struct Val {
mut:
	text string
}

@[unsafe]
fn (mut v Val) free() {
	unsafe { v.text.free() }
}

struct Col {
	name string
	val  Val
}

struct Op {
	cols []Col
}

fn count(op Op) int {
	cols := op.columns()
	return cols.len
}

fn (o Op) columns() []Col {
	return o.cols
}

struct Target {
	text string
}

// RefVal can release what its reference points to.
struct RefVal {
	target &Target
}

@[unsafe]
fn (mut v RefVal) free() {
	unsafe {
		ref_frees++
	}
}

struct RefCol {
	name string
	val  RefVal
}

struct RefOp {
	cols []RefCol
}

fn ref_count(op RefOp) int {
	cols := op.columns()
	return cols.len
}

fn (o RefOp) columns() []RefCol {
	return o.cols
}

// ClonedVal has its own clone(), which copies what its reference points to.
struct ClonedVal {
mut:
	target &Target
}

fn (v ClonedVal) clone() ClonedVal {
	return ClonedVal{&Target{v.target.text.clone()}}
}

@[unsafe]
fn (mut v ClonedVal) free() {
	unsafe {
		v.target.text.free()
		free(v.target)
	}
}

struct ClonedCol {
	name string
	val  ClonedVal
}

struct ClonedOp {
	cols []ClonedCol
}

fn cloned_count(op ClonedOp) int {
	cols := op.columns()
	return cols.len
}

fn (o ClonedOp) columns() []ClonedCol {
	return o.cols
}

// Handle has no reference, but its free() releases the resource that its id names,
// which a copy shares with the source.
struct Handle {
	id int
}

@[unsafe]
fn (mut h Handle) free() {
	unsafe {
		free(handle_pool[h.id])
		handle_pool[h.id] = nil
	}
}

struct HandleItem {
	name string
	h    Handle
}

struct HandleBox {
	items []HandleItem
}

fn handle_count(b HandleBox) int {
	items := b.items()
	return items.len
}

fn (b HandleBox) items() []HandleItem {
	return b.items
}

fn main() {
	handle_pool << unsafe { &int(malloc(8)) }
	unsafe {
		*handle_pool[0] = 42
	}
	hb := HandleBox{[HandleItem{'h'.repeat(2), Handle{0}}]}
	op := Op{[Col{'x'.repeat(3), Val{'y'.repeat(3)}}]}
	target := &Target{'t'.repeat(2)}
	rop := RefOp{[RefCol{'r'.repeat(2), RefVal{target}}]}
	mut n := 0
	eprintln('BEGIN plain')
	n += count(op)
	n += count(op)
	eprintln('END plain')
	cop := ClonedOp{[ClonedCol{'c'.repeat(2), ClonedVal{&Target{'u'.repeat(2)}}}]}
	eprintln('BEGIN cloned')
	n += cloned_count(cop)
	n += cloned_count(cop)
	eprintln('END cloned')
	eprintln('BEGIN ref')
	n += ref_count(rop)
	eprintln('END ref')
	eprintln('BEGIN handle')
	n += handle_count(hb)
	eprintln('END handle')
	assert n == 6
	// The copy shares the handle, so its free() never releases the resource.
	assert handle_pool[hb.items[0].h.id] != unsafe { nil }
	assert unsafe { *handle_pool[hb.items[0].h.id] } == 42
	assert op.cols[0].val.text == 'yyy'
	assert rop.cols[0].val.target.text == 'tt'
	assert cop.cols[0].val.target.text == 'uu'
	eprintln('ref_frees \${ref_frees}')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_frees_copied_field_with_explicit_drop() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_field_copy_explicit_drop_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_field_copy_explicit_drop_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		for name in ['plain', 'cloned'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${name}: ${out.output}'
		}
		// The copy shares `target`, so its free() never runs.
		assert out.output.contains('ref_frees 0'), out.output
	}
}
