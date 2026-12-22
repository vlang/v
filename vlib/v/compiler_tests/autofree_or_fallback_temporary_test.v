// vtest ownership
import arrays.parallel
import os

const or_fallback_temporary_source = r"struct Kind {
	size    int
	charset string
}

struct Column {
	name string
	kind Kind
}

fn column(i int) !Column {
	if i < 0 {
		return error('negative')
	}
	return Column{
		name: 'c'.repeat(i + 1)
		kind: Kind{i, 'u'.repeat(i + 1)}
	}
}

fn read_kind(i int) int {
	k := (column(i) or { Column{} }).kind
	return k.size + k.charset.len
}

fn C.v_prealloc_test_heap_counts(allocs &int, frees &int) int

fn live() int {
	mut a := 0
	mut f := 0
	C.v_prealloc_test_heap_counts(&a, &f)
	return a - f
}

fn main() {
	read_kind(0)
	before := live()
	for i in 0 .. 100 {
		read_kind(i)
	}
	assert live() == before, 'the result of the or fallback call leaks'
}
"

fn test_autofree_releases_or_fallback_call_result_after_field_read() {
	root := os.join_path(os.vtmp_dir(), 'autofree_or_fallback_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, or_fallback_temporary_source)!
	modes := [['-no-parallel'], []string{}]
	results := parallel.amap(modes, fn [root, source] (mode []string) os.Result {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'track_heap', '-d', 'track_heap_test_stub', ...mode, '-o',
			os.join_path(root, name), 'run', source])
	}, workers: 2)
	for i, out in results {
		assert out.exit_code == 0, '${modes[i]}: ${out.output}'
	}
}
