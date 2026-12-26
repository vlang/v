import os

// With -autofree, a slice that a function gets as a parameter and puts in a struct literal argument,
// such as `f(items: items)`, is not copied if the callee only reads the struct.
const autofree_borrowed_slice_field_arg_source = "import os

@[params]
struct Config {
	lengths []int
	names   []string
	max     int
}

struct Keep {
mut:
	names  []string
	config Config
}

fn counts(lengths []int, max int) ![]int {
	mut result := []int{len: max + 1}
	for i, l in lengths {
		if l > max {
			return error('too long: item \${i}')
		}
		result[l]++
	}
	return result
}

// Like compress.huffman.flat_table().
fn table(cfg Config) !int {
	c := counts(cfg.lengths, cfg.max)!
	mut sum := 0
	for i, l in cfg.lengths {
		sum += c[l] * i
	}
	return sum
}

fn length(cfg Config) int {
	return cfg.lengths.len + cfg.names.len
}

fn build(lengths []int) !int {
	t := table(lengths: lengths, max: 9)!
	return t
}

fn count_names(names []string) int {
	return length(Config{ names: names })
}

fn keep(mut k Keep, names []string) {
	keep_names(mut k, names: names)
	keep_config(mut k, Config{ names: names })
}

fn keep_names(mut k Keep, cfg Config) {
	k.names = cfg.names
}

fn keep_config(mut k Keep, cfg Config) {
	k.config = cfg
}

fn give_back(names []string) []string {
	return names_of(names: names)
}

fn names_of(cfg Config) []string {
	return cfg.names
}

fn kept(n int) (Keep, []string) {
	names := ['a'.repeat(n), 'b'.repeat(n), 'c'.repeat(n)]
	mut k := Keep{}
	keep(mut k, names[1..])
	return k, give_back(names[..2])
}

fn main() {
	n := os.args.len + 20
	lengths := [n % 2, 2, 3, 2]
	names := ['x'.repeat(n), 'y'.repeat(n), 'z']
	mut total := 0
	eprintln('BEGIN trailing')
	for _ in 0 .. 3 {
		total += build(lengths[1..])!
	}
	eprintln('END trailing')
	eprintln('BEGIN error')
	for _ in 0 .. 3 {
		total += build([12, 13][..1]) or { 0 }
	}
	eprintln('END error')
	eprintln('BEGIN literal')
	for _ in 0 .. 3 {
		total += count_names(names[..2])
	}
	eprintln('END literal')
	eprintln('BEGIN direct')
	for _ in 0 .. 3 {
		total += length(lengths: lengths[1..3])
	}
	eprintln('END direct')
	assert total == 27, total.str()
	k, back := kept(n)
	mut other := []string{}
	for i in 0 .. 60 {
		other << 'q'.repeat(n - 1 + i % 3)
	}
	assert k.names == ['b'.repeat(n), 'c'.repeat(n)] && k.config.names == k.names
	assert back == ['a'.repeat(n), 'b'.repeat(n)]
	assert names[1] == 'y'.repeat(n) && lengths[1..] == [2, 3, 2]
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_borrowed_slice_field_arg() {
	root := os.join_path(os.vtmp_dir(), 'autofree_borrowed_slice_field_arg_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_borrowed_slice_field_arg_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['trailing', 'literal', 'direct'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
