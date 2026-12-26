import os

// These cases verify -autofree cleanup for the cluster of returned-array,
// string-argument and unsafe-view regressions around V 0.5.3.
struct AutofreeClusterCase {
	name   string
	source string
}

const autofree_cluster_cases = [
	AutofreeClusterCase{
		name:   'array_search_needle'
		source: "import os\nfn new_name(n int) string { return 'k'.repeat(n) }\nfn main() {\n\tn := os.args.len + 5\n\tnames := ['a', 'b']\n\tmut t := 0\n\teprintln('BEGIN')\n\tfor _ in 0 .. 3 {\n\t\tif names.contains(new_name(n)) { t++ }\n\t\tif new_name(n) in names { t++ }\n\t\tt += names.index(new_name(n))\n\t}\n\teprintln('END')\n\tprintln(t)\n}\n"
	}
	AutofreeClusterCase{
		name:   'byte_method_arg'
		source: "import os\nfn starts_with_digit(s string) bool { return s[0].is_digit() }\nfn main() {\n\tn := os.args.len + 5\n\tmut t := 0\n\teprintln('BEGIN')\n\tfor _ in 0 .. 3 { if starts_with_digit('k'.repeat(n)) { t++ } }\n\teprintln('END')\n\tprintln(t)\n}\n"
	}
	AutofreeClusterCase{
		name:   'fresh_string_if_branch'
		source: "import os\nstruct Item { name string }\nfn (i Item) text() string { return ' ITEM \${i.name}' }\nfn main() {\n\titem := Item{'k'.repeat(os.args.len + 5)}\n\tmut t := 0\n\teprintln('BEGIN')\n\tfor _ in 0 .. 3 {\n\t\ts := if item.name.len > 1 { item.text() } else { '' }\n\t\tt += s.len\n\t}\n\teprintln('END')\n\tprintln(t)\n}\n"
	}
	AutofreeClusterCase{
		name:   'smartcast_err_free'
		source: "struct TextError { text string }\nfn (e TextError) msg() string { return e.text }\nfn (e TextError) code() int { return 1 }\nfn fail() ! { return TextError{'failed'} }\nfn main() {\n\teprintln('BEGIN')\n\tfail() or { if err is TextError { unsafe { err.free() } } }\n\teprintln('END')\n\tprintln('done')\n}\n"
	}
	AutofreeClusterCase{
		name:   'split_full_delimiter'
		source: "fn main() {\n\tlit := 'abc'.substr_unsafe(0, 3)\n\tassert lit == 'abc'\n\tunsafe { lit.free() }\n\tmut n := 0\n\teprintln('BEGIN')\n\tfor _ in 0 .. 20 {\n\t\tt := '::'.clone()\n\t\ta := t.split('::')\n\t\tn += a.len\n\t}\n\teprintln('END')\n\tprintln(n)\n}\n"
	}
	AutofreeClusterCase{
		name:   'append_fixed_array_slice'
		source: "fn octets(v u8) []u8 { b := [v, v]! return b[..] }\nfn main() {\n\teprintln('BEGIN')\n\t{\n\t\tmut out := []u8{}\n\t\tout << octets(3)\n\t\tprintln(out.len)\n\t}\n\teprintln('END')\n}\n"
	}
	AutofreeClusterCase{
		name:   'trailing_struct_field'
		source: "import os\n@[params]\nstruct Options { name string }\nfn size(o Options) int { return o.name.len }\nfn main() { n := os.args.len + 3 eprintln('BEGIN') println(size(name: 'x'.repeat(n))) eprintln('END') }\n"
	}
	AutofreeClusterCase{
		name:   'borrowed_array_call'
		source: "fn bytes() []u8 { return unsafe { 'ab'.str.vbytes(2) } }\nfn main() {\n\teprintln('BEGIN')\n\t{\n\t\tmut out := []u8{}\n\t\tout << bytes()\n\t\tassert out.len == 2 && out[0] == 97\n\t}\n\teprintln('END')\n}\n"
	}
	AutofreeClusterCase{
		name:   'append_returned_const_array'
		source: "const data = [u8(1), 2, 3]\nfn bytes() []u8 { return data }\nfn main() {\n\teprintln('BEGIN')\n\t{\n\t\tmut out := []u8{}\n\t\tout << bytes()\n\t\tout << data\n\t\tassert out.len == 6 && out[5] == 3\n\t}\n\teprintln('END')\n\tassert data[1] == 2\n}\n"
	}
	AutofreeClusterCase{
		name:   'retained_struct_field'
		source: "import os\n@[params]\nstruct Options { name string }\nfn name(o Options) string { return o.name }\nfn main() {\n\tn := os.args.len + 3\n\teprintln('BEGIN')\n\t{\n\t\ts := name(name: 'x'.repeat(n))\n\t\tassert s.len == n && s[0] == 120\n\t}\n\teprintln('END')\n}\n"
	}
]

fn autofree_trace_counts(output string) (int, int) {
	mut allocs := 0
	mut frees := 0
	for line in output.split_into_lines() {
		if line.starts_with('vcalloc ') || line.starts_with('_v_malloc ')
			|| line.starts_with('malloc_noscan ') {
			allocs++
		} else if line.starts_with('free ptr:') {
			frees++
		}
	}
	return allocs, frees
}

fn test_autofree_ownership_cluster_regressions() {
	root := os.join_path(os.vtmp_dir(), 'autofree_ownership_cluster_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for case in autofree_cluster_cases {
		source := os.join_path(root, '${case.name}.v')
		bin := os.join_path(root, case.name)
		os.write_file(source, case.source)!
		build := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-autofree', '-gc',
			'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', '-o', bin,
			source])
		assert build.exit_code == 0, '${case.name}: ${build.output}'
		out := os.exec([bin])
		assert out.exit_code == 0, '${case.name}: ${out.output}'
		region := out.output.all_after('BEGIN\n').all_before('END\n')
		allocs, frees := autofree_trace_counts(region)
		assert allocs > 0 && allocs == frees, '${case.name}: ${allocs} allocs, ${frees} frees\n${out.output}'
	}
}
