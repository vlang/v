import os

struct Af39Case {
	name   string
	source string
	flags  []string
	check  bool // compare allocations and frees inside the BEGIN/END trace region
}

fn af39_trace_counts(output string) (int, int) {
	mut allocs := 0
	mut frees := 0
	for line in output.split_into_lines() {
		if line.starts_with('vcalloc ') || line.starts_with('_v_malloc ')
			|| line.starts_with('malloc_noscan ') || line.starts_with('malloc ') {
			allocs++
		} else if line.starts_with('free ptr:') {
			frees++
		}
	}
	return allocs, frees
}

const af39_cases = [
	Af39Case{
		name:   'map_read_fresh_key'
		source: "fn name(i int) string { return 'v\${i}' }\nfn main() {\n\tm := {'v1': 1}\n\teprintln('BEGIN')\n\tprintln(m[name(1)])\n\teprintln('END')\n}\n"
		flags:  []
		check:  true
	}
	Af39Case{
		name:   'shadowed_fn_value'
		source: "struct User { name string }\nfn fresh(u &User) string { return 'fresh \${u.name}' }\nfn borrowed(u &User) string { return unsafe { u.name } }\nfn pick(fresh fn (&User) string, u &User, k int) string { return if k == 0 { fresh(u) } else { '' } }\nfn main() {\n\tu := &User{name: 'user \${arguments().len}'}\n\tmut total := 0\n\tfor _ in 0 .. 3 {\n\t\ts := pick(borrowed, u, 0)\n\t\ttotal += s.len\n\t}\n\tprintln(u.name)\n\tprintln(total)\n}\n"
		flags:  []
		check:  false
	}
	Af39Case{
		name:   'map_comparison_scope_drops'
		source: "fn main() {\n\tn := 1\n\told := {'port': 'a\${n}'}\n\tnew := {'port': 'b\${n}'}\n\tif n == 1 {\n\t\ttitle := 'compare \${n}'\n\t\tchanged := old != new\n\t\tprintln(title)\n\t\tprintln(changed)\n\t}\n\tif n == 1 {\n\t\ttitle := 'done \${n}'\n\t\tprintln(title)\n\t}\n}\n"
		flags:  []
		check:  false
	}
	Af39Case{
		name:   'iface_conversion_scope_drops'
		source: "import io\nstruct Src {}\nfn (mut s Src) read(mut buf []u8) !int { return 0 }\nfn main() {\n\tn := 1\n\tmut src := Src{}\n\tr := io.Reader(&src)\n\tprintln(r is io.Reader)\n\tif n == 1 {\n\t\ttitle := 'done \${n}'\n\t\tprintln(title)\n\t}\n}\n"
		flags:  []
		check:  false
	}
	Af39Case{
		name:   'embed_file_clone_constant'
		source: 'const light = \$embed_file(@FILE)\nconst night = \$embed_file(@FILE)\nfn page(dark bool) string {\n\tp := if dark { night } else { light }\n\treturn p.to_string()\n}\nfn main() { println(page(true).len > 10) }\n'
		flags:  []
		check:  false
	}
	Af39Case{
		name:   'embed_file_clone_field'
		source: 'import v.embed_file\nstruct App { page embed_file.EmbedFileData }\nfn (a &App) page() embed_file.EmbedFileData { return a.page }\nfn main() {\n\tapp := App{\$embed_file(@FILE)}\n\tprintln(app.page().to_string().len > 10)\n}\n'
		flags:  []
		check:  false
	}
	Af39Case{
		name:   'manual_free_not_doubled'
		source: "struct Buffer { mut: data &u8 = unsafe { nil } }\nfn (mut b Buffer) free() { unsafe { free(b.data) } }\nfn main() {\n\tmut b := Buffer{unsafe { malloc(16) }}\n\tb.free()\n\tprintln('ok')\n}\n"
		flags:  []
		check:  false
	}
	Af39Case{
		name:   'dump_returned_value'
		source: "fn find(id int) []string { names := ['n\${id}'] return dump(names) }\nfn main() { println(find(1)) }\n"
		flags:  []
		check:  false
	}
	Af39Case{
		name:   'slice_of_call_result'
		source: "fn name(i int) string { return 'v\${i}' }\nfn size(s string) int { return s.len }\nfn main() { eprintln('BEGIN') println(size(name(1)[0..1])) eprintln('END') }\n"
		flags:  []
		check:  true
	}
	Af39Case{
		name:   'any_comparison_call_result'
		source: "fn name(i int) string { return 'v\${i}' }\nfn main() { names := [name(1), name(2)] eprintln('BEGIN') println(names.any(it == name(3))) eprintln('END') }\n"
		flags:  []
		check:  true
	}
	Af39Case{
		name:   'result_call_in_concat'
		source: "fn text(i int) !string { return 'v\${i}' }\nfn size(s string) int { return s.len }\nfn main() { eprintln('BEGIN') println(size('0.' + text(1)!)) eprintln('END') }\n"
		flags:  []
		check:  true
	}
	Af39Case{
		name:   'slices_in_interpolation'
		source: "fn cut(s string) string { return '\${s[2..]}' + s[..2] + s[3..5] }\nfn main() { eprintln('BEGIN') println(cut('abcdef')) eprintln('END') }\n"
		flags:  []
		check:  true
	}
	Af39Case{
		name:   'single_string_interp_local'
		source: "fn main() { eprintln('BEGIN') for i in 0 .. 2 { s := 'q\${i}' x := '\${s}' assert x.len == 2 } eprintln('END') }\n"
		flags:  []
		check:  true
	}
	Af39Case{
		name:   'fn_value_in_returned_struct'
		source: "struct User { name string }\nstruct Out { s string }\nfn borrowed(u &User) string { return unsafe { u.name } }\nfn wrap(get fn (&User) string, u &User) Out { return Out{s: get(u)} }\nfn main() {\n\tu := &User{name: 'user \${arguments().len}'}\n\tmut total := 0\n\tfor _ in 0 .. 3 { o := wrap(borrowed, u) total += o.s.len }\n\tprintln(u.name)\n\tprintln(total)\n}\n"
		flags:  []
		check:  false
	}
]

fn test_autofree_af39_regressions() {
	root := os.join_path(os.vtmp_dir(), 'autofree_af39_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for case in af39_cases {
		source := os.join_path(root, '${case.name}.v')
		bin := os.join_path(root, case.name)
		os.write_file(source, case.source)!
		mut args := ['-no-retry-compilation', '-no-memory-limit', '-autofree', '-gc', 'none', '-d',
			'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', ...case.flags, '-o', bin,
			source]
		build := os.exec([@VEXE, ...args])
		assert build.exit_code == 0, '${case.name}: ${build.output}'
		out := os.exec([bin])
		assert out.exit_code == 0, '${case.name}: ${out.output}'
		if case.check {
			region := out.output.all_after('BEGIN\n').all_before('END\n')
			allocs, frees := af39_trace_counts(region)
			assert allocs > 0 && allocs == frees, '${case.name}: ${allocs} allocs, ${frees} frees\n${out.output}'
		}
	}
}
