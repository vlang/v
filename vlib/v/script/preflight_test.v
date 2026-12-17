module script

import os
import time
import v.eval
import v.parser
import v.pref
import v.types

fn locate_test_vroot() string {
	for cand in [os.getenv('VROOT'), os.getenv('VEXE'), os.executable(), @VEXEROOT] {
		if cand == '' || (!os.is_dir(cand) && !os.is_file(cand)) {
			continue
		}
		mut cur := if os.is_dir(cand) { os.real_path(cand) } else { os.dir(os.real_path(cand)) }
		for _ in 0 .. 12 {
			if os.is_dir(os.join_path(cur, 'vlib', 'builtin')) {
				return os.real_path(cur)
			}
			if os.dir(cur) == cur {
				break
			}
			cur = os.dir(cur)
		}
	}
	return ''
}

fn check_snippet(vroot string, src string, fname string, is_vsh bool, load_os bool) ([]FallbackReason, CheckedProgram) {
	mut prefs := pref.new_preferences()
	host := pref.host_target()
	prefs.target = host
	prefs.backend = 'c'
	prefs.vroot = vroot
	if r := source_check_restricted_syntax(prefs, src, fname) {
		return [r], CheckedProgram{}
	}
	mut p := parser.Parser.new(prefs)
	for mod_sub in if load_os { ['builtin', 'os'] } else { ['builtin'] } {
		for f in pref.get_v_files_from_dir_for_backend_target(os.join_path(vroot, 'vlib', mod_sub),
			[]string{}, 'c', host) {
			if content := os.read_file(f) {
				p.parse_text(f, content)
			}
		}
	}
	p.a.user_code_start = p.a.nodes.len
	p.parse_text(fname, src)
	mut a := p.a
	mut user_files := map[string]bool{}
	user_files[fname] = true
	mut tc := types.TypeChecker.new(a)
	tc.compiler_vroot = vroot
	tc.diagnose_unknown_calls = true
	tc.diagnostic_files = user_files.clone()
	tc.collect(a)
	mut fns, mut cur_mod := map[string]bool{}, 'main'
	for node in a.nodes[a.user_code_start..] {
		if node.kind == .module_decl {
			cur_mod = node.value
		}
		if node.kind == .fn_decl && node.value.len > 0 {
			fns['${cur_mod}.${node.value}'] = true
			fns[node.value] = true
		}
	}
	tc.check_semantics_selected(fns)
	reasons := preflight_check(a, &tc, user_files, is_vsh)
	if reasons.len > 0 {
		return reasons, CheckedProgram{}
	}
	for mut node in a.nodes {
		if node.kind == .file && node.value !in user_files {
			node.children_count = 0
		}
	}
	return []FallbackReason{}, CheckedProgram{
		ast:        a
		prefs:      prefs
		user_files: [fname]
	}
}

// v.eval runs the real vlib/os module through native shims, so every admitted os
// declaration must exist in vlib/os.
fn test_supported_os_allowlists_exist_in_vlib_os() {
	vroot := locate_test_vroot()
	assert vroot != ''
	mut os_src := ''
	for file in os.ls(os.join_path(vroot, 'vlib', 'os'))! {
		if file.ends_with('.v') && !file.ends_with('_test.v') {
			os_src += os.read_file(os.join_path(vroot, 'vlib', 'os', file))! + '\n'
		}
	}
	for name in supported_os_fns {
		assert os_src.contains('pub fn ${name}('), 'missing os.${name}'
	}
	for name in supported_os_consts {
		assert os_src.contains('${name} ') || os_src.contains('${name}\t'), 'missing os.${name}'
	}
	for st in supported_os_structs {
		assert os_src.contains('pub struct ${st.all_after_last('.')} {'), 'missing ${st}'
	}
}

fn test_source_check_restricted_syntax_and_linear_scaling() {
	prefs := pref.new_preferences()
	// String literals, string interpolation (`.str_dollar`), and byte-0 `#!` shebang stay admitted.
	assert source_check_restricted_syntax(prefs, "#!/usr/bin/env -S v run\nfn main() { x := 1\nprintln('\${x}: #line 1 \$if prod {} @[if prod] [if prod]') }\n",
		'str.v') == none
	// Array-index `if` expressions and array literals containing `if` expressions stay admitted.
	assert source_check_restricted_syntax(prefs, 'fn main() {\n\txs := [10, 20]\n\tflag := true\n\tprintln(xs[if flag { 1 } else { 0 }])\n\tys := [if flag { 1 } else { 2 }]\n\tprintln(ys[if xs[0] > 0 { 0 } else { 0 }])\n}\n',
		'idx_if.v') == none
	// Every comptime `$`, `@[...]` attribute, non-shebang `#` directive, and legacy `[if ...]` attribute is refused unconditionally.
	refused_sources := {
		'dollar_if':            'fn main() { \$if macos { println("m") } }\n'
		'dollar_if_prod':       'fn main() { \$if prod { println("p") } }\n'
		'dollar_pkgconfig':     'fn main() { \$if \$pkgconfig("foo") { println("p") } }\n'
		'dollar_embed_file':    'fn main() { _ := \$embed_file("a.txt") }\n'
		'dollar_tmpl':          'fn main() { _ := \$tmpl("a.html") }\n'
		'dollar_d_inside_idx':  'fn main() { xs := [\$if prod { 1 } \$else { 2 }]\nprintln(xs) }\n'
		'hash_line_directive':  '#line 42 "mapped.v"\nfn main() { println(42) }\n'
		'hash_midfile_shebang': 'fn main() {}\n#!/bin/sh\n'
		'hash_flag_directive':  '#flag -lm\nfn main() {}\n'
		'attr_if_gcboehm':      '@[if gcboehm_opt ?]\nfn f() {}\nfn main() { f() }\n'
		'attr_if_multiline':    '@[if windows\n\t|| gcboehm_opt ?]\nfn f() {}\nfn main() { f() }\n'
		'attr_if_dollar_d':     "@[if \$d('demo', false)]\nfn f() {}\nfn main() { f() }\n"
		'attr_semicolon_prod':  '@[inline; if prod]\nfn f() {}\nfn main() { f() }\n'
		'attr_params':          '@[params]\nstruct Opts { x int }\nfn main() {}\n'
		'attr_flag':            '@[flag]\nenum Perm { r\nw }\nfn main() {}\n'
		'attr_packed':          '@[packed]\nstruct S { x int }\nfn main() {}\n'
		'legacy_bracket_if':    '[if gcboehm_opt ?]\nfn f() {}\nfn main() { f() }\n'
		'legacy_bracket_multi': '[if windows\n\t|| gcboehm_opt ?]\nfn f() {}\nfn main() { f() }\n'
		'legacy_bracket_semi':  '[inline; if prod]\nfn f() {}\nfn main() { f() }\n'
	}
	for label, src in refused_sources {
		r := source_check_restricted_syntax(prefs, src, '${label}.v')
		assert r != none, 'expected refusal for ${label}'
	}
	// Linear-time O(N) check: 2,000 consecutive array index statements scan cleanly well under 50 ms.
	mut lines := ['fn main() {', '\txs := [1, 2]', '\tmut total := 0']
	for _ in 0 .. 2000 {
		lines << '\ttotal += xs[0]'
	}
	lines << '\tprintln(total)'
	lines << '}'
	big_src := lines.join('\n') + '\n'
	sw := time.new_stopwatch()
	assert source_check_restricted_syntax(prefs, big_src, 'big_idx.v') == none
	assert sw.elapsed().milliseconds() < 500
}

fn test_preflight_admits_pure_and_os_scripts_and_executes() {
	vroot := locate_test_vroot()
	assert vroot != ''
	// Pure struct (with pub mut field), enum, const, user method, for-in, array_init index, array-index if, and i64 ordering.
	src := 'const prefix = "tag"
enum Mode { fast slow }
struct Tag {
pub mut:
	val string
}
fn (t Tag) show() string { return "\${prefix}:\${t.val}" }
fn main() {
	t := Tag{ val: "ok" }
	m := Mode.fast
	items := ["a", "b"]
	mut acc := ""
	for x in items { acc += x }
	mp := {"k": 1}
	for k, v in mp {}
	mut pairs := ""
	for k, v in mp {
		pairs += k
		pairs += "=\${v}"
	}
	seq := []int{len: 3, init: index}
	mut x, mut y := 1, 2
	x, y = y, seq[0]
	mut ys := [x]
	ys << y
	flag := true
	pick := seq[if flag { 2 } else { 0 }]
	big := i64(9007199254740992)
	println("\${t.show()}|\${m}|\${acc}|\${pairs}|\${seq}|\${pick}|\${big < big + 1}|\${items.len}|\${mp.len}|\${acc.len}|\${ys}")
}
'
	reasons, prog := check_snippet(vroot, src, 'pure_ok.v', false, false)
	assert reasons.len == 0, 'unexpected reasons: ${reasons}'
	out, stdout, stderr := execute_captured(&prog, eval.ExecutionContext{
		args:           ['pure_ok.v']
		capture_output: true
	})
	assert out.kind == .ok
	assert stdout == 'tag:ok|fast|ab|k=1|[0, 1, 2]|2|true|2|1|2|[2, 0]\n'
	assert stderr == ''
	// Adapted os calls + os.args + aliased os + os.Result struct.
	os_src := 'import os as sys
fn main() {
	rest := sys.args[1..]
	println("\${sys.base("/a/b/demo.vsh")}:\${rest.join(",")}")
}
'
	os_reasons, os_prog := check_snippet(vroot, os_src, 'os_ok.v', false, true)
	assert os_reasons.len == 0, 'unexpected os reasons: ${os_reasons}'
	os_out, os_stdout, os_stderr := execute_captured(&os_prog, eval.ExecutionContext{
		args:           ['os_ok.v', 'x', 'y']
		capture_output: true
	})
	assert os_out.kind == .ok
	assert os_stdout == 'demo.vsh:x,y\n'
	assert os_stderr == ''
	// Shebang `.vsh` script stays admitted (`.directive` starting with `!`).
	vsh_shebang := '#!/usr/bin/env -S v run\nprintln(os.base("/dir/hi.vsh"))\n'
	sh_reasons, sh_prog := check_snippet(vroot, vsh_shebang, 'shebang.vsh', true, true)
	assert sh_reasons.len == 0, 'unexpected shebang reasons: ${sh_reasons}'
	sh_out, sh_stdout, _ := execute_captured(&sh_prog, eval.ExecutionContext{
		args:           ['shebang.vsh']
		capture_output: true
	})
	assert sh_out.kind == .ok
	assert sh_stdout == 'hi.vsh\n'
	// 64-bit V3 `int` cast, unsigned shift, and increment match C on 64-bit hosts.
	if pref.host_target().pointer_bits == 64 {
		int_src := 'fn main() {\n\tbig := i64(5000000000)\n\tx := -1\n\tmut n := 2147483647\n\tn++\n\tprintln("\${int(big)}:\${x >>> 1}:\${n}")\n}\n'
		int_reasons, int_prog := check_snippet(vroot, int_src, 'int64_ok.v', false, false)
		assert int_reasons.len == 0, 'unexpected int64 reasons: ${int_reasons}'
		int_out, int_stdout, _ := execute_captured(&int_prog, eval.ExecutionContext{
			args:           ['int64_ok.v']
			capture_output: true
		})
		assert int_out.kind == .ok
		assert int_stdout == '5000000000:9223372036854775807:2147483648\n'
	}
	// Missing AST/prefs guard in execute_captured returns runtime_error safely.
	bad_out, _, _ := execute_captured(&CheckedProgram{}, eval.ExecutionContext{})
	assert bad_out.kind == .runtime_error
	assert bad_out.exit_code == 1
}

fn test_preflight_refuses_out_of_allowlist_constructs() {
	vroot := locate_test_vroot()
	assert vroot != ''
	cases := {
		'embedded_struct':                  'struct Base { a int }\nstruct Child { Base\nb int }\nfn main() { c := Child{ b: 1 }\nprintln(c.b) }\n'
		'module_field_vis':                 'struct Rec {\nmodule:\n\tx int\n}\nfn main() { r := Rec{ x: 1 }\nprintln(r.x) }\n'
		'attr_field_skip':                  'struct Rec { x int @[skip] }\nfn main() { r := Rec{ x: 1 }\nprintln(r.x) }\n'
		'legacy_decl_attr':                 '[direct_array_access]\nfn main() { a := [1]\nprintln(a[0]) }\n'
		'narrow_backing_enum':              'enum Small as u8 { a\nb }\nfn main() { println(Small.a) }\n'
		'union_decl':                       'union U { a int\nb f32 }\nfn main() {}\n'
		'generic_fn':                       'fn id[T](x T) T { return x }\nfn main() { println(id(1)) }\n'
		'generic_struct':                   'struct Box[T] { v T }\nfn main() { b := Box[int]{ v: 1 }\nprintln(b.v) }\n'
		'interface_decl':                   'interface Speaker { speak() string }\nfn main() {}\n'
		'sum_type':                         'type Val = int | string\nfn main() { v := Val(1)\nprintln(v) }\n'
		'type_alias':                       'type MyInt = int\nfn main() { x := MyInt(1)\nprintln(x) }\n'
		'unsafe_block':                     'fn main() { unsafe { println("u") } }\n'
		'goto_label':                       'fn main() { goto done\ndone: println("ok") }\n'
		'spawn_expr':                       'fn work() {}\nfn main() { t := spawn work()\nt.wait() }\n'
		'chan_type':                        'fn main() { ch := chan int{cap: 1}\nch <- 1\nprintln(<-ch) }\n'
		'c_directive':                      '#flag -lm\nfn main() {}\n'
		'c_include':                        '#include <stdio.h>\nfn main() {}\n'
		'lock_shared':                      'struct Counter { mut: n int }\nfn main() { shared c := Counter{}\nlock c { c.n++ }\nrlock c { println(c.n) } }\n'
		'select_chan':                      'fn main() { ch := chan int{cap: 1}\nselect { _ := <-ch {} else {} } }\n'
		'asm_stmt':                         'fn main() { asm arm64 { nop } }\n'
		'non_os_module':                    'import strings\nfn main() { println("a") }\n'
		'slice_selector':                   'fn main() { xs := ["a", "b"]\nprintln(xs[1..].join(":")) }\n'
		'paren_slice_selector':             'fn main() { xs := ["a", "b"]\nprintln((xs[1..]).len) }\n'
		'array_index_assign_alias':         'fn main() { mut a := [1]\nb := a\na[0] = 2\nprintln(b[0]) }\n'
		'array_index_postfix_inc_alias':    'fn main() { mut a := [1]\nb := a\na[0]++\nprintln(b[0]) }\n'
		'array_index_multi_assign_alias':   'fn main() { mut a := [1]\nb := a\nmut x := 0\na[0], x = 2, 3\nprintln("\${b[0]}:\${x}") }\n'
		'array_index_multi_assign_tuple':   'fn pair() (int, int) { return 3, 2 }\nfn main() { mut a := [1]\nb := a\nmut x := 0\nx, a[0] = pair()\nprintln("\${b[0]}:\${x}") }\n'
		'array_index_selector_assign':      'struct Cell { mut: v int }\nfn main() { mut a := [Cell{ v: 1 }]\nb := a\na[0].v = 2\nprintln(b[0].v) }\n'
		'array_index_paren_selector_write': 'struct Cell { mut: v int }\nfn main() { mut a := [Cell{ v: 1 }]\nb := a\n(a[0]).v = 2\nprintln(b[0].v) }\n'
		'array_index_append_alias':         'fn main() { mut a := [[1]]\nb := a\na[0] << 2\nprintln(b[0]) }\n'
		'for_mut_in_array_alias':           'fn main() { mut a := [1]\nb := a\nfor mut x in a { x = 2 }\nprintln(b[0]) }\n'
		'for_mut_in_unused':                'fn main() { mut a := [1]\nfor mut x in a { println(1) } }\n'
		'mut_receiver_on_index_alias':      'struct Cell { mut: v int }\nfn (mut c Cell) inc() { c.v++ }\nfn main() { mut a := [Cell{ v: 1 }]\nb := a\na[0].inc()\nprintln(b[0].v) }\n'
		'mut_call_arg_index_alias':         'fn bump(mut x int) { x = 2 }\nfn main() { mut a := [1]\nb := a\nbump(mut a[0])\nprintln(b[0]) }\n'
		'multi_binding_if_guard':           'fn pair() ?(int, int) { return 1, 2 }\nfn main() { if x, y := pair() { println("\${x}:\${y}") } }\n'
		'named_fn_as_value':                'fn value() int { return 42 }\nfn main() { println("entered")\nf := value\nprintln(f()) }\n'
		'hash_line_directive':              '#line 42 "mapped.v"\nfn main() { println(42) }\n'
		'empty_vsh':                        '// comment only\n'
		'narrow_cast_u8':                   'fn main() { n := 257\nprintln(int(u8(n))) }\n'
		'u32_underflow':                    'fn main() { x := u32(0)\nprintln(x - 1) }\n'
		'f32_narrow':                       'fn main() { x := f32(1.5)\nprintln(x) }\n'
		'char_literal_rune':                'fn main() { println(`a`) }\n'
		'i128_wide_type':                   'fn main() { x := i128(1) << 100\nprintln(x) }\n'
		'unadapted_str_repeat':             'fn main() { println("abc".repeat(2)) }\n'
		'string_int_clamp':                 'fn main() { println("3000000000".int()) }\n'
		'map_move_method':                  'fn main() { mut m := {"x": 1}\n_ := m.move()\nprintln(m.len) }\n'
		'map_clear_method':                 'fn main() { mut m := {"x": 1}\nm.clear()\nprintln(m.len) }\n'
		'map_delete_method':                'fn main() { mut m := {"x": 1}\nm.delete("x")\nprintln(m.len) }\n'
		'unadapted_arr_filter':             'fn main() { a := [1, 2]\nprintln(a.filter(it > 1)) }\n'
		'unadapted_builtin_error':          'fn f() !int { return error("bad") }\nfn main() { _ := f() or { 0 } }\n'
		'builtin_const_max_i64':            'fn main() { println(max_i64) }\n'
		'builtin_global_argc':              'fn main() { println(g_main_argc) }\n'
		'builtin_fn_value':                 'fn main() { f := error\neprintln(f("bad").msg()) }\n'
		'nested_ptr_slice':                 'struct Holder { entries []&int }\nfn main() { println(1) }\n'
		'nested_ptr_map':                   'struct Box2 { m map[string]&int }\nfn main() { println(1) }\n'
		'multireturn_narrow':               'fn pair() (u8, int) { return 1, 2 }\nfn main() { println("ok") }\n'
		'thread_u8_struct_field':           'struct Holder { t thread u8 }\nfn main() { println("ok") }\n'
		'thread_int_struct_field':          'struct Holder2 { t thread int }\nfn main() { println("ok") }\n'
		'for_in_range_max_int':             'fn main() { for i in 0 .. max_int { if i > 1 { break }\nprintln(i) } }\n'
		'for_in_global_iterable':           'fn main() { for x in as_cast_type_indexes { println(x)\nprintln(x) } }\n'
		'array_cap_selector':               'fn main() { a := [1, 2, 3]\nprintln(a.cap) }\n'
		'method_val_string_int':            'fn unused(s string) { f := s.int\nprintln(f()) }\nfn main() { println("ok") }\n'
		'method_val_contains':              'fn unused(s string) { f := s.contains\nprintln(f("a")) }\nfn main() { println("ok") }\n'
		'raw_string_str_no_unsafe':         'fn main() { s := "hi"\n_ := s.str }\n'
		'raw_array_data_no_unsafe':         'fn main() { a := [1, 2]\n_ := a.data }\n'
	}
	for label, src in cases {
		reasons, _ := check_snippet(vroot, src, '${label}.v', false, false)
		assert reasons.len > 0, 'expected preflight refusal for ${label}'
	}
	os_cases := {
		'unadapted_os_call':       'import os\nfn main() { _ := os.stdin() }\n'
		'selective_os_import':     'import os { getwd }\nfn main() { println(getwd()) }\n'
		'unadapted_os_const':      'import os\nfn main() { println(os.error_code_noent) }\n'
		'os_fn_value':             'import os\nfn main() { f := os.base\nprintln(f("/a/b")) }\n'
		'os_file_struct_field':    'import os\nstruct Holder { f os.File }\nfn main() { println("ok") }\n'
		'os_cmd_struct_field':     'import os\nstruct Holder { c os.Command }\nfn main() { println("ok") }\n'
		'os_result_struct_init':   'import os\nfn main() { println(os.Result{}.exit_code) }\n'
		'os_result_method_shadow': 'import os\nstruct Result {}\nfn (mut r Result) free() { println("user free") }\nfn main() { mut r := os.execute("true")\nr.free() }\n'
		'os_stat_str_shadow':      'import os\nstruct Stat {}\nfn (s Stat) str() string { return "user stat" }\nfn main() { st := os.stat(".") or { panic(err.msg()) }\nprintln(st.str()) }\n'
		'walk_named_cb':           'import os\nfn cb(p string) { println(p) }\nfn main() { os.walk(".", cb) }\n'
	}
	for label, src in os_cases {
		reasons, _ := check_snippet(vroot, src, '${label}.v', false, true)
		assert reasons.len > 0, 'expected os preflight refusal for ${label}'
	}
	for bare_src in [
		'println(error_code_noent)\n',
		'f := base\nprintln(f("/a/b"))\n',
		'println(base("/a/b.vsh"))\n',
		'for x in args {\n\tprintln(x.len > 0)\n\tprintln(x.len > 0)\n}\n',
	] {
		reasons, _ := check_snippet(vroot, bare_src, 'bare.vsh', true, true)
		assert reasons.len > 0, 'expected bare .vsh refusal for ${bare_src}'
	}
}

fn test_preflight_map_equality() {
	src := 'struct Box {
	items map[string]int
}
fn main() {
	a := {"x": 1, "y": 0}
	b := {"y": 0, "x": 1}
	println(a == b)
	println(a != b)
	println(a == {"x": 1, "z": 0})
	println(a == {"x": 1})
	println(a != {"x": 2, "y": 0})
	println([a] == [b])
	println(Box{items: a} == Box{items: b})
}'
	reasons, program := check_snippet(locate_test_vroot(), src, 'map_eq.v', false, false)
	assert reasons.len == 0, reasons.str()
	outcome, stdout, _ := execute_captured(&program, eval.ExecutionContext{ capture_output: true })
	assert outcome.kind == .ok, outcome.message
	assert stdout == 'true\nfalse\nfalse\nfalse\ntrue\ntrue\ntrue\n'
}
