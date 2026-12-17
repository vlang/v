module script

import os
import v.eval
import v.flat
import v.parser
import v.pref

struct ParsedFnSig {
	name        string
	recv_type   string
	param_types []string
	is_variadic bool
	ret_type    string
}

fn normalize_sig_type(raw string) string {
	mut t := raw.trim_space()
	for t.starts_with('mut ') {
		t = t[4..].trim_space()
	}
	if t.starts_with('...') {
		return '...' + normalize_sig_type(t[3..])
	}
	t = t.replace('byte', 'u8')
	if t.starts_with('!') {
		inner := normalize_sig_type(t[1..])
		return if inner == '' { '!' } else { '!' + inner }
	}
	if t.starts_with('?') {
		inner := normalize_sig_type(t[1..])
		return if inner == '' { '?' } else { '?' + inner }
	}
	if t.starts_with('&') {
		return '&' + normalize_sig_type(t[1..])
	}
	if t.starts_with('[]') {
		return '[]' + normalize_sig_type(t[2..])
	}
	if t.contains('.') && !t.starts_with('map[') && !t.starts_with('fn ') {
		return t.all_after_last('.')
	}
	return t
}

fn collect_pub_fn_sigs(a &flat.FlatAst) map[string]ParsedFnSig {
	mut out := map[string]ParsedFnSig{}
	for node in a.nodes {
		if node.kind != .fn_decl || node.op != .arrow || node.value.len == 0 {
			continue
		}
		mut recv_type := ''
		mut fn_name := node.value
		if fn_name.contains('.') {
			recv_type = fn_name.all_before_last('.')
			fn_name = fn_name.all_after_last('.')
		}
		if recv_type.len > 0 {
			continue
		}
		mut param_types := []string{}
		mut is_variadic := false
		for ci in 0 .. int(node.children_count) {
			ch := a.child_node(&node, ci)
			if ch.kind == .param {
				pt := ch.typ_text().trim_space()
				if pt.starts_with('...') {
					is_variadic = true
				}
				param_types << normalize_sig_type(pt)
			}
		}
		out[fn_name] = ParsedFnSig{
			name:        fn_name
			recv_type:   recv_type
			param_types: param_types
			is_variadic: is_variadic
			ret_type:    normalize_sig_type(node.typ_text())
		}
	}
	return out
}

fn collect_struct_fields(a &flat.FlatAst) map[string]map[string]string {
	mut out := map[string]map[string]string{}
	for node in a.nodes {
		if node.kind != .struct_decl || node.value.len == 0 {
			continue
		}
		sname := node.value.all_after_last('.')
		if sname !in out {
			out[sname] = map[string]string{}
		}
		for ci in 0 .. int(node.children_count) {
			ch := a.child_node(&node, ci)
			if ch.kind == .field_decl && ch.value.len > 0 {
				out[sname][ch.value] = normalize_sig_type(ch.typ_text())
			}
		}
	}
	return out
}

fn collect_struct_visibilities(a &flat.FlatAst) map[string]bool {
	mut out := map[string]bool{}
	for node in a.nodes {
		if node.kind == .struct_decl && node.value.len > 0 {
			out[node.value.all_after_last('.')] = node.op == .arrow
		}
	}
	return out
}

fn collect_pub_consts(a &flat.FlatAst) map[string]bool {
	mut out := map[string]bool{}
	for node in a.nodes {
		if node.kind == .const_decl && node.op == .arrow {
			for ci in 0 .. int(node.children_count) {
				ch := a.child_node(&node, ci)
				if ch.kind == .const_field && ch.value.len > 0 {
					out[ch.value] = true
				}
			}
		}
	}
	return out
}

fn test_stdlib_image_bijective_os_parity_against_preflight_and_live_vlib() {
	host := pref.host_target()
	mut prefs := pref.new_preferences()
	prefs.target, prefs.backend, prefs.vroot = host, 'c', @VEXEROOT

	// 1. Parse embedded builtin and os declaration interfaces with zero diagnostics.
	b_src := stdlib_module_interface('builtin') or { panic('missing builtin image') }
	o_src := stdlib_module_interface('os') or { panic('missing os image') }
	mut p_b := parser.Parser.new(prefs)
	p_b.parse_text('<stdlib:builtin>.vh', b_src)
	assert p_b.diagnostics.len == 0, p_b.diagnostics.str()

	mut p_img := parser.Parser.new(prefs)
	img_ast := p_img.parse_text('<stdlib:os>.vh', o_src)
	assert p_img.diagnostics.len == 0, p_img.diagnostics.str()

	// 2. Non-os stdlib modules are explicitly excluded from this image.
	for excluded in ['strings', 'strconv', 'time', 'math', 'json2', 'x.json2'] {
		assert stdlib_module_interface(excluded) == none, excluded
	}

	// 3. Bijective fn, struct, and const parity between os_decl_interface and preflight.v.
	img_sigs := collect_pub_fn_sigs(img_ast)
	img_structs := collect_struct_fields(img_ast)
	img_consts := collect_pub_consts(img_ast)
	assert img_sigs.len == supported_os_fns.len, '${img_sigs.len} != ${supported_os_fns.len}'
	for name in supported_os_fns {
		assert name in img_sigs, 'supported_os_fns `${name}` missing from stdlib_image.v'
	}
	for name, _ in img_sigs {
		assert name in supported_os_fns, 'stdlib_image.v `os.${name}` missing from supported_os_fns'
	}
	for sc in supported_os_consts {
		assert sc in img_consts, 'supported_os_consts `${sc}` missing from stdlib_image.v'
	}
	assert img_structs.len == supported_os_structs.len
	for st in supported_os_structs {
		short := st.all_after('.')
		assert short in img_structs, 'supported_os_structs `${st}` missing from stdlib_image.v'
	}

	// 4. Parse live vlib/os for host C backend and verify every single signature and struct field matches.
	mut p_live := parser.Parser.new(prefs)
	for f in pref.get_v_files_from_dir_for_backend_target(os.join_path(@VEXEROOT, 'vlib', 'os'),
		[]string{}, 'c', host) {
		if content := os.read_file(f) {
			p_live.parse_text(f, content)
		}
	}
	live_sigs := collect_pub_fn_sigs(p_live.a)
	live_structs := collect_struct_fields(p_live.a)

	for name, isig in img_sigs {
		lsig := live_sigs[name] or {
			assert false, 'os.${name} in stdlib_image.v not found in live vlib/os'
			continue
		}
		assert isig.param_types == lsig.param_types, 'os.${name} params mismatch: img=${isig.param_types} live=${lsig.param_types}'
		assert isig.is_variadic == lsig.is_variadic, 'os.${name} variadic mismatch'
		assert isig.ret_type == lsig.ret_type, 'os.${name} ret mismatch: img=${isig.ret_type} live=${lsig.ret_type}'
	}
	for sname, ifields in img_structs {
		assert sname in live_structs, 'os.${sname} missing from live vlib/os'
		assert ifields == live_structs[sname], 'os.${sname} fields mismatch: img=${ifields} live=${live_structs[sname]}'
	}
	img_os_vis := collect_struct_visibilities(img_ast)
	live_os_vis := collect_struct_visibilities(p_live.a)
	for sname, is_pub in img_os_vis {
		assert live_os_vis[sname] == is_pub, 'os.${sname} visibility mismatch'
	}
	live_os_consts := collect_pub_consts(p_live.a)
	for cname, _ in img_consts {
		assert cname in live_os_consts, 'os.${cname} pub const missing from live vlib/os'
	}

	// 5. Verify builtin struct visibilities (including private MessageError) against live vlib/builtin.
	mut p_live_b := parser.Parser.new(prefs)
	for f in pref.get_v_files_from_dir_for_backend_target(os.join_path(@VEXEROOT, 'vlib',
		'builtin'), []string{}, 'c', host) {
		if content := os.read_file(f) {
			p_live_b.parse_text(f, content)
		}
	}
	img_b_vis := collect_struct_visibilities(p_b.a)
	live_b_vis := collect_struct_visibilities(p_live_b.a)
	for sname, is_pub in img_b_vis {
		assert sname in live_b_vis, 'builtin.${sname} missing from live vlib/builtin'
		assert live_b_vis[sname] == is_pub, 'builtin.${sname} visibility mismatch: img=${is_pub} live=${live_b_vis[sname]}'
	}
	assert !img_b_vis['MessageError']
	assert img_b_vis['Error']
}

fn test_stdlib_image_gating_live_fallback_and_execution_parity() {
	hdr := qualified_stdlib_image_header()
	host := pref.host_target()
	assert hdr.schema_version == stdlib_image_schema_version
	assert hdr.compiler_vhash == @VHASH
	assert hdr.target_os == host.os && hdr.target_arch == host.arch
	assert hdr.image_id.starts_with('stdlib-${host.os}-${host.arch}-')

	// Compatibility gating: default host config allows image; opt-out, defines, or non-host target disables it.
	base_cfg := ProgramConfig{
		vroot:        @VEXEROOT
		paired_v_exe: @VEXE
	}
	assert stdlib_image_compatible(base_cfg)
	assert !stdlib_image_compatible(ProgramConfig{
		vroot:              @VEXEROOT
		allow_stdlib_image: false
	})
	assert !stdlib_image_compatible(ProgramConfig{
		vroot:        @VEXEROOT
		user_defines: ['custom']
	})
	// Build a valid alternate V root for VROOT, VEXE, and paired_v_exe bypass checks.
	alt_root := os.join_path(os.vtmp_dir(), 'vsh_alt_vroot_${os.getpid()}')
	defer {
		os.rmdir_all(alt_root) or {}
	}
	os.mkdir_all(os.join_path(alt_root, 'vlib', 'builtin')) or { panic(err) }
	os.mkdir_all(os.join_path(alt_root, 'vlib', 'os')) or { panic(err) }
	alt_v := os.join_path(alt_root, $if windows { 'v.exe' } $else { 'v' })
	os.write_file(alt_v, '#!/bin/sh\nexit 0\n') or { panic(err) }
	$if !windows {
		os.chmod(alt_v, 0o755) or { panic(err) }
	}
	os.write_file(os.join_path(alt_root, 'vlib', 'builtin', 'builtin.v'), 'module builtin\npub fn println(s string) {}\n') or {
		panic(err)
	}
	os.write_file(os.join_path(alt_root, 'vlib', 'os', 'os.v'), 'module os\npub fn base(path string) int { return path.len }\n') or {
		panic(err)
	}
	assert !stdlib_image_compatible(ProgramConfig{
		vroot: os.vtmp_dir()
	})
	assert !stdlib_image_compatible(ProgramConfig{
		vroot: alt_root
	})
	old_vroot_env := os.getenv('VROOT')
	os.setenv('VROOT', alt_root, true)
	assert !stdlib_image_compatible(ProgramConfig{})
	if old_vroot_env.len > 0 {
		os.setenv('VROOT', old_vroot_env, true)
	} else {
		os.unsetenv('VROOT')
	}
	old_vexe_env := os.getenv('VEXE')
	os.setenv('VEXE', alt_v, true)
	assert !stdlib_image_compatible(ProgramConfig{})
	if old_vexe_env.len > 0 {
		os.setenv('VEXE', old_vexe_env, true)
	} else {
		os.unsetenv('VEXE')
	}
	os_iface := stdlib_module_interface('os') or { panic('missing os iface') }
	assert os_iface.contains("pub const path_delimiter = '${os.path_delimiter}'")
	$if windows {
		assert os_iface.contains("pub const path_separator = '\\\\'")
	} $else {
		assert os_iface.contains("pub const path_separator = '/'")
	}
	other_os := if host.os == 'linux' { 'macos' } else { 'linux' }
	assert !stdlib_image_compatible(ProgramConfig{
		vroot:  @VEXEROOT
		target: pref.Target{
			os:   other_os
			arch: host.arch
		}
	})
	assert !stdlib_image_compatible(ProgramConfig{
		vroot:  @VEXEROOT
		target: pref.Target{
			os:   host.os
			arch: host.arch
			abi:  'musl'
		}
	})

	// Fast image path admits pure-V + adapted os + all adapted string/array/map/IError methods with byte-identical output.
	full_src := SourceInput{
		source:    "s := '  a/b/c  '\nn_s := '42'\narr := ['x', 'y', 'z']\nm := {'k1': 1, 'k2': 2}\nrest := os.args[1..]\ne_msg := os.read_file('/nonexistent_vsh_parity_probe_xyz') or { err.msg() }\ne_str := os.read_file('/nonexistent_vsh_parity_probe_xyz') or { err.str() }\ne_code := os.read_file('/nonexistent_vsh_parity_probe_xyz') or { int_str(err.code()) }\nprintln(os.base('/a/b/c.txt') + ':' + rest.join(','))\nprintln(if s.contains('b') && s.starts_with('  a') && s.ends_with('c  ') { 'ok' } else { 'bad' })\nprintln(s.trim_space() + '|' + s.trim_space().all_after_last('/') + '|' + s.trim_space().all_before_last('/') + '|' + i64_str(n_s.i64()) + '|' + n_s.str())\nprintln(arr.first() + ':' + arr.last() + ':' + int_str(arr.index('y')) + ':' + if arr.contains('z') { arr.clone().join('-') } else { '' })\nprintln(int_str(m.keys().len) + ':' + int_str(m.values().len) + ':' + int_str(m.clone().len) + ':' + i64_str(i64(42)))\nprintln(if e_msg.len > 0 && e_str.len > 0 && e_code.len > 0 { 'err_ok' } else { 'err_bad' })\n"
		is_vsh:    true
		is_inline: true
	}
	r_img := prepare(full_src, base_cfg)
	assert r_img is CheckedProgram, stdlib_res_kind(r_img)
	mut stdout_i := ''
	if r_img is CheckedProgram {
		assert r_img.used_stdlib_image
		assert r_img.timings.stdlib_image_us > 0
		out_i, so_i, _ := execute_captured(&r_img, eval.ExecutionContext{
			args:           ['<eval>', 'x', 'y']
			capture_output: true
		})
		assert out_i.kind == .ok
		stdout_i = so_i
		assert stdout_i == 'c.txt:x,y\nok\na/b/c|c|a/b|42|42\nx:z:1:x-y-z\n2:2:2:42\nerr_ok\n'
	}

	// Opt-out via allow_stdlib_image: false uses live vlib with used_stdlib_image == false.
	no_img_cfg := ProgramConfig{
		vroot:              @VEXEROOT
		paired_v_exe:       @VEXE
		allow_stdlib_image: false
	}
	r_live := prepare(full_src, no_img_cfg)
	assert r_live is CheckedProgram, stdlib_res_kind(r_live)
	if r_live is CheckedProgram {
		assert !r_live.used_stdlib_image
		assert r_live.timings.stdlib_image_us == 0
		out_l, stdout_l, _ := execute_captured(&r_live, eval.ExecutionContext{
			args:           ['<eval>', 'x', 'y']
			capture_output: true
		})
		assert out_l.kind == .ok
		assert stdout_l == stdout_i
	}

	// Builtin function redefinition (fn int_min) and private MessageError match live vlib -> InvalidProgram.
	r_redef_img := prepare(SourceInput{
		source:    'fn int_min() int { return 99 }\nprintln(int_min())\n'
		is_vsh:    true
		is_inline: true
	}, base_cfg)
	r_redef_live := prepare(SourceInput{
		source:    'fn int_min() int { return 99 }\nprintln(int_min())\n'
		is_vsh:    true
		is_inline: true
	}, no_img_cfg)
	assert r_redef_img is InvalidProgram, stdlib_res_kind(r_redef_img)
	assert r_redef_live is InvalidProgram, stdlib_res_kind(r_redef_live)

	r_msgerr_img := prepare(SourceInput{
		source:    'println(MessageError{msg: "hi"}.msg)\n'
		is_vsh:    true
		is_inline: true
	}, base_cfg)
	r_msgerr_live := prepare(SourceInput{
		source:    'println(MessageError{msg: "hi"}.msg)\n'
		is_vsh:    true
		is_inline: true
	}, no_img_cfg)
	assert r_msgerr_img is InvalidProgram, stdlib_res_kind(r_msgerr_img)
	assert r_msgerr_live is InvalidProgram, stdlib_res_kind(r_msgerr_live)

	// Alternate root selected via paired_v_exe must bypass the embedded image and validate against live vlib.
	alt_cfg := ProgramConfig{
		paired_v_exe: alt_v
	}
	assert !stdlib_image_compatible(alt_cfg)
	r_alt := prepare(SourceInput{
		source:    'println(os.base("x").starts_with("x"))\n'
		is_vsh:    true
		is_inline: true
	}, alt_cfg)
	assert r_alt is InvalidProgram, stdlib_res_kind(r_alt)

	// Unadapted os symbols (os.open, os.uname) and unadapted string method (.replace) automatically recheck live vlib -> CompileRequired (NOT InvalidProgram!).
	r_unadapted_os := prepare(SourceInput{
		source:    "f := os.open('nope') or { return }\nprintln(f.is_opened)\n"
		is_vsh:    true
		is_inline: true
	}, base_cfg)
	assert r_unadapted_os is CompileRequired, stdlib_res_kind(r_unadapted_os)

	r_uname := prepare(SourceInput{
		source:    'println(os.uname().sysname)\n'
		is_vsh:    true
		is_inline: true
	}, base_cfg)
	assert r_uname is CompileRequired, stdlib_res_kind(r_uname)

	r_unadapted_str := prepare(SourceInput{
		source:    "println('abc'.replace('a', 'z'))\n"
		is_vsh:    true
		is_inline: true
	}, base_cfg)
	assert r_unadapted_str is CompileRequired, stdlib_res_kind(r_unadapted_str)

	// Genuine type/import errors still return InvalidProgram after live vlib recheck.
	r_invalid := prepare(SourceInput{
		source:    "x := 1 + 'nope'\nprintln(x)\n"
		is_vsh:    true
		is_inline: true
	}, base_cfg)
	assert r_invalid is InvalidProgram, stdlib_res_kind(r_invalid)

	r_bad_sel := prepare(SourceInput{
		source:    'import os { int }\nfn main() {\n\tprintln(1)\n}\n'
		is_inline: true
	}, base_cfg)
	assert r_bad_sel is InvalidProgram, stdlib_res_kind(r_bad_sel)

	// Check diagnostics only. No command is executed.
	legacy := SourceInput{
		source:    "r := os.raw_execute('echo ok')\nprintln(r.output)\n"
		is_inline: true
		is_vsh:    true
	}
	img := prepare(legacy, base_cfg)
	live := prepare(legacy, no_img_cfg)
	assert img is CheckedProgram && live is CheckedProgram
	if img is CheckedProgram && live is CheckedProgram {
		assert img.used_stdlib_image && !live.used_stdlib_image
		assert live.warnings.any(it.message.contains('unsafe'))
		assert live.warnings.any(it.message.contains('deprecated'))
		assert img.warnings == live.warnings
	}

	// Unused import warning parity between stdlib image and live vlib.
	unused_in := SourceInput{
		source:    'import os\nfn main() {\n\tprintln(1)\n}\n'
		is_inline: true
	}
	r_u_img := prepare(unused_in, base_cfg)
	r_u_live := prepare(unused_in, no_img_cfg)
	assert r_u_img is CheckedProgram && r_u_live is CheckedProgram
	if r_u_img is CheckedProgram && r_u_live is CheckedProgram {
		assert r_u_img.used_stdlib_image && !r_u_live.used_stdlib_image
		assert r_u_img.warnings.len > 0 && r_u_img.warnings.len == r_u_live.warnings.len
	}
}

fn stdlib_res_kind(r PrepareResult) string {
	return match r {
		CheckedProgram { 'CheckedProgram(img=${r.used_stdlib_image})' }
		InvalidProgram { 'InvalidProgram(diags=${r.diagnostics.len})' }
		CompileRequired { 'CompileRequired(reasons=${r.reasons.len})' }
	}
}
