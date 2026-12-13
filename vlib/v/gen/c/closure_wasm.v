module c

import strings
import v.flat
import v.gen.c.naming

// wasm32 closures (see vlib/builtin/closure/closure_wasm32.c.v). wasm can not run
// machine code written at run time, so every closure is one of a fixed set of
// trampolines emitted here, `closure_pool_size` per function type. A closure is
// created where its value is cast to its function type, the only place that type
// is known: `(T)closure__closure_create_with_data(f, data, owns)` becomes
// `(T)closure__closure_create_in_pool(&pool_T, f, data, owns, NULL)`.

const closure_wasm_default_pool_size = 256

fn (g &FlatGen) closure_wasm_target() bool {
	return g.target.arch == 'wasm32'
}

fn (g &FlatGen) closure_wasm_pool_size() int {
	if value := g.compile_values['closure_pool_size'] {
		size := value.int()
		if size > 0 {
			return size
		}
	}
	return closure_wasm_default_pool_size
}

fn (g &FlatGen) is_closure_create_name(name string) bool {
	return g.is_closure_create_with_data_name(name)
		|| name == g.tc.closure_runtime_name('closure.closure_create_with_data_and_drop')
		|| name == g.closure_runtime_fn_c_name('closure_create_with_data_and_drop')
}

// closure_wasm_create_call returns the closure creation call under `id`, looking
// through parentheses and casts.
fn (mut g FlatGen) closure_wasm_create_call(id flat.NodeId) ?flat.NodeId {
	mut cur := id
	for _ in 0 .. 8 {
		if int(cur) < 0 || int(cur) >= g.a.nodes.len {
			return none
		}
		node := g.a.nodes[int(cur)]
		if node.kind in [.cast_expr, .paren, .expr_stmt] && node.children_count > 0 {
			cur = g.a.child(&node, 0)
			continue
		}
		if node.kind != .call || node.children_count < 4 {
			return none
		}
		callee := g.call_target_name(g.a.child(&node, 0))
		resolved := g.resolved_call_name(cur) or { '' }
		if g.is_closure_create_name(callee) || g.is_closure_create_name(resolved) {
			return cur
		}
		return none
	}
	return none
}

// closure_wasm_note_cast records the pool of a closure created under a cast to the
// function-pointer typedef `fn_ptr_ct`.
fn (mut g FlatGen) closure_wasm_note_cast(cast_arg_id flat.NodeId, fn_ptr_ct string) {
	if !g.closure_wasm_target() || !fn_ptr_ct.starts_with('_fn_ptr_') {
		return
	}
	call_id := g.closure_wasm_create_call(cast_arg_id) or { return }
	ret_ct, param_cts := g.closure_wasm_fn_ptr_signature(fn_ptr_ct) or { return }
	g.closure_wasm_pool_calls[int(call_id)] = g.closure_wasm_pool(ret_ct, param_cts)
}

// closure_wasm_fn_ptr_signature returns the C return and parameter types of a
// function-pointer typedef, spelled as in the typedef, without emitting anything.
fn (mut g FlatGen) closure_wasm_fn_ptr_signature(name string) ?(string, []string) {
	for encoded, registered in g.fn_ptr_types {
		if registered != name || !encoded.starts_with('fn_ptr:') {
			continue
		}
		ret, params := naming.fn_ptr_encoded_split(encoded)
		mut param_cts := []string{}
		for param in naming.fn_ptr_encoded_params(params) {
			ct := g.closure_wasm_typedef_part(g.fn_ptr_parameter_ct(param))
			sum_name := g.sum_name_lookup[flat.source_type_id(ct)] or { u32(0) }
			param_cts << if g.tc.sum_types.contains(sum_name) { '${ct}*' } else { ct }
		}
		return g.fn_ptr_return_ct(g.closure_wasm_typedef_part(ret)), param_cts
	}
	return none
}

// closure_wasm_typedef_part is fn_ptr_typedef_type without emitting nested typedefs:
// the closure's own typedef has emitted them by the time the pool is compiled.
fn (g &FlatGen) closure_wasm_typedef_part(typ string) string {
	clean := trimmed_space(typ)
	if clean.len == 0 {
		return 'void'
	}
	if clean.starts_with('fn_ptr:') {
		return g.fn_ptr_types[fn_ptr_typedef_normalized(clean)] or { 'void*' }
	}
	if is_wrapped_c_type(clean) {
		return 'struct ${clean}'
	}
	if tagged := fn_ptr_typedef_generic_placeholder_struct_tag(clean) {
		return tagged
	}
	if g.fn_ptr_typedef_is_generic_placeholder(clean) {
		return 'int'
	}
	return clean
}

// closure_wasm_canonical_ct lets function types that differ only in pointer types
// share a pool: every data or function pointer is an i32 in wasm32.
fn closure_wasm_canonical_ct(ct string) string {
	clean := trimmed_space(ct)
	if clean.ends_with('*') || clean.starts_with('_fn_ptr_') {
		return 'void*'
	}
	return clean
}

// closure_wasm_pool registers the trampoline pool of a function type and returns
// its C name. The pool is emitted with the other generated wrappers, once per
// translation unit.
fn (mut g FlatGen) closure_wasm_pool(ret_ct string, param_cts []string) string {
	ret := closure_wasm_canonical_ct(ret_ct)
	params := param_cts.map(closure_wasm_canonical_ct(it))
	params_decl := if params.len == 0 { 'void' } else { params.join(', ') }
	signature := '${ret} (${params_decl})'
	name := '_v_cpool_' + naming.fn_ptr_type_name(signature)['_fn_ptr_'.len..]
	runtime := g.cname(g.tc.closure_runtime_name('closure'))
	data := g.global_c_name(g.tc.closure_runtime_name('closure.g_closure_wasm_data'))
	n := g.closure_wasm_pool_size()
	mut sb := strings.new_builder(256 + n * 48)
	sb.writeln('static ${runtime}__ClosureWasmSlot ${name}_slots[${n}];')
	mut formals := []string{cap: params.len}
	mut actuals := []string{cap: params.len}
	for i, p in params {
		formals << '${p} a${i}'
		actuals << 'a${i}'
	}
	formals_decl := if formals.len == 0 { 'void' } else { formals.join(', ') }
	ret_kw := if ret == 'void' { '' } else { 'return ' }
	sb.writeln('#define ${name}_T(k) static ${ret} ${name}_t##k(${formals_decl}) { ${data} = ${name}_slots[k].data; ${ret_kw}((${ret} (*)(${params_decl}))${name}_slots[k].func)(${actuals.join(', ')}); }')
	for k in 0 .. n {
		sb.write_string('${name}_T(${k})')
		sb.write_u8(if k % 16 == 15 || k == n - 1 { `\n` } else { ` ` })
	}
	sb.write_string('static void* const ${name}_trampolines[${n}] = {')
	for k in 0 .. n {
		if k > 0 {
			sb.write_string(', ')
		}
		sb.write_string('(void*)${name}_t${k}')
	}
	sb.writeln('};')
	sb.writeln('#undef ${name}_T')
	sb.write_string('static ${runtime}__ClosureWasmPool ${name} = {.slots = ${name}_slots, .trampolines = (void**)${name}_trampolines, .cap = ${n}, .used = 0, .free_head = -1, .signature = "${signature}"};')
	g.add_spawn_wrapper_def(sb.str())
	return name
}

// gen_closure_wasm_create emits a closure creation call recorded by
// closure_wasm_note_cast as a call to closure_create_in_pool.
fn (mut g FlatGen) gen_closure_wasm_create(id flat.NodeId, node &flat.Node, drop_name string) bool {
	pool := g.closure_wasm_pool_calls[int(id)] or { return false }
	g.closure_wasm_pool_calls.delete(int(id))
	g.write('${g.closure_runtime_fn_c_name('closure_create_in_pool')}(&${pool}')
	for i in 1 .. node.children_count {
		g.write(', ')
		g.gen_expr(g.a.child(node, i))
	}
	if drop_name.len > 0 {
		g.write(', (void*)${drop_name})')
	} else if node.children_count < 5 {
		g.write(', NULL)')
	} else {
		g.write(')')
	}
	return true
}
