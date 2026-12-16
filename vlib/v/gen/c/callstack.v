module c

import v.flat
import v.types

// gen_callstack_call keeps the frame alive while the call (including its
// arguments) runs, then restores the caller's depth before yielding its result.
fn (mut g FlatGen) gen_callstack_call(id flat.NodeId, node &flat.Node, fn_node &flat.Node, target_name string, resolved_target_name string) bool {
	if id == g.callstack_call_id || g.cur_fn_name.len == 0 {
		return false
	}
	mod := g.trace_hook_module_name()
	if g.tc.cur_module in ['builtin', mod]
		|| fn_decl_module_key(mod, 'callstack_push') !in g.fn_decl_ret_types {
		return false
	}
	name := if resolved_target_name.len > 0 { resolved_target_name } else { target_name }
	if name.starts_with('C.') || name.starts_with('builtin.') || name.starts_with('__v3_') || name.starts_with('__v_')
		|| name in ['${mod}.callstack', '${mod}.callstack_push', '${mod}.callstack_restore'] {
		return false
	}
	// Intrinsic selectors (for example flag.has()) have no V call ABI to wrap.
	if resolved_target_name.len == 0 && fn_node.kind == .selector
		&& !g.selector_names_fn_decl(fn_node) {
		return false
	}
	position := g.a.source_position(node.pos) or { return false }
	mut ret_type := g.declared_call_return_type(id)
	if ret_type is types.Unknown {
		ret_type = g.usable_expr_type(id)
	}
	if ret_type is types.Unknown {
		return false
	}
	if ret_type is types.Void {
		expr_type := g.usable_expr_type(id)
		if expr_type !is types.Void && expr_type !is types.Unknown {
			return false
		}
	}
	old_call_id := g.callstack_call_id
	g.callstack_call_id = id
	call_expr := g.expr_to_string(id)
	g.callstack_call_id = old_call_id
	if call_expr.len == 0 {
		return false
	}
	frame_name := trace_qualified_fn_name(g.tc.cur_module, g.cur_fn_name)
	file := position.filename.replace('\\', '/').all_after_last('/')
	push := g.fn_c_name_in_module(mod, 'callstack_push')
	restore := g.fn_c_name_in_module(mod, 'callstack_restore')
	checkpoint_type := g.cname('${mod}.CallstackCheckpoint')
	tmp := g.tmp_count
	g.tmp_count++
	// Nested wrappers were rendered inside a pending call's arguments. Reuse
	// that caller frame while evaluating the argument, then restore its location.
	replace := old_call_id != 0
	g.write('({ ${checkpoint_type} _callstack_depth_${tmp} = ${push}(_S("${c_escape(frame_name)}"), _S("${c_escape(file)}"), ${position.line}, ${replace}); ')
	if ret_type is types.Void {
		g.write('${call_expr}; ${restore}(_callstack_depth_${tmp}); })')
	} else {
		// Keep a fixed array in its ABI wrapper until the checkpoint is restored.
		result_type := if _ := array_fixed_type(ret_type) {
			g.fn_return_type_name(ret_type)
		} else {
			g.value_c_type(ret_type)
		}
		g.write('${result_type} _callstack_ret_${tmp} = ${call_expr}; ${restore}(_callstack_depth_${tmp}); _callstack_ret_${tmp}; })')
	}
	return true
}
