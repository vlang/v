module types

import os
import v.flat

// Restrict worker boundaries to scalar copies, channels and explicit shared arguments.
fn (mut tc TypeChecker) check_isolated_spawn(id flat.NodeId, node flat.Node) {
	if node.children_count != 1 { return }
	call_id := tc.a.child(node, 0)
	call := tc.a.node(call_id)
	if call.kind != .call || call.children_count == 0 || tc.a.child_node(call, 0).kind != .ident
		|| tc.name_has_local_binding(tc.a.child_node(call, 0).value) {
		tc.record_error_at(.call_arg_mismatch, 'ravenscar requires a direct worker function', id, node.pos)
		return
	}
	info := tc.resolve_call_info(call_id, *call) or {
		tc.record_error_at(.call_arg_mismatch, 'ravenscar requires a resolved worker function', id, node.pos)
		return
	}
	result := unalias_type(info.return_type)
	if result is Channel {
		if !ravenscar_scalar(unalias_type(*result.elem_type)) {
			tc.record_error_at(.call_arg_mismatch, 'ravenscar worker result channel payloads must be scalar values', id, node.pos)
		}
	} else if result !is Void && !ravenscar_scalar(result) {
		tc.record_error_at(.call_arg_mismatch, 'ravenscar worker results must be scalar values or scalar channels', id, node.pos)
	}
	for i in 1 .. call.children_count {
		arg := tc.call_arg_value(tc.a.child(call, i))
		typ := unalias_type(tc.resolve_type(arg))
		if call_param_is_shared(info, i - 1) && tc.expr_is_shared_arg(arg) { continue }
		if typ is Channel {
			if !ravenscar_scalar(unalias_type(*typ.elem_type)) {
				tc.record_argument_error(.call_arg_mismatch, 'ravenscar channel payloads must be scalar values', arg)
			}
			continue
		}
		if !tc.call_param_is_mut(info, i - 1) && ravenscar_scalar(typ) {
			continue
		}
		tc.record_argument_error(.call_arg_mismatch, 'ravenscar workers require scalar copies, channels or shared arguments', arg)
	}
}

fn ravenscar_scalar(typ Type) bool {
	return typ is Enum || typ.is_integer() || typ.is_float() || typ.source_type_id() == flat.source_type_bool
}

// A profiled entry module also covers imported code under its source directory.
// Use resolved directories so aliases and indirect imports have the same policy.
fn (mut tc TypeChecker) register_ravenscar_module(name string, file string) {
	tc.ravenscar_modules[name] = true
	if name != 'main' || tc.a.resolved_module_dirs.len == 0 { return }
	root := os.dir(tc.a.real_source_path(file))
	if root in ['', '.', os.path_separator] { return }
	prefix := root + os.path_separator
	for mod_name, dir in tc.a.resolved_module_dirs {
		if dir.starts_with(prefix) {
			tc.ravenscar_modules[mod_name] = true
		}
	}
}
