module eval

import v.flat

fn (mut e Eval) runtime_output_args(node &flat.Node, module_name string, fn_name string, args []Value) ![]Value {
	if e.comptime_mode || args.len == 0 || node.children_count < 2
		|| fn_name !in ['print', 'println', 'eprint', 'eprintln']
		|| module_name !in ['', 'main', 'builtin', e.current_module_name()] {
		return args
	}
	mut converted := args.clone()
	converted[0] = Value(e.runtime_display_string(args[0], e.infer_expr_type_name(e.child(node, 1)))!)
	return converted
}
