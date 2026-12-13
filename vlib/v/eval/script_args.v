module eval

import v.flat

// set_script_args sets the interpreted program's os.args, including its name at index zero.
// Arguments are copied and retained across runs of this evaluator.
pub fn (mut e Eval) set_script_args(args []string) {
	e.script_args = args.clone()
	e.script_args_set = true
}

fn (e &Eval) uses_script_args(module_name string, name string) bool {
	if e.comptime_mode || !e.script_args_set || module_name != 'os' || name != 'args' {
		return false
	}
	if entry := e.consts['os']['args'] {
		// Replace the standard library's native argument initializer, while preserving
		// constants in a user module which happens to be named os.
		return e.is_vlib_c_file(entry.file_name)
	}
	// Standalone parser callers can use the host os adapter without parsing os.
	// An explicitly supplied user module keeps its own declarations.
	return 'os' !in e.modules
}

fn (mut e Eval) install_script_args() {
	if !e.uses_script_args('os', 'args') {
		return
	}
	e.ensure_module_maps('os')
	value := ArrayValue{
		elem_type_name: flat.source_type_string
		values:         e.script_args.map(Value(it))
	}
	if mut entry := e.consts['os']['args'] {
		entry.value = value
		entry.cached = true
		entry.evaluating = false
		e.consts['os']['args'] = entry
		return
	}
	e.globals['os']['args'] = value
	e.global_types['os']['args'] = flat.source_type_composition_one(.array, flat.source_type_string)
}
