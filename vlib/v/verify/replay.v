module verify

// Exclude auxiliary symbols such as abstract results and arbitrary loop states.
// An input must correspond to exactly one positional argument.
fn (g &Generator) replay_module() string {
	if g.replay_modules.len == 0 { return '' }
	f := g.functions[g.function_name] or { return '' }
	name := g.replay_modules[f.file] or { return '' }
	if !valid_solver_symbol(name) || !valid_solver_symbol(f.name) || f.generic_names.len > 0
		|| f.template_name != '' || f.return_mode != '' || f.return_bindings.len > 0
		|| f.parameters.len != g.inputs.len || f.calls.len > 0 || f.measure != '' {
		return ''
	}
	for i, p in f.parameters {
		decl := g.a.node(p.node)
		input := g.inputs[i]
		if p.is_mut || !p.typ.is_scalar() || decl.op != .none || decl.typ_text() != p.typ.name()
			|| input.symbol != 'p${i}' || input.name != p.name || input.type_name != p.typ.name() {
			return ''
		}
	}
	return name
}

// Attach replay metadata at executable checks only. Proof labels are user text
// and may look identical to a runtime assertion or an equivalence goal.
fn (mut g Generator) mark_replay(reference string) {
	module_name := g.replay_module()
	if module_name == '' { return }
	last := g.obligations.len - 1
	g.obligations[last] = &Obligation{ ...g.obligations[last], replay_module: module_name, replay_reference: reference }
}

// replay_statement returns a V regression test statement for a concrete failure
// with an executable oracle. Proof-only goals and symbolic results are excluded.
pub fn (result CheckResult) replay_statement() ?string {
	goal := result.obligation
	if result.status != .disproved || goal.replay_module == '' || goal.kind != .proof
		|| result.counterexample.len != goal.inputs.len || !valid_solver_symbol(goal.function_name) {
		return none
	}
	mut args := []string{}
	for i, model in result.counterexample {
		input := goal.inputs[i]
		if model.symbol != input.symbol || model.type_name != input.type_name { return none }
		if model.type_name == 'bool' {
			if model.value !in ['true', 'false'] { return none }
			args << model.value
		} else {
			digits := model.value.trim_string_left('-')
			if !scalar_cast_name(model.type_name) || digits.len == 0 || !digits.bytes().all(it.is_digit()) {
				return none
			}
			args << '${model.type_name}(${model.value})'
		}
	}
	params := args.join(', ')
	call := '${goal.function_name}(${params})'
	if goal.replay_reference == '' { return call }
	if !valid_solver_symbol(goal.replay_reference) { return none }
	return 'assert ${call} == ${goal.replay_reference}(${params})'
}
