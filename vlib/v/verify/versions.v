module verify

// Both generators bind arguments positionally to p0, p1, ... . Start the
// second generator's SSA names after the last one used by the first.
struct VersionTrace {
	enabled     bool
	next_symbol int
	name        string
	file        string
	line        int
	column      int
	typ         Scalar
	inputs      []Input
	definitions []string
mut:
	covered string = 'false'
	result  string
}

fn (mut g Generator) record_version_return(path string, term string, typ Scalar) {
	previous := g.version.result
	g.version.result = if previous == '' {
		term
	} else {
		g.define('(ite ${path} ${term} ${previous})', typ).term
	}
	g.version.covered = g.path_or(g.version.covered, path)
}

fn (g &Generator) version_trace(f Function) !VersionTrace {
	if g.logic() != 'QF_BV' || g.inputs.len != f.parameters.len || g.definitions.len < g.inputs.len {
		return error('comparison requires concrete scalar inputs and no auxiliary state')
	}
	for i, input in g.inputs {
		if input.symbol != 'p${i}' || input.name != f.parameters[i].name
			|| !g.definitions[i].starts_with('(declare-fun p${i} () ') {
			return error('unexpected symbolic input in version comparison')
		}
	}
	for definition in g.definitions[g.inputs.len..] {
		if !definition.starts_with('(define-fun s') {
			return error('unsupported symbolic state in version comparison')
		}
	}
	line, column := source_position(g.source, g.a.node(f.node).pos.offset)
	return VersionTrace{
		...g.version
		name:        f.name
		file:        f.file
		line:        line
		column:      column
		typ:         f.result_type
		inputs:      g.inputs
		definitions: g.definitions
		next_symbol: g.next_symbol
	}
}

fn compare_returns(old VersionTrace, current VersionTrace) !&Obligation {
	if old.typ != current.typ || old.inputs.map(it.type_name) != current.inputs.map(it.type_name)
		|| old.definitions[..old.inputs.len] != current.definitions[..current.inputs.len] {
		return error('version comparison requires matching argument and result types')
	}
	mut definitions := old.definitions.clone()
	definitions << current.definitions[current.inputs.len..]
	// A missing return on either side must never make equality vacuously true.
	condition := '(and ${old.covered} (and ${current.covered} (= ${old.result} ${current.result})))'
	return &Obligation{
		function_name:  current.name
		file:           current.file
		line:           current.line
		column:         current.column
		description:    'same return value as ${old.file}'
		condition:      condition
		path_condition: 'true'
		inputs:         current.inputs
		definitions:    definitions
		logic:          'QF_BV'
		smtlib:         '\n(assert (not ${condition}))\n(check-sat)\n'
	}
}
