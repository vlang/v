module verify

// Both generators bind arguments positionally to p0, p1, ... . Start the
// second generator's SSA names after the last one used by the first.
struct VersionTrace {
	enabled     bool
	contracts   bool
	signature   []string
	logic       string
	next_symbol int
	name        string
	file        string
	line        int
	column      int
	typ         Scalar
	inputs      []Input
	definitions []string
mut:
	pre     string = 'true'
	post    string = 'true'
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
	mut signature := []string{}
	mut declarations := []string{}
	for i, param in f.parameters {
		signature << g.a.node(param.node).typ_text()
		if param.typ in [.array, .text] {
			declarations << '(declare-fun p${i} () ${g.array_sort(param.element_type)})'
			if param.fixed_length < 0 {
				declarations << '(declare-fun p${i}_len () ${g.sort(.integer)})'
			}
		} else {
			declarations << '(declare-fun p${i} () ${g.sort(param.typ)})'
		}
	}
	if g.version.contracts {
		declarations << '(declare-fun candidate_result () ${g.sort(f.result_type)})'
	}
	if g.logic() !in ['QF_BV', 'QF_AUFBV']
		|| g.definitions.filter(it.starts_with('(declare-fun ')) != declarations
		|| g.definitions.any(!it.starts_with('(declare-fun ') && !it.starts_with('(define-fun s')) {
		return error('unexpected symbolic state in version comparison')
	}
	line, column := source_position(g.source, g.a.node(f.node).pos.offset)
	return VersionTrace{
		...g.version
		signature:   signature
		logic:       g.logic()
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
	if old.typ != current.typ || old.signature != current.signature || old.logic != current.logic {
		return error('version comparison requires matching argument and result types')
	}
	mut definitions := old.definitions.clone()
	// Input declarations are shared. Length constraints can occur between them.
	definitions << current.definitions.filter(it.starts_with('(define-fun '))
	// A missing return on either side must never make equality vacuously true.
	equality := '(and ${old.covered} (and ${current.covered} (= ${old.result} ${current.result})))'
	// The separate domain obligation reports inputs rejected by the new contract.
	domain := if old.contracts { '(and ${old.pre} ${current.pre})' } else { old.pre }
	condition := if domain != 'true' { '(=> ${domain} ${equality})' } else { equality }
	return comparison_goal(current, definitions, 'same return value as ${old.file}', condition)
}

fn comparison_goal(current VersionTrace, definitions []string, description string, condition string) &Obligation {
	return &Obligation{
		function_name:  current.name
		file:           current.file
		line:           current.line
		column:         current.column
		description:    description
		condition:      condition
		path_condition: 'true'
		inputs:         current.inputs
		definitions:    definitions
		logic:          current.logic
		smtlib:         '\n(assert (not ${condition}))\n(check-sat)\n'
	}
}
