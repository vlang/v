module fastc

import v.flat
import v.pref
import v.scanner
import v.token

fn fastc_expression_reader_parser(source string, locals map[string]FastcLocal) Parser {
	prefs := pref.new_preferences()
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(token.File.unindexed('expression_reader_boundaries.v', source.len), source)
	first := scan.scan()
	return Parser{
		prefs:                prefs
		selfhost:             true
		s:                    scan
		tok:                  first
		lit:                  scan.lit
		last_expression_type: flat.source_type_void
		locals:               locals
	}
}

// `mut shared` where `shared` is a pointer local passes the pointer as it is: taking its address
// again would pass a pointer to the pointer. A `mut` before a value local still takes its address.
fn test_fastc_mut_modifier_before_a_shared_pointer_local_is_not_addressed() {
	stops := [token.Token.semicolon, .comma, .rpar, .rsbr, .rcbr, .colon, .lcbr]
	locals := {
		'shared': FastcLocal{
			typ: flat.source_type_id('int*')
		}
		'value':  FastcLocal{
			typ: flat.source_type_int
		}
	}
	for source in ['mut shared;', 'mut shared)'] {
		mut g := fastc_expression_reader_parser(source, locals)
		rendered := g.read_expression_with_prefix_mode_impl('', stops, false, false, true) or {
			panic(err)
		}
		assert rendered == 'shared', source
		assert g.last_expression.map(it.lit) == ['shared'], source
	}
	mut g := fastc_expression_reader_parser('mut value;', locals)
	rendered := g.read_expression_with_prefix_mode_impl('', stops, false, false, true) or {
		panic(err)
	}
	assert rendered.starts_with('&'), rendered
}

// A `)` that closes no `(` of the expression ends it, also when the caller did not list `)` as a
// stop: the reader leaves the parser at that `)` for the caller.
fn test_fastc_unmatched_closing_paren_ends_the_expression() {
	locals := {
		'value': FastcLocal{
			typ: flat.source_type_int
		}
	}
	mut g := fastc_expression_reader_parser('value) + 1;', locals)
	rendered := g.read_expression_with_prefix_mode_impl('', [token.Token.semicolon], false,
		false, true) or { panic(err) }
	assert rendered.starts_with('value'), rendered
	assert !rendered.contains('+'), rendered
	assert g.tok == .rpar
}
