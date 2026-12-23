module fastc

import v.flat
import v.pref
import v.scanner
import v.token

fn test_fastc_grouped_propagation_preserves_payload_type() {
	prefs := pref.new_preferences()
	g := Parser{
		prefs:       prefs
		s:           scanner.new_scanner(prefs, .normal)
		selfhost:    true
		return_type: fastc_type_option
		functions:   {
			'value': FastcFunctionSignature{
				return_type: fastc_type_option
				option_type: flat.source_type_u32
			}
		}
	}
	for marker in [token.Token.question, .not] {
		tokens := [FastcExpressionToken{ tok: .lpar }, FastcExpressionToken{ tok: .lpar },
			FastcExpressionToken{ tok: .name, lit: 'value' }, FastcExpressionToken{ tok: .lpar },
			FastcExpressionToken{ tok: .rpar }, FastcExpressionToken{ tok: marker },
			FastcExpressionToken{ tok: .rpar }, FastcExpressionToken{ tok: .rpar }]
		raw := g.render_raw_expression_tokens(tokens) or { panic('missing raw grouping') }
		value := g.render_special_expression(tokens, raw) or { panic('missing grouped propagation') }
		assert value.typ == flat.source_type_u32
		assert value.source.contains('if (__vf_op.state) { return __vf_op; }')
		assert value.source.contains('*((u32 *)')
	}
	// A fixed-array suffix shares the `!` token but does not propagate an Option.
	fixed_tokens := [FastcExpressionToken{ tok: .lpar }, FastcExpressionToken{ tok: .lsbr },
		FastcExpressionToken{ tok: .number, lit: '4' }, FastcExpressionToken{ tok: .rsbr },
		FastcExpressionToken{ tok: .not }, FastcExpressionToken{ tok: .rpar }]
	assert g.render_special_expression(fixed_tokens, '([4]!)') == none
}
