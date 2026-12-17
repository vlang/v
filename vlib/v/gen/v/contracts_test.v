module v

import os
import v.flat
import v.parser
import v.pref

fn format_contract_source(name string, source string) string {
	path := os.join_path(os.vtmp_dir(), 'contract_fmt_${name}_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer { os.rm(path) or {} }
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut file_id := flat.empty_node
	for id in a.file_node_ids {
		if a.nodes[id].kind == .file && a.nodes[id].children_count > 0 {
			file_id = flat.NodeId(id)
		}
	}
	return format_file(a, file_id)
}

fn contract_reparse_diagnostics(source string) int {
	mut p := parser.Parser.new(pref.new_preferences())
	p.parse_text('formatted_contract.v', source)
	return p.diagnostics.len
}

fn test_formatter_preserves_function_contract_clauses() {
	source := 'fn maximum(a u32,b u32) u32 requires a>0, b>0 ensures result>=a,result>=b,result==a||result==b { return if a>=b { a } else { b } }'
	formatted := format_contract_source('function_contracts', source)
	assert formatted.contains('fn maximum(a u32, b u32) u32\n\trequires\n\t\ta > 0\n\t\tb > 0\n\tensures\n\t\tresult >= a\n\t\tresult >= b\n\t\tresult == a || result == b\n{')
	assert !formatted.contains('$res')
	assert !formatted.contains('assert ')
	assert contract_reparse_diagnostics(formatted) == 0
	assert format_contract_source('function_contracts_again', formatted) == formatted
}

fn test_formatter_preserves_function_contract_comments() {
	source := 'fn identity(value int) int
    // Inputs are nonnegative.
    requires value >= 0
    // The result is unchanged.
    ensures result == value
{
    return value
}
'
	formatted := format_contract_source('contract_comments', source)
	assert formatted.contains('// Inputs are nonnegative.')
	assert formatted.contains('// The result is unchanged.')
	assert contract_reparse_diagnostics(formatted) == 0
	assert format_contract_source('contract_comments_again', formatted) == formatted
}

fn test_formatter_preserves_contract_words_in_qualified_return_types() {
	for alias in ['requires', 'ensures'] {
		source := 'import time as ${alias}
fn identity(value ${alias}.Time) ${alias}.Time { return value }
'
		formatted := format_contract_source('qualified_${alias}', source)
		assert formatted.contains('import time as ${alias}')
		assert formatted.contains('fn identity(value ${alias}.Time) ${alias}.Time {')
		assert !formatted.contains('\n\trequires\n')
		assert !formatted.contains('\n\tensures\n')
		assert contract_reparse_diagnostics(formatted) == 0
		assert format_contract_source('qualified_${alias}_again', formatted) == formatted
	}
}

fn test_formatter_preserves_named_contract_returns() {
	source := 'fn minmax(a u32,b u32) (lo u32,hi u32) ensures lo<=hi { return a,b }'
	formatted := format_contract_source('named_returns', source)
	assert formatted.contains('fn minmax(a u32, b u32) (lo u32, hi u32)\n\tensures\n\t\tlo <= hi')
	assert contract_reparse_diagnostics(formatted) == 0
	assert format_contract_source('named_returns_again', formatted) == formatted
}

fn test_formatter_keeps_spec_predicate_and_interface_contract_syntax() {
	source := 'spec fn bounded(x u32) bool {return x<100}
	spec interface Stepper {
		step(x u32) u32 {requires bounded(x) ensures result==x+1}
	}
	struct Counter implements Stepper {}
	fn (c Counter) step(value u32) u32 {return value+1}'
	formatted := format_contract_source('spec_interface', source)
	assert formatted.contains('spec fn bounded(x u32) bool')
	assert formatted.contains('spec interface Stepper')
	assert formatted.contains('bounded(x)')
	assert formatted.contains('result == x + 1')
	assert formatted.count('ensures') == 1
	assert contract_reparse_diagnostics(formatted) == 0
	assert format_contract_source('spec_interface_again', formatted) == formatted
}
