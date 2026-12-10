module fastc

import v.flat
import v.pref

fn test_fastc_rejects_contracts_instead_of_erasing_them() {
	for source in [
		'fn identity(x int) int ensures result == x { return x }',
		'fn identity(x int) int\nensures\nresult == x\n{ return x }',
		'fn positive(x int) requires x > 0 {}',
		'fn positive(x int)\nrequires\nx > 0\n{}',
	] {
		for production in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.is_prod = production
			mut functions := map[string]FastcFunctionSignature{}
			collect_function_signatures(source, 'contracts.v', FastcSourceHeader{
				module_name: 'main'
			}, prefs, []int{}, map[u32]bool{}, flat.TypeTextBindings{}, map[string]bool{},
				mut functions) or {
				assert err.msg().contains('function contracts'), err.msg()
				continue
			}
			assert false, 'fastc accepted a contract: ${source}'
		}
	}
}

fn test_contract_words_remain_ordinary_names_in_fastc() {
	source := 'fn requires(ensures int) int { return ensures }
fn example() int {
	result := requires(7)
	return result
}'
	mut functions := map[string]FastcFunctionSignature{}
	collect_function_signatures(source, 'contract_names.v', FastcSourceHeader{
		module_name: 'main'
	}, pref.new_preferences(), []int{}, map[u32]bool{}, flat.TypeTextBindings{},
		map[string]bool{}, mut functions)!
	assert functions.len == 2
}
