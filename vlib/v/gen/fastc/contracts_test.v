module fastc

import v.flat
import v.pref

fn test_fastc_rejects_contracts_instead_of_erasing_them() {
	for source in [
		'contract rules(x int, result int) { ensures result == x } fn identity(x int) int satisfies rules { return x }',
		'fn identity(x int) int satisfies rules { return x }',
		'fn positive(x int)\nsatisfies rules\n{}',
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

fn test_fastc_generates_contract_words_in_qualified_return_types() {
	for alias in ['requires', 'ensures'] {
		mut prefs := pref.new_preferences()
		prefs.building_v = true
		main_source := 'module main
import time as ${alias}
fn identity(value ${alias}.Time) ${alias}.Time { return value }
fn main() { _ = identity(${alias}.Time{}) }
'
		time_source := 'module time
pub struct Time {
	value int
}
'
		c_source, _, _ := generate_source_files([
			FastcSourceFile{
				path:   'qualified_main.v'
				source: main_source
				header: fastc_scan_source_header(main_source, 'qualified_main.v', prefs) or {
					panic(err)
				}
			},
			FastcSourceFile{
				path:   'qualified_time.v'
				source: time_source
				header: fastc_scan_source_header(time_source, 'qualified_time.v', prefs) or {
					panic(err)
				}
			},
		], map[string]string{}, prefs) or {
			panic(err)
		}
		assert c_source.contains('time__Time'), c_source
	}
}
