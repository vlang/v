module transform

import v.flat
import v.types

fn test_or_payload_preserves_main_types_and_resolves_other_components() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('Config')] = []types.StructField{}
	tc.structs[flat.source_type_id('library.Config')] = []types.StructField{}
	tc.structs[flat.source_type_id('Box')] = []types.StructField{}
	tc.structs[flat.source_type_id('library.Box')] = []types.StructField{}
	tc.structs[flat.source_type_id('actual.Config')] = []types.StructField{}
	tc.imports['domain'] = 'actual'
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'library'
	tc.cur_module = 'library'
	for wrapper in ['?', '!'] {
		for raw, expected in {
			'main.Config':                                'main.Config'
			'[]main.Config':                              '[]main.Config'
			'&main.Config':                               '&main.Config'
			'map[string]main.Config':                     'map[string]main.Config'
			'[2]main.Config':                             '[2]main.Config'
			'main.Box[int]':                              'main.Box[int]'
			'Container[main.Config]':                     'Container[main.Config]'
			'(main.Config, []domain.Config)':             '(main.Config, []actual.Config)'
			'[2]Container[main.Config, domain.Config]':   '[2]Container[main.Config, actual.Config]'
			'fn (main.Config) domain.Config':             'fn (main.Config) actual.Config'
			'fn (mut value ?domain.Config, main.Config)': 'fn (mut ?actual.Config, main.Config)'
		} {
			expr, payload := t.canonical_or_expr_types(flat.source_type_id('${wrapper}${raw}'))
			assert flat.source_type_name(expr) == '${wrapper}${expected}'
			assert flat.source_type_name(payload) == expected
		}
	}
}

fn test_or_payload_resolves_import_aliases_named_main_or_containing_main() {
	for alias in ['main', 'domain', 'user_domain'] {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		tc.imports[alias] = 'actual'
		tc.structs[flat.source_type_id('actual.Config')] = []types.StructField{}
		mut t := new_transformer(mut a, &tc, map[string]bool{})
		t.cur_module = 'library'
		tc.cur_module = 'library'
		for wrapper in ['?', '!'] {
			for prefix in ['', '[]', '[2]'] {
				expr, payload := t.canonical_or_expr_types(flat.source_type_id('${wrapper}${prefix}${alias}.Config'))
				assert flat.source_type_name(expr) == '${wrapper}${prefix}actual.Config'
				assert flat.source_type_name(payload) == '${prefix}actual.Config'
			}
		}
	}
}
