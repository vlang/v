module types

import v.flat

fn test_const_length_does_not_fall_back_to_module_when_alias_differs_across_files() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.const_exprs['fixture.max_name_size'] = a.add_val(.int_literal, '256')
	tc.const_exprs['second.max_name_size'] = a.add_val(.int_literal, '128')
	tc.const_exprs['fx.max_name_size'] = a.add_val(.int_literal, '16')
	tc.file_imports_by_file['main.v'] = &FileImportInfo{
		imports: {
			'fx':      'fixture'
			'otherfx': 'fx'
		}
	}
	tc.file_imports_by_file['second_import.v'] = &FileImportInfo{
		imports: {
			'fx': 'second'
		}
	}
	if value := tc.const_int_value('fx.max_name_size', []string{}) {
		assert false, 'ambiguous alias folded to ${value}'
	}
	assert tc.const_int_value('fixture.max_name_size', []string{}) or { -1 } == 256
	assert tc.const_int_value('second.max_name_size', []string{}) or { -1 } == 128
	assert tc.const_int_value('otherfx.max_name_size', []string{}) or { -1 } == 16
}

fn test_const_length_resolves_unique_alias_and_unaliased_module() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.const_exprs['fixture.max_name_size'] = a.add_val(.int_literal, '256')
	tc.const_exprs['fx.max_name_size'] = a.add_val(.int_literal, '16')
	tc.file_imports_by_file['main.v'] = &FileImportInfo{
		imports: {
			'fx': 'fixture'
		}
	}
	tc.file_imports_by_file['other.v'] = &FileImportInfo{
		imports: {
			'fx': 'fixture'
		}
	}
	assert tc.const_int_value('fx.max_name_size', []string{}) or { -1 } == 256
	tc.file_imports_by_file.clear()
	assert tc.const_int_value('fx.max_name_size', []string{}) or { -1 } == 16
}

fn test_const_length_ignores_alias_of_module_without_the_const() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.const_exprs['fx.max_name_size'] = a.add_val(.int_literal, '16')
	tc.file_imports_by_file['main.v'] = &FileImportInfo{
		imports: {
			'fx': 'fx'
		}
	}
	tc.file_imports_by_file['other.v'] = &FileImportInfo{
		imports: {
			'fx': 'strings'
		}
	}
	assert tc.const_int_value('fx.max_name_size', []string{}) or { -1 } == 16
}

fn test_const_import_alias_snapshot_preserves_ambiguity_and_ignores_unrelated_modules() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.const_exprs['first.limit'] = a.add_val(.int_literal, '32')
	tc.const_exprs['second.limit'] = a.add_val(.int_literal, '64')
	for file, module_name in {
		'first.v':  'first'
		'repeat.v': 'first'
		'other.v':  'unrelated'
	} {
		tc.cur_file = file
		tc.register_file_import('dep', module_name)
	}
	tc.prepare_check_name_filters()
	assert tc.const_import_modules['dep'].len == 2
	assert tc.const_int_value('dep.limit', []string{}) or { -1 } == 32
	fork := tc.fork_for_parallel_codegen()
	assert fork.const_import_files_count == 3
	assert fork.const_int_value('dep.limit', []string{}) or { -1 } == 32
	// Updating an existing file leaves the file count unchanged.
	tc.cur_file = 'repeat.v'
	tc.register_file_import('dep', 'second')
	assert tc.const_import_files_count == -1
	_, ambiguous := tc.const_import_alias_key('dep', 'limit')
	assert ambiguous
	tc.prepare_check_name_filters()
	_, indexed_ambiguous := tc.const_import_alias_key('dep', 'limit')
	assert indexed_ambiguous
	// The const table is consulted live, independently of the alias snapshot.
	tc.const_exprs.delete('second.limit')
	assert tc.const_int_value('dep.limit', []string{}) or { -1 } == 32
}

fn test_const_import_alias_snapshot_falls_back_when_files_are_added_or_cleared() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.const_exprs['first.limit'] = a.add_val(.int_literal, '32')
	tc.const_exprs['second.limit'] = a.add_val(.int_literal, '64')
	tc.cur_file = 'first.v'
	tc.register_file_import('dep', 'first')
	tc.prepare_check_name_filters()
	tc.file_imports_by_file['second.v'] = &FileImportInfo{
		imports: {
			'dep': 'second'
		}
	}
	_, ambiguous := tc.const_import_alias_key('dep', 'limit')
	assert ambiguous
	tc.file_imports_by_file.clear()
	key, cleared_ambiguous := tc.const_import_alias_key('dep', 'limit')
	assert key == ''
	assert !cleared_ambiguous
}

fn test_const_length_of_an_ambiguous_alias_needs_one_value_in_all_modules() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.const_exprs['first.limit'] = a.add_val(.int_literal, '32')
	tc.const_exprs['second.limit'] = a.add_val(.int_literal, '32')
	tc.const_exprs['third.limit'] = a.add_val(.int_literal, '64')
	for file, module_name in {
		'first.v':  'first'
		'second.v': 'second'
		'other.v':  'unrelated'
	} {
		tc.cur_file = file
		tc.register_file_import('dep', module_name)
	}
	// The files that import another module as `dep` do not declare another value.
	assert tc.const_int_value('dep.limit', []string{}) or { -1 } == 32
	assert tc.const_int_value('dep.limit * 2', []string{}) or { -1 } == 64
	tc.prepare_check_name_filters()
	assert tc.const_int_value('dep.limit', []string{}) or { -1 } == 32
	// One module with another value makes the length depend on the file, in any import order.
	tc.cur_file = 'third.v'
	tc.register_file_import('dep', 'third')
	if value := tc.const_int_value('dep.limit', []string{}) {
		assert false, 'ambiguous alias folded to ${value}'
	}
	// A const that is no integer has no length to share.
	tc.const_exprs['third.limit'] = a.add_val(.string_literal, 'x')
	if value := tc.const_int_value('dep.limit', []string{}) {
		assert false, 'a string const folded to ${value}'
	}
}

fn test_const_length_of_an_ambiguous_alias_that_refers_to_itself_has_no_value() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.const_exprs['first.limit'] = a.add_val(.ident, 'dep.limit')
	tc.const_exprs['second.limit'] = a.add_val(.int_literal, '32')
	for file, module_name in {
		'first.v':  'first'
		'second.v': 'second'
	} {
		tc.cur_file = file
		tc.register_file_import('dep', module_name)
	}
	if value := tc.const_int_value('dep.limit', []string{}) {
		assert false, 'a const that refers to itself folded to ${value}'
	}
}
