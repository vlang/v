module types

import v.flat

fn test_generated_borrowed_projection_cache_is_private_and_reset() {
	mut a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	assert isnil(tc.type_cache.borrowed_projection_clone_copies)
	tc.type_cache.borrowed_projection_clone_copies = &BorrowedProjectionCloneCopies{}
	tc.type_cache.borrowed_projection_clone_copies.reads[1] = true
	frozen := tc.type_cache
	tc.freeze_type_cache_for_forks()
	mut worker := tc.fork_for_parallel_transform(&a)
	assert worker.type_cache.base == frozen
	assert isnil(worker.type_cache.borrowed_projection_clone_copies)
	worker.type_cache.borrowed_projection_clone_copies = &BorrowedProjectionCloneCopies{}
	worker.type_cache.borrowed_projection_clone_copies.reads[2] = true
	assert !frozen.borrowed_projection_clone_copies.reads[2]
	assert !worker.type_cache.borrowed_projection_clone_copies.reads[1]
	// Exercise the recycled-cache path, which must discard generated ids too.
	tc.pre_transform_type_cache = frozen
	tc.set_fresh_type_cache(false)
	assert isnil(tc.type_cache.borrowed_projection_clone_copies)
	assert worker.type_cache.borrowed_projection_clone_copies.reads[2]
}

fn test_ownership_source_ids_keep_wrapper_drop_targets() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut tc := TypeChecker.new(&a)
		tc.ownership = new_ownership_state()
		for spelling in ['?pkg.Resource[int]', '!pkg.Resource[int]', '&?pkg.Resource[int]',
			'&&!pkg.Resource[int]'] {
			target := tc.ownership_drop_target_for_type_name(flat.source_type_id(spelling)) or {
				assert false
				continue
			}
			assert target.type_name == flat.source_type_id(spelling.trim_left('&'))
			assert !target.optional_wrapper
		}
		assert tc.ownership_drop_target_for_type_name(0) == none
		string_alias := Type(Alias{
			name_id:   flat.source_type_id('pkg.Text')
			base_type: &builtin_string_type
		})
		target := tc.ownership_drop_target_for_resolved_type(string_alias, true) or {
			assert false
			return
		}
		assert target.type_name == flat.source_type_string
		assert target.optional_wrapper
	}
}

fn test_ownership_source_ids_preserve_marker_generic_and_prefix_rules() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut tc := TypeChecker.new(&a)
		tc.ownership = new_ownership_state()
		base_id := flat.source_type_id('pkg.Resource')
		tc.ownership.drop_structs[base_id] = true
		for spelling in ['pkg.Resource', 'pkg.Resource[map[string][]int]', '?pkg.Resource[int]',
			'&&??pkg.Resource[int]'] {
			assert tc.ownership_type_has_explicit_drop(flat.source_type_id(spelling))
		}
		assert !tc.ownership_type_has_explicit_drop(flat.source_type_id('!pkg.Resource[int]'))
		for spelling in ['', 'pkg.Resource', '[]pkg.Resource', '[4]pkg.Resource', '[4]pkg.Resource[int]',
			'pkg.Resource[map[string][]int]'] {
			id := flat.source_type_id(spelling)
			assert ownership_generic_base_type_name(id) == flat.source_type_id(generic_base_name(spelling))
		}
	}
}

fn test_ownership_source_ids_keep_first_clone_failure_and_diagnostic_spelling() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut tc := TypeChecker.new(&a)
		tc.ownership = new_ownership_state()
		key_id := flat.source_type_id('first.Resource[map[string]int]')
		value_id := flat.source_type_id('second.Resource')
		typ := Type(OptionType{
			base_type: &Type(Array{
				elem_type: &Type(Map{
					key_type:   &Type(Interface{ name_id: key_id })
					value_type: &Type(Interface{ name_id: value_id })
				})
			})
		})
		mut seen := map[u64]bool{}
		assert tc.ownership_default_clone_missing_method_inner(typ, false, mut seen)? == key_id
		assert tc.ownership_default_clone_missing_method(typ)? == 'first.Resource[map[string]int]'
	}
}

fn test_ownership_source_ids_clone_compatibility_keeps_short_name_fallback() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut tc := TypeChecker.new(&a)
		resource := Type(Struct{ name_id: flat.source_type_id('pkg.Resource') })
		for spelling in ['pkg.Resource', 'other.Resource', 'other.Different', ''] {
			tc.fn_ret_types['pkg.Resource.clone'] = &Type(Struct{
				name_id: flat.source_type_id(spelling)
			})
			assert tc.ownership_ierror_has_compatible_clone_method(resource) == (spelling in [
				'pkg.Resource',
				'other.Resource',
			])
		}
		tc.fn_ret_types['pkg.Resource.clone'] = &Type(Pointer{ base_type: &resource })
		assert tc.ownership_ierror_has_compatible_clone_method(resource)
	}
}

fn test_ownership_source_ids_keep_global_and_descendant_metadata_defaults() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut tc := TypeChecker.new(&a)
		resource_id := flat.source_type_id('pkg.Resource[map[string]int]')
		tc.ownership_mark_owned_global('resource', 'pkg.resource', '.field', resource_id)
		tc.ownership_mark_owned_global('local', 'local', '.empty', 0)
		assert tc.ownership.owned_globals.type_id('pkg.resource.field')? == resource_id
		assert !tc.ownership.owned_globals.contains('resource.field')
		assert tc.ownership.owned_globals.type_id('local.empty')? == 0
		assert tc.ownership_owned_global_type_name('pkg.resource')? == resource_id
		tc.ownership_add_fn_return_descendant('make', 0, '.field', resource_id)
		tc.ownership_add_fn_return_descendant('make', 0, '.field', 0)
		tc.ownership_add_fn_return_descendant('make', 1, '.empty', 0)
		returns := tc.ownership.ownership_fn_return_descs['make']
		assert returns.len == 2
		assert returns[0].type_name == resource_id
		assert returns[1].type_name == flat.source_type_string
		tc.ownership_add_fn_param_descendant('take', 0, '.field', resource_id)
		tc.ownership_add_fn_param_descendant('take', 0, '.field', 0)
		tc.ownership_add_fn_param_descendant('take', 1, '.empty', 0)
		params := tc.ownership.ownership_fn_param_descs['take']
		assert params.len == 2
		assert params[0].type_name == resource_id
		assert params[1].type_name == flat.source_type_string
	}
}

fn test_autofree_sum_pointer_clone_checks_pointee_resources() {
	$if ownership ? {
		mut a := flat.FlatAst.new()
		mut tc := TypeChecker.new(&a)
		tc.ownership = new_ownership_state()
		tc.autofree_mode = true
		resource_id := flat.source_type_id('CloneResource')
		holder_id := flat.source_type_id('CloneHolder')
		choice_id := flat.source_type_id('CloneChoice')
		tc.structs[resource_id] = []StructField{}
		tc.ownership.drop_structs[resource_id] = true
		tc.structs[holder_id] = [StructField{
			name: 'resource'
			typ:  Type(Struct{ name_id: resource_id })
		}]
		// Visiting the value first must not suppress stricter validation of the box.
		tc.sum_types.set(choice_id, ['CloneHolder', '&CloneHolder'])
		assert tc.ownership_default_clone_missing_method(tc.parse_type(choice_id))? == 'CloneResource'
		resource := Type(Struct{ name_id: resource_id })
		tc.fn_ret_types['CloneResource.clone'] = &resource
		tc.register_generated_fn_param_types('CloneResource.clone', [Type(Pointer{ base_type: &resource })])
		assert tc.ownership_default_clone_missing_method(tc.parse_type(choice_id)) == none
		// Strict ownership retains its existing borrowed-pointer clone policy.
		tc.autofree_mode = false
		tc.fn_ret_types.delete('CloneResource.clone')
		tc.sum_types.set(choice_id, ['&CloneHolder', 'int'])
		assert tc.ownership_default_clone_missing_method(tc.parse_type(choice_id)) == none
	}
}
