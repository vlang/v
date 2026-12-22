module types

import v.flat

fn test_scope_binds_own_id_only_for_local_bindings() {
	mut parent := new_scope(unsafe { nil })
	id := flat.source_type_id('value')
	parent.insert_id(id, 'value', Type(int_))
	mut child := new_scope(parent)
	assert parent.binds_own_id(id)
	assert !child.binds_own_id(id)
	child.insert_id(id, 'value', Type(string_))
	assert child.binds_own_id(id)
	// Zero is the empty name and never bound; an absent name fails the bloom bit.
	assert !child.binds_own_id(0)
	assert !child.binds_own_id(flat.source_type_id('missing'))
}

fn test_scope_lookup_before_id_stops_exclusive_of_stop() {
	mut root := new_scope(unsafe { nil })
	id := flat.source_type_id('value')
	root.insert_id(id, 'value', Type(int_))
	mut middle := new_scope(root)
	middle_id := flat.source_type_id('middle_value')
	middle.insert_id(middle_id, 'middle_value', Type(bool_))
	leaf := new_scope(middle)
	assert leaf.lookup_before_id(id, unsafe { nil })? == Type(int_)
	// The binding above `middle` is hidden when `middle` is the stop.
	assert leaf.lookup_before_id(id, middle) == none
	assert leaf.lookup_before_id(id, root) == none
	// `middle` itself is searched, so its own binding is visible before root.
	assert leaf.lookup_before_id(middle_id, root)? == Type(bool_)
	assert leaf.lookup_before_id(middle_id, middle) == none
	assert leaf.lookup_before_id(flat.source_type_id('missing'), unsafe { nil }) == none
	assert leaf.contains_before_id(id, unsafe { nil })
	assert !leaf.contains_before_id(id, middle)
	assert leaf.contains_before_id(middle_id, root)
	assert !leaf.contains_before_id(middle_id, middle)
}

fn test_scope_owner_belongs_to_scope_and_chain() {
	mut root := new_scope(unsafe { nil })
	root_owner := root.insert_with_owner_id(flat.source_type_id('root'), 'root', Type(int_))
	mut middle := new_scope(root)
	middle_owner := middle.insert_with_owner_id(flat.source_type_id('middle'), 'middle',
		Type(string_))
	leaf := new_scope(middle)
	assert root_owner.belongs_to_scope(root)
	assert !root_owner.belongs_to_scope(middle)
	assert !root_owner.belongs_to_scope(unsafe { nil })
	// The chain from leaf up to root includes both middle and root.
	assert middle_owner.belongs_to_scope_chain_until(leaf, root)
	assert root_owner.belongs_to_scope_chain_until(leaf, root)
	// A stop below the owner excludes it.
	assert !root_owner.belongs_to_scope_chain_until(middle, middle)
	assert !middle_owner.belongs_to_scope_chain_until(unsafe { nil }, root)
	assert !middle_owner.belongs_to_scope_chain_until(leaf, unsafe { nil })
	// Reusing the scope changes its lifetime, so old owners no longer belong to it.
	root.reset(unsafe { nil })
	assert !root_owner.belongs_to_scope(root)
	assert !root_owner.belongs_to_scope_chain_until(leaf, root)
}

fn test_scope_owner_storage_key_requires_a_live_binding() {
	assert ScopeBindingOwner{}.storage_key() == ''
	owner := ScopeBindingOwner{
		index: 3
	}
	assert owner.storage_key() == ''
	mut scope := new_scope(unsafe { nil })
	live := scope.insert_with_owner_id(flat.source_type_id('value'), 'value', Type(int_))
	assert live.storage_key() != ''
	assert live.storage_key() == scope.storage_keys[live.index]
}

fn test_scope_binding_storage_key_text_is_exact() {
	ptr := u64(0x1f2e3d4c)
	assert scope_binding_storage_key_text(ptr, 2, 7, 9) == '${voidptr(ptr)}:2:7:9'
	assert scope_binding_storage_key_text(ptr, 2, 7, -1) == '${voidptr(ptr)}:2:7'
	assert scope_binding_storage_key_text(ptr, -1, -2, 5) == '${voidptr(ptr)}:-1:-2:5'
	assert scope_binding_storage_key_text(ptr, -1, -2, -1) == '${voidptr(ptr)}:-1:-2'
	assert scope_binding_storage_key_text(0, 0, 0, 0) == '0:0:0:0'
	// Decimal fields are written without a sign or leading zeros.
	assert scope_binding_storage_key_text(u64(0xa), 123456789, 987654321, 42) == '${voidptr(u64(0xa))}:123456789:987654321:42'
}

fn test_scope_module_globals_resolve_the_looking_modules_binding() {
	mut file_scope := new_scope(unsafe { nil })
	file_scope.module_name = 'main'
	file_scope.module_globals = &ScopeModuleGlobals{
		names: {
			'global': true
		}
	}
	file_scope.insert_id(flat.source_type_id('global'), 'global', Type(int_))
	file_scope.insert_id(flat.source_type_id('main.global'), 'main.global', Type(string_))
	file_scope.insert_id(flat.source_type_id('other.global'), 'other.global', Type(bool_))
	// A bare global lookup resolves to the qualified global of the looking module.
	main_child := new_scope(file_scope)
	assert main_child.lookup_id(flat.source_type_id('global'))? == Type(string_)
	mut other_child := new_scope(file_scope)
	other_child.module_name = 'other'
	assert other_child.lookup_id(flat.source_type_id('global'))? == Type(bool_)
	// A module without a qualified binding keeps the bare one.
	mut bare_child := new_scope(file_scope)
	bare_child.module_name = 'bare'
	assert bare_child.lookup_id(flat.source_type_id('global'))? == Type(int_)
}

fn test_scope_name_bit_is_a_single_stable_bit() {
	assert scope_name_bit('') == u64(1)
	for name in ['os', 'int', 'value', 'main.global'] {
		bit := scope_name_bit(name)
		assert bit != 0
		// Exactly one bit is set, so the mask can only produce false positives.
		assert bit & (bit - 1) == 0
		assert bit == scope_name_bit(name.clone())
	}
}
