import another_module
import option_models

fn selected_mode() ?another_module.Mode {
	return .compact
}

fn test_optional_enum_shares_name_with_imported_struct() {
	model := option_models.Mode{ value: 42 }
	assert model.value == 42
	mode := selected_mode() or { panic('missing mode') }
	assert mode == .compact
}
