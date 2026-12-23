import v.tests.enums.enumaliasstr

enum AliasFieldKind {
	one
	two
	three
}

type AliasFieldKindAlias = AliasFieldKind
type AliasFieldKindChain = AliasFieldKindAlias

struct AliasFieldHolder {
	kind  AliasFieldKindAlias
	chain AliasFieldKindChain
}

fn test_enum_alias_struct_field_str() {
	holder := AliasFieldHolder{AliasFieldKind.three, AliasFieldKind.two}
	assert holder.kind.str() == 'three'
	assert holder.chain.str() == 'two'
	assert '${holder.kind}' == 'three'
	assert AliasFieldHolder{AliasFieldKind.one, AliasFieldKind.two}.kind.str() == 'one'
}

enum CustomAliasFieldKind {
	one
}

fn (kind CustomAliasFieldKind) str() string {
	return 'custom kind'
}

type CustomAliasField = CustomAliasFieldKind
type CustomAliasFieldChain = CustomAliasField

fn optional_custom_alias_field() ?CustomAliasFieldChain {
	return CustomAliasFieldKind.one
}

fn test_unwrapped_enum_alias_uses_inherited_custom_str() {
	assert (optional_custom_alias_field() or { panic('missing kind') }).str() == 'custom kind'
}

type CustomMethodAlias = CustomAliasFieldKind

fn (kind CustomMethodAlias) str() string {
	return 'custom alias'
}

type CustomMethodAliasChain = CustomMethodAlias

fn optional_custom_method_alias() ?CustomMethodAliasChain {
	return CustomAliasFieldKind.one
}

fn test_unwrapped_enum_alias_uses_intermediate_custom_str() {
	assert (optional_custom_method_alias() or { panic('missing kind') }).str() == 'custom alias'
}

type CustomMethodAliasDeep = CustomMethodAliasChain

struct CustomMethodAliasHolder {
	value CustomMethodAliasDeep
}

fn test_deep_enum_alias_interpolation_uses_intermediate_custom_str() {
	value := CustomMethodAliasDeep(CustomAliasFieldKind.one)
	assert value.str() == 'custom alias'
	assert '${value}' == 'custom alias'
}

fn test_deep_enum_alias_struct_str_uses_intermediate_custom_str() {
	holder := CustomMethodAliasHolder{CustomMethodAliasDeep(CustomAliasFieldKind.one)}
	assert holder.str() == 'CustomMethodAliasHolder{\n    value: custom alias\n}'
	assert '${holder}' == 'CustomMethodAliasHolder{\n    value: custom alias\n}'
}

struct QualifiedAliasHolder {
	value enumaliasstr.AliasDeep
}

fn test_qualified_alias_struct_str() {
	value := enumaliasstr.AliasDeep(enumaliasstr.Kind.one)
	local := QualifiedAliasHolder{value}
	assert local.value.str() == 'custom imported alias'
	assert '${local.value}' == 'custom imported alias'
	assert local.str() == 'QualifiedAliasHolder{\n    value: custom imported alias\n}'
	assert '${local}' == 'QualifiedAliasHolder{\n    value: custom imported alias\n}'
}

fn test_imported_alias_struct_str() {
	value := enumaliasstr.AliasDeep(enumaliasstr.Kind.one)
	imported := enumaliasstr.Holder{value}
	assert imported.value.str() == 'custom imported alias'
	assert '${imported.value}' == 'custom imported alias'
	assert imported.str() == 'enumaliasstr.Holder{\n    value: custom imported alias\n}'
	assert '${imported}' == 'enumaliasstr.Holder{\n    value: custom imported alias\n}'
}
