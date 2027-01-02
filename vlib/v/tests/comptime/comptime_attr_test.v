import attraliastarget

// Whole-string metadata preserves arbitrary legacy names without a schema.
@['bar'; 'foo']
fn abc() {
}

@['foo']
struct Foo {
}

@['bar']
fn Foo.bar() {
}

@['baz']
enum EnumFoo {
	a
	b
}

@['iface']
interface IFoo {
}

@['custom']
type CustomType = EnumFoo | Foo

fn test_comptime_attributes() {
	mut c := 0
	$for f in abc.attributes {
		dump(f)
		assert f.name in ['foo', 'bar']
		c++
	}
	assert c == 2

	$for f in Foo.attributes {
		dump(f)
		assert f.name == 'foo'
		c++
	}
	assert c == 3

	a := Foo.bar
	$for f in a.attributes {
		dump(f)
		assert f.name == 'bar'
		c++
	}
	assert c == 4

	b := abc
	$for f in b.attributes {
		dump(f)
		assert f.name in ['foo', 'bar']
		c++
	}
	assert c == 6

	$for f in EnumFoo.attributes {
		dump(f)
		assert f.name == 'baz'
		c++
	}
	assert c == 7

	$for f in IFoo.attributes {
		dump(f)
		assert f.name == 'iface'
		c++
	}
	assert c == 8

	$for f in CustomType.attributes {
		dump(f)
		assert f.name == 'custom'
		c++
	}
	assert c == 9
}

@[footer: 'Hello
World']
pub struct Config {}

fn test_comptime_multiline_attribute() {
	$for a in Config.attributes {
		assert a.arg == 'Hello\nWorld'
	}
}

@[non_exhaustive]
enum AttrTargetEnum {
	first
	second
}

type AttrTargetEnumAlias = AttrTargetEnum

fn test_comptime_enum_alias_inherits_attributes() {
	mut names := []string{}
	$for a in AttrTargetEnumAlias.attributes {
		names << a.name
	}
	assert 'non_exhaustive' in names
}

// Same shares its name with a struct in attraliastarget.
@[deprecated: 'main']
struct Same {}

type SameAlias = Same
type SameAliasTwice = SameAlias
type ImportedAlias = attraliastarget.Same
type ImportedAliasTwice = attraliastarget.SameAlias

@['own']
type OwnAttributeAlias = Same

type OwnAttributeAliasTwice = OwnAttributeAlias

type PlainAlias = int
type ArrayAlias = []Same
type PointerAlias = &Same

fn alias_target_attribute_names[T]() []string {
	mut names := []string{}
	$for a in T.attributes {
		names << '${a.name}:${a.arg}'
	}
	return names
}

fn test_comptime_struct_alias_inherits_attributes() {
	mut names := []string{}
	$for a in SameAlias.attributes {
		names << '${a.name}:${a.arg}'
	}
	assert names == ['deprecated:main']
	assert alias_target_attribute_names[SameAlias]() == ['deprecated:main']
}

fn test_comptime_alias_of_alias_inherits_attributes() {
	assert alias_target_attribute_names[SameAliasTwice]() == ['deprecated:main']
	assert alias_target_attribute_names[ImportedAliasTwice]() == ['deprecated:module']
}

fn test_comptime_imported_alias_inherits_attributes() {
	assert alias_target_attribute_names[attraliastarget.SameAlias]() == ['deprecated:module']
	assert alias_target_attribute_names[ImportedAlias]() == ['deprecated:module']
	assert attraliastarget.label_text[attraliastarget.LabelledAlias]() == 'imported'
}

fn test_comptime_alias_with_own_attributes_keeps_them() {
	assert alias_target_attribute_names[OwnAttributeAlias]() == ['own:']
	assert alias_target_attribute_names[OwnAttributeAliasTwice]() == ['own:']
}

fn test_comptime_alias_target_ignores_same_name_in_the_reflecting_module() {
	assert attraliastarget.attribute_names[Same]() == ['deprecated:main']
	assert attraliastarget.attribute_names[SameAlias]() == ['deprecated:main']
	assert attraliastarget.attribute_names[SameAliasTwice]() == ['deprecated:main']
	assert attraliastarget.attribute_names[ImportedAlias]() == ['deprecated:module']
}

fn test_comptime_alias_of_a_composite_type_has_no_attributes() {
	assert alias_target_attribute_names[PlainAlias]() == []
	assert alias_target_attribute_names[ArrayAlias]() == []
	assert alias_target_attribute_names[PointerAlias]() == []
}
