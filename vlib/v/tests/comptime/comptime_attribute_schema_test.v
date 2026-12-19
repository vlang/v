import attrscomposition as left
import attrscomposition as right
import attrscomposition { Color }

// Typed custom attribute materialization (vlang/rfcs#35): a use whose name
// matches a registered `@[attribute]` schema exposes its fields in
// `$for attr in X.attributes` when narrowed by `$if attr is Schema`.
@[attribute]
struct TestRoute {
	path   string
	count  int
	active bool
}

@[attribute: 'fn'; repeatable]
struct LocalFlag {
	param         string
	default_value bool
}

@[LocalFlag(param: 'first', default_value: true)]
@[inline]
@[LocalFlag(param: 'second', default_value: false)]
fn flags_in_separate_groups() {}

@[LocalFlag(param: 'first', default_value: true); inline; LocalFlag(param: 'second', default_value: false)]
fn flags_in_one_group() {}

@[left.Flag(param: 'first', default_value: true); inline; right.Flag(param: 'second', default_value: false)]
fn flags_through_aliases() {}

fn test_repeatable_schema_preserves_argument_binding_and_order() {
	mut separate := []string{}
	$for attr in flags_in_separate_groups.attributes {
		$if attr is LocalFlag {
			separate << '${attr.param}/${attr.default_value}'
		} $else {
			separate << attr.name
		}
	}
	mut combined := []string{}
	$for attr in flags_in_one_group.attributes {
		$if attr is LocalFlag {
			combined << '${attr.param}/${attr.default_value}'
		} $else {
			combined << attr.name
		}
	}
	mut aliased := []string{}
	$for attr in flags_through_aliases.attributes {
		$if attr is right.Flag {
			aliased << '${attr.param}/${attr.default_value}'
		} $else {
			aliased << attr.name
		}
	}
	assert separate == ['first/true', 'inline', 'second/false']
	assert combined == separate
	assert aliased == separate
}

@[TestRoute('/index', count: 3, active: true)]
@[deprecated: 'old']
fn test_route_fn() {}

fn test_attribute_schema_is_narrowing() {
	mut seen_route := false
	mut seen_other := ''
	$for attr in test_route_fn.attributes {
		$if attr is TestRoute {
			seen_route = true
			assert attr.path == '/index'
			assert attr.count == 3
			assert attr.active == true
		} $else {
			seen_other = attr.name
		}
	}
	assert seen_route
	assert seen_other == 'deprecated'
}

fn test_attribute_schema_negation() {
	mut legacy := []string{}
	$for attr in test_route_fn.attributes {
		$if attr !is TestRoute {
			legacy << attr.name
		}
	}
	assert legacy == ['deprecated']
}

fn test_attribute_schema_name_view() {
	mut names := []string{}
	$for attr in test_route_fn.attributes {
		names << attr.name
	}
	assert names == ['TestRoute', 'deprecated']
}

fn schema_metadata_name(a VAttribute) string {
	return a.name
}

fn schema_metadata[T]() []VAttribute {
	mut attrs := []VAttribute{}
	$for attr in T.attributes {
		attrs << attr
	}
	return attrs
}

@[TestRoute('/type', count: 4, active: false)]
struct SchemaMetadataType {}

fn test_attribute_schema_value_uses_keep_metadata() {
	mut attrs := []VAttribute{}
	$for attr in test_route_fn.attributes {
		copy := attr
		assert copy.name == schema_metadata_name(attr)
		attrs << attr
	}
	assert attrs.len == 2
	assert attrs[0].name == 'TestRoute'
	assert attrs[0].arg == '/index'
	assert attrs[1].name == 'deprecated'
	generic_attrs := schema_metadata[SchemaMetadataType]()
	assert generic_attrs.len == 1
	assert generic_attrs[0].name == 'TestRoute'
	assert generic_attrs[0].arg == '/type'
}

@[attribute]
struct SchemaMetadataFields {
	name    string
	arg     string
	has_arg bool
	kind    int
}

@[SchemaMetadataFields('custom', arg: 'value', has_arg: false, kind: 7)]
fn schema_metadata_fields() {}

fn test_attribute_schema_fields_override_metadata_only_when_narrowed() {
	mut seen := false
	$for attr in schema_metadata_fields.attributes {
		assert attr.name == 'SchemaMetadataFields'
		$if attr is SchemaMetadataFields {
			assert attr.name == 'custom'
			assert attr.arg == 'value'
			assert !attr.has_arg
			assert attr.kind == 7
			$if attr.name == 'custom' && attr.arg == 'value' && !attr.has_arg && attr.kind == 7 {
				seen = true
			}
			copy := attr
			assert copy.name == 'SchemaMetadataFields'
		}
	}
	assert seen
}

@[attribute]
struct TestDefaults {
	path   string = '/default'
	count  int    = 7
	active bool   = true
}

@[TestDefaults]
fn test_defaults_fn() {}

fn test_attribute_schema_default_values() {
	mut seen := false
	$for attr in test_defaults_fn.attributes {
		$if attr is TestDefaults {
			seen = true
			assert attr.path == '/default'
			assert attr.count == 7
			assert attr.active == true
		}
	}
	assert seen
}

@[attribute]
struct TestEmptyDefault {
	path string = ''
}

@[TestEmptyDefault]
fn test_empty_default_fn() {}

fn test_attribute_schema_empty_string_default() {
	mut seen := false
	$for attr in test_empty_default_fn.attributes {
		$if attr is TestEmptyDefault {
			assert attr.path == ''
			seen = true
		}
	}
	assert seen
}

const schema_default_count = 21
const schema_default_path = '/const-path'
const schema_default_path_alias = schema_default_path
const schema_default_active = true
const schema_quoted_path = "'with quotes'"
const alpha = SchemaDefaultMode.beta

enum SchemaDefaultMode {
	alpha
	beta
	gamma
}

@[attribute]
struct TestComputedDefaults {
	sum     int               = 2 + 3
	doubled int               = schema_default_count * 2
	neg     int               = -schema_default_count
	active  bool              = !false
	flag    bool              = schema_default_active
	path    string            = schema_default_path
	aliased string            = schema_default_path_alias
	direct  SchemaDefaultMode = .gamma
	qual    SchemaDefaultMode = SchemaDefaultMode.beta
	state   SchemaDefaultMode = alpha
	quoted  string            = '"hello"'
	text    string            = schema_quoted_path
	same    bool              = 9007199254740992 == 9007199254740993
	ordered bool              = true && (9007199254740992 < 9007199254740993)
}

@[TestComputedDefaults]
fn test_computed_defaults_fn() {}

fn test_attribute_schema_computed_default_values() {
	mut seen := false
	$for attr in test_computed_defaults_fn.attributes {
		$if attr is TestComputedDefaults {
			seen = true
			assert attr.sum == 5
			assert attr.doubled == 42
			assert attr.neg == -21
			assert attr.active == true
			assert attr.flag == true
			assert attr.path == '/const-path'
			assert attr.aliased == '/const-path'
			assert attr.direct == SchemaDefaultMode.gamma
			assert attr.qual == SchemaDefaultMode.beta
			assert attr.state == SchemaDefaultMode.beta
			assert attr.quoted == '"hello"'
			assert attr.text == schema_quoted_path
			assert !attr.same
			assert attr.ordered
		}
	}
	assert seen
}

@[attribute]
struct TestMethodSchema {
	path   string
	suffix string = "'end'"
}

fn (m TestMethodSchema) key() string {
	return 'KEY:' + m.path + m.suffix
}

fn (m TestMethodSchema) with_prefix(p string) string {
	return p + m.path
}

@[TestMethodSchema('/idx')]
fn test_method_fn() {}

fn test_attribute_schema_method_calls() {
	mut seen := false
	$for attr in test_method_fn.attributes {
		$if attr is TestMethodSchema {
			seen = true
			assert attr.key() == "KEY:/idx'end'"
			assert attr.with_prefix('/api') == '/api/idx'
			assert attr.path == '/idx'
		}
	}
	assert seen
}

type SchemaPath = string
type SchemaNumber = uint
type SchemaBoolean = bool

@[attribute]
struct SchemaResolvedTypes {
	path   SchemaPath
	count  uint
	letter rune
	number SchemaNumber
	active SchemaBoolean
}

@[SchemaResolvedTypes('/alias', count: 8, letter: 65, number: 9, active: true)]
fn schema_resolved_types() {}

fn test_attribute_schema_resolves_aliases_and_integer_types() {
	mut seen := false
	$for attr in schema_resolved_types.attributes {
		$if attr is SchemaResolvedTypes {
			path := attr.path
			count := attr.count
			letter := attr.letter
			number := attr.number
			active := attr.active
			assert typeof(path).name == 'SchemaPath'
			assert typeof(count).name == 'uint'
			assert typeof(letter).name == 'rune'
			assert typeof(number).name == 'SchemaNumber'
			assert typeof(active).name == 'SchemaBoolean'
			assert path == SchemaPath('/alias')
			assert count == 8
			assert letter == `A`
			assert number == SchemaNumber(9)
			assert active == SchemaBoolean(true)
			seen = true
		}
	}
	assert seen
}

@[attribute]
struct SchemaMethodField {
	str string
}

@[SchemaMethodField('field value')]
fn schema_method_field() {}

fn test_attribute_schema_fields_do_not_replace_method_callees() {
	mut seen := false
	$for attr in schema_method_field.attributes {
		copy := attr
		assert attr.str() == copy.str()
		$if attr is SchemaMethodField {
			assert attr.str == 'field value'
			assert attr.str() == copy.str()
			seen = true
		}
	}
	assert seen
}

@[attribute]
struct Custom {
	flag  bool
	count int
}

// vfmt off
@[deprecated('use NewPositional instead')]
struct OldPositional {}

@[deprecated(msg: 'use NewNamed instead', after: '2999-01-01')]
struct OldNamed {}

@[deprecated('use NewMixed instead', after: '2999-01-02')]
struct OldMixed {}

@[Custom(flag: true, count: 2)]
struct CustomNamed {}
// vfmt on

fn test_attribute_call_syntax_positional_and_named_args() {
	mut positional_msg := ''
	$for attr in OldPositional.attributes {
		if attr.name == 'deprecated' {
			positional_msg = attr.arg
		}
	}
	assert positional_msg == 'use NewPositional instead'

	mut named_msg := ''
	mut named_after := ''
	$for attr in OldNamed.attributes {
		if attr.name == 'deprecated' {
			named_msg = attr.arg
		}
		if attr.name == 'deprecated_after' {
			named_after = attr.arg
		}
	}
	assert named_msg == 'use NewNamed instead'
	assert named_after == '2999-01-01'

	mut mixed_msg := ''
	mut mixed_after := ''
	$for attr in OldMixed.attributes {
		if attr.name == 'deprecated' {
			mixed_msg = attr.arg
		}
		if attr.name == 'deprecated_after' {
			mixed_after = attr.arg
		}
	}
	assert mixed_msg == 'use NewMixed instead'
	assert mixed_after == '2999-01-02'
}

fn test_attribute_call_syntax_generic_named_args() {
	mut has_custom := false
	mut custom_flag := ''
	mut custom_count := ''
	$for attr in CustomNamed.attributes {
		$if attr is Custom {
			has_custom = true
			custom_flag = attr.flag.str()
			custom_count = attr.count.str()
		}
	}
	assert has_custom
	assert custom_flag == 'true'
	assert custom_count == '2'
}

@[attribute]
struct Foo {
	value bool
}

@[attribute]
struct Amount {
	value int
}

@[attribute]
struct Marker {}

@[Foo: true]
@[name: 'abc']
@[Amount: 2]
@[Marker]
struct Abc {}

fn test_comptime_for_attributes() {
	mut res := ''
	mut amount := 0
	$for attr in Abc.attributes {
		if attr.name == 'Amount' && attr.has_arg && attr.kind == .number {
			amount = attr.arg.int()
		}
		if attr.name == 'name' && attr.has_arg && attr.kind == .string {
			res = attr.arg
		}
	}
	res = res.repeat(amount)
	assert res == 'abcabc'
}

fn test_attributes() {
	$for attr in Abc.attributes {
		if attr.has_arg && attr.kind == .string {
			assert attr.name == 'name'
			assert attr.arg == 'abc'
		} else if attr.has_arg && attr.kind == .number {
			assert attr.name == 'Amount'
			assert attr.arg == '2'
		} else if attr.kind != .bool {
			assert attr.name == 'Marker'
		}
	}
}

fn test_attr_boolean() {
	mut bool_fields := []string{}
	$for attr in Abc.attributes {
		if attr.kind == .bool {
			bool_fields << attr.name
		}
	}
	assert bool_fields.len == 1
	assert bool_fields[0] == 'Foo'
}

@[attribute]
struct AttrStr {
	value string
}

@[attribute]
struct AttrNum {
	value int
}

@[attribute]
struct AttrBoolT {
	value bool
}

@[attribute]
struct AttrBoolF {
	value bool
}

@[attribute]
struct AttrCall {
	field string
}

@[attribute]
struct AttrPos {
	first  string
	second string
}

@[attribute]
struct AttrPos2 {
	first  string
	second string
}

@[attribute]
struct AttrNamed {
	msg   string
	after string
}

@[attribute]
struct AttrTypes {
	first  int
	second bool
}

@[attribute]
struct AttrEmpty {}

@[attribute]
struct AttrMulti {
	value int
}

@[attribute]
struct AttrOther {}

@[attribute]
struct AttrPlain {}

// Characterization of the current attribute shapes produced by the
// parser and observed through comptime `$for ... .attributes`.
// The parser flattens `@[Name(args)]` into a base attribute plus
// `Name_arg: value` pieces. A registered schema groups those pieces
// into one comptime attribute with typed fields.
// Note: `vfmt` moves the bare `@[AttrPlain]` group after the
// valued groups (canonical attribute order); iteration follows
// that source order.
// vfmt off
@[AttrStr: 'hello']
@[AttrNum: 42]
@[AttrBoolT: true]
@[AttrBoolF: false]
@[AttrCall(field: 'value')]
@[AttrPos('p0', second: 's1')]
@[AttrPos2('a', 'b')]
@[AttrNamed(msg: 'hello', after: '2026-01-01')]
@[AttrTypes(1, true)]
@[AttrEmpty()]
@[AttrMulti: 1; AttrOther]
@[AttrPlain]
struct AttrShapes {}
// vfmt on

fn test_attr_shapes_decl_attributes() {
	mut got := []string{}
	$for attr in AttrShapes.attributes {
		mut kind := 'plain'
		if attr.kind == .string {
			kind = 'string'
		} else if attr.kind == .number {
			kind = 'number'
		} else if attr.kind == .bool {
			kind = 'bool'
		}
		has_arg := if attr.has_arg { 'true' } else { 'false' }
		got << '${attr.name}|${has_arg}|${attr.arg}|${kind}'
		$if attr is AttrCall {
			assert attr.field == 'value'
		}
		$if attr is AttrPos {
			assert attr.first == 'p0'
			assert attr.second == 's1'
		}
		$if attr is AttrPos2 {
			assert attr.first == 'a'
			assert attr.second == 'b'
		}
		$if attr is AttrNamed {
			assert attr.msg == 'hello'
			assert attr.after == '2026-01-01'
		}
		$if attr is AttrTypes {
			assert attr.first == 1
			assert attr.second
		}
	}
	// Schemas group their flattened arguments into one comptime attribute.
	assert got == [
		'AttrStr|true|hello|string',
		'AttrNum|true|42|number',
		'AttrBoolT|true|true|bool',
		'AttrBoolF|true|false|bool',
		'AttrCall|false||plain',
		'AttrPos|true|p0|string',
		'AttrPos2|true|a|string',
		'AttrNamed|false||plain',
		'AttrTypes|true|1|number',
		'AttrEmpty|false||plain',
		'AttrMulti|true|1|number',
		'AttrOther|false||plain',
		'AttrPlain|false||plain',
	]
}

@[attribute]
struct ApiName {
	value string
}

@[attribute]
struct Secured {
	value bool
}

@[attribute]
struct Retries {
	value int
}

struct MethodAttributeHolder {}

@[ApiName: 'handler']
@[Secured: true]
@[Retries: 3]
fn (m MethodAttributeHolder) endpoint() {}

fn (m MethodAttributeHolder) no_attrs() {}

fn find_method_attr(attrs []VAttribute, name string, kind AttributeKind) string {
	for attr in attrs {
		if attr.name == name && attr.kind == kind {
			return attr.arg
		}
	}
	return ''
}

fn test_comptime_method_attributes_are_structured() {
	mut saw_endpoint := false
	mut saw_no_attrs := false
	$for method in MethodAttributeHolder.methods {
		if method.name == 'endpoint' {
			saw_endpoint = true
			assert method.attrs.len == 3
			assert method.attributes.len == 3
			assert find_method_attr(method.attributes, 'ApiName', .string) == 'handler'
			assert find_method_attr(method.attributes, 'Secured', .bool) == 'true'
			assert find_method_attr(method.attributes, 'Retries', .number) == '3'
		}
		if method.name == 'no_attrs' {
			saw_no_attrs = true
			assert method.attrs.len == 0
			assert method.attributes.len == 0
		}
	}
	assert saw_endpoint
	assert saw_no_attrs
}

@[attribute]
struct TestArraySchema {
	paths []string
	nums  []int
}

@[TestArraySchema(paths: ['/a', '/b', '\101'], nums: [1 -010, - 0o10])]
fn test_array_schema_fn() {}

fn test_attribute_schema_array_values() {
	mut seen := false
	$for attr in test_array_schema_fn.attributes {
		$if attr is TestArraySchema {
			assert attr.paths == ['/a', '/b', 'A']
			assert attr.nums == [1, -10, -8]
			seen = true
		}
	}
	assert seen
}

enum TestArrayEdgeMode {
	read
	write
}

@[attribute]
struct TestArrayEdgesSchema {
	tags  []string
	empty []string
	modes []TestArrayEdgeMode
}

@[TestArrayEdgesSchema(tags: ['a,b', 'c]d', 'it\'s', '[x]'], empty: [], modes: [.read, .write])]
fn test_array_edges_schema_fn() {}

fn test_attribute_schema_array_edge_values() {
	mut seen := false
	$for attr in test_array_edges_schema_fn.attributes {
		$if attr is TestArrayEdgesSchema {
			assert attr.tags == ['a,b', 'c]d', "it's", '[x]']
			assert attr.empty.len == 0
			assert attr.modes.len == 2
			assert attr.modes[0] == TestArrayEdgeMode.read
			assert attr.modes[1] == TestArrayEdgeMode.write
			seen = true
		}
	}
	assert seen
}

@[attribute]
struct TestArrayCommentSchema {
	flags []bool
}

@[TestArrayCommentSchema(flags: [true /* outer /* nested */ still a comment */, false, /* trailing */ ])]
fn test_array_comment_schema_fn() {}

fn test_attribute_schema_array_strips_comments() {
	mut seen := false
	$for attr in test_array_comment_schema_fn.attributes {
		$if attr is TestArrayCommentSchema {
			assert attr.flags == [true, false]
			seen = true
		}
	}
	assert seen
}

@[attribute]
struct TestArrayRawSchema {
	labels []string
}

@[TestArrayRawSchema(labels: [r'a\', 'b', r'${raw}', '\${escaped}'])]
fn test_array_raw_schema_fn() {}

fn test_attribute_schema_array_honors_raw_strings() {
	mut seen := false
	$for attr in test_array_raw_schema_fn.attributes {
		$if attr is TestArrayRawSchema {
			assert attr.labels == ['a\\', 'b', r'${raw}', r'${escaped}']
			seen = true
		}
	}
	assert seen
}

type TestArrayModeAlias = TestArrayEdgeMode
type TestArraySecondAlias = TestArrayModeAlias

@[attribute]
struct TestArrayMetadataSchema {
	arg  []int
	name []string
	kind []TestArrayModeAlias
}

@[TestArrayMetadataSchema(arg: [1 2 /* second */, 0x10, -3], name: [r'a,b', '0x10'], kind: [.write])]
fn test_array_metadata_schema_fn() {}

fn test_attribute_array_membership_in_narrowed_conditions() {
	mut seen := false
	$for attr in test_array_metadata_schema_fn.attributes {
		$if attr is TestArrayMetadataSchema {
			assert 2 in attr.arg
			assert 16 in attr.arg
			assert 'a,b' in attr.name
			$if 2 in attr.arg && 16 in attr.arg && 0x10 in attr.arg && 'a,b' in attr.name && '16' !in attr.name {
				$if -3 in attr.arg && 3 !in attr.arg && -2 !in attr.arg {
					$if TestArrayEdgeMode.write in attr.kind && TestArrayEdgeMode.read !in attr.kind {
						$if .write in attr.kind && TestArraySecondAlias.write in attr.kind {
							seen = true
						}
					}
				}
			}
		}
	}
	assert seen
}

@[attribute]
struct TestArrayImportSchema {
	arg []Color
}

@[TestArrayImportSchema(arg: [.first])]
fn test_array_import_schema_fn() {}

fn test_attribute_array_selective_import_membership() {
	mut seen := false
	$for attr in test_array_import_schema_fn.attributes {
		$if attr is TestArrayImportSchema {
			assert Color.first in attr.arg
			$if Color.first in attr.arg && Color.plain !in attr.arg {
				seen = true
			}
		}
	}
	assert seen
}

enum TestArrayMetadataName {
	typ
	unaliased_typ
	other
}

@[attribute]
struct TestArrayDefaults {
	arg   []TestArrayMetadataName
	nums  []int    = [-2, 0x10]
	names []string = ['a,b', 'c', r'${raw}']
	count int      = 1
}

fn (a TestArrayDefaults) total() int {
	return a.nums[1] + a.count + a.arg.len
}

@[TestArrayDefaults(arg: [.typ, .unaliased_typ])]
fn test_array_defaults_fn() {}

fn test_attribute_array_defaults_and_metadata_like_members() {
	mut seen := false
	$for attr in test_array_defaults_fn.attributes {
		$if attr is TestArrayDefaults {
			assert attr.nums == [-2, 16]
			assert attr.names == ['a,b', 'c', r'${raw}']
			assert attr.total() == 19
			$if .typ in attr.arg && TestArrayMetadataName.typ in attr.arg {
				$if .unaliased_typ in attr.arg && TestArrayMetadataName.unaliased_typ in attr.arg {
					$if TestArrayMetadataName.other !in attr.arg {
						seen = true
					}
				}
			}
		}
	}
	assert seen
}
