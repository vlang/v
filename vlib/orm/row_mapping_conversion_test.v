module orm

import db.sqlite
import time

struct MappingNumbers {
	small    i8
	wide     u64
	rate     f32
	enabled  bool
	optional ?int = 7
}

struct MappingEmbeddedNumbers {
	MappingNumbers
	id      int @[primary]
	total   ?f64
	omitted int = 42
}

struct MappingFlatNumbers {
	id       int @[primary]
	small    i8
	wide     u64
	rate     f32
	enabled  bool
	optional ?int = 7
}

fn test_row_mapping_shared_conversions_for_embedded_and_flat_models() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut embedded := new_query[MappingEmbeddedNumbers](db)
	embedded.config.fields = ['id', 'MappingNumbers.small', 'MappingNumbers.wide', 'MappingNumbers.rate',
		'MappingNumbers.enabled', 'MappingNumbers.optional', 'total', 'omitted']
	embedded.hydration_fields = ['omitted']
	row := [Primitive(i16(1)), i64(-12), u32(4000000000), f64(2.5), f32(-0.5), Null{}, true, 99]
	result := embedded.map_row(row)!
	assert result.id == 1
	assert result.small == -12
	assert result.wide == u64(4000000000)
	assert result.rate == f32(2.5)
	assert result.enabled
	assert result.optional == ?int(7)
	assert result.total == ?f64(1.0)
	assert result.omitted == 42
	mut flat := new_query[MappingFlatNumbers](db)
	flat.config.fields = ['enabled', 'rate', 'small', 'wide', 'optional']
	flat_result := flat.map_row([Primitive(u8(0)), int(3), f64(-12.75), i64(99), Null{}])!
	assert flat_result.id == 0
	assert flat_result.small == -12
	assert flat_result.wide == 99
	assert flat_result.rate == f32(3)
	assert !flat_result.enabled
	assert flat_result.optional == none
}

struct MappingTimeFields {
	created time.Time
}

struct MappingEmbeddedTimeFields {
	MappingTimeFields
}

fn test_row_mapping_time_strings_preserve_parse_errors() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut flat := new_query[MappingTimeFields](db)
	flat.config.fields = ['created']
	flat.meta[0].typ = type_string
	expected := time.parse('2026-01-02 03:04:05')!
	value := flat.map_row([Primitive('2026-01-02 03:04:05')])!
	assert value.created == expected
	if _ := flat.map_row([Primitive('invalid time')]) {
		assert false, 'invalid flat time must return a parse error'
	} else {
		assert err.msg().len > 0
	}
	mut embedded := new_query[MappingEmbeddedTimeFields](db)
	embedded.config.fields = ['MappingTimeFields.created']
	embedded.meta[0].typ = type_string
	embedded_value := embedded.map_row([Primitive('2026-01-02 03:04:05')])!
	assert embedded_value.created == expected
	if _ := embedded.map_row([Primitive('invalid time')]) {
		assert false, 'invalid embedded time must return a parse error'
	} else {
		assert err.msg().len > 0
	}
}

struct AliasMappingChild {
	id        int @[primary]
	parent_id int
	name      string
}

type AliasMappingOne = AliasMappingChild

struct AliasMappingParent {
	id       int                @[primary]
	single   ?AliasMappingOne   @[sql: 'single_id']
	children ?[]AliasMappingOne @[fkey: parent_id]
}

fn test_row_mapping_preserves_optional_alias_relationships() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	// Singular and collection aliases retain their existing table-name resolution.
	for name in [new_query[AliasMappingOne](db).config.table.name,
		new_query[AliasMappingChild](db).config.table.name] {
		db.exec('create table if not exists ${name} (id integer primary key, parent_id integer, name text)')!
		db.exec("insert or ignore into ${name} values (2, 1, 'first'), (3, 1, 'second')")!
	}
	mut parent := new_query[AliasMappingParent](db)
	parent.config.fields = ['id', 'single_id']
	parent.relation_load_mode = .implicit
	row := parent.map_row([Primitive(1), 2])!
	single := row.single or { panic('missing singular alias relationship') }
	assert single.id == 2
	assert single.name == 'first'
	children := row.children or { panic('missing collection alias relationship') }
	assert children.len == 2
	assert children.map(it.name) == ['first', 'second']
}

struct ConditionEmbedded {
	tenant int @[sql: 'tenant_id']
}

struct ConditionFirst {
	ConditionEmbedded
	id   int    @[primary]
	name string @[sql: 'first_name'; sql_select: 'upper(first_name)']
}

struct ConditionSecond {
	id      int    @[primary]
	name    string @[sql: 'second_name']
	enabled bool
}

fn test_shared_condition_parser_keeps_each_models_metadata_and_query_state() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut first := new_query[ConditionFirst](db)
	mut second := new_query[ConditionSecond](db)

	first.where('(name LIKE ? OR tenant = ?) AND id >= ?', 'a%', 7, 2)!
	second.where('name = ?', 'two')!.or_where('enabled IS NULL OR id IN ?', [2, 3])!
	first.where('id != ?', 9)!

	assert first.where.fields == ['first_name', 'tenant_id', 'id', 'id']
	assert first.where.data == [Primitive('a%'), 7, 2, 9]
	assert first.where.kinds == [.orm_like, .eq, .ge, .neq]
	assert first.where.is_and == [false, true, true]
	assert first.where.parentheses == [[0, 1]]

	assert second.where.fields == ['second_name', 'enabled', 'id']
	assert second.where.kinds == [.eq, .is_null, .in]
	assert second.where.is_and == [false, false]
	assert second.where.data[0] == Primitive('two')
	assert second.where.data[1] == Primitive([Primitive(2), 3])

	first.config.fields = ['first_name', 'id']
	first.prepare()!
	second.prepare()!
	assert first.config.fields == ['first_name', 'id']
	assert first.config.select_exprs == ['upper(first_name)', 'id']
	assert first.config.types == [type_string, type_idx['int']]
	assert second.config.fields == ['id', 'second_name', 'enabled']
	assert second.config.select_exprs == ['id', 'second_name', 'enabled']
	assert second.config.types == [type_idx['int'], type_string, type_idx['bool']]
}

fn test_shared_condition_parser_preserves_error_text_and_positions() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut query := new_query[ConditionSecond](db)
	conditions := ['', 'id = ?', 'id + ?', ')', 'id = ? XOR name = ?']
	params := [
		[]Primitive{},
		[]Primitive{},
		[Primitive(1)],
		[]Primitive{},
		[Primitive(1), 'x'],
	]
	expected := [
		'parse_conditions(): empty condition',
		'parse_conditions(): condition requires `1` params but got `0`\n\tid = ?\n\t^\n',
		'parse_conditions(): unsupported operator: `+`\n\tid + ?\n\t   ^\n',
		'parse_conditions: unexpected `)`\n\t)\n\t^\n',
		'parse_conditions(): unexpected `XOR`, maybe `AND`,`OR`\n\tid = ? XOR name = ?\n\t       ^\n',
	]
	for i, condition in conditions {
		query.reset()
		query.parse_conditions(condition, params[i]) or {
			assert err.msg() == expected[i]
			continue
		}
		assert false, 'expected an error for ${condition}'
	}

	query.reset()
	query.where.parentheses = [[0, -1]]
	query.prepare() or {
		assert err.msg() == 'prepare(): missing `)`'
		assert query.config.fields.len == 0
		return
	}
	assert false, 'expected an unmatched parenthesis error'
}

type MetadataInt = int

type MetadataTime = time.Time

enum MetadataStatus {
	first
	second
}

struct MetadataEmbedded {
	enabled bool
	ratio   ?f64
}

struct MetadataRelation {
	id int
}

struct MetadataModel {
	MetadataEmbedded
	id            int @[primary]
	alias         MetadataInt
	optional      ?MetadataInt
	created       MetadataTime
	deleted       ?MetadataTime
	status        MetadataStatus
	optional_enum ?MetadataStatus
	text          ?string
	relation      MetadataRelation
	skipped       string @[sql: '-']
}

fn test_metadata_classification_preserves_embedded_optional_and_alias_types() {
	meta := struct_meta[MetadataModel]()
	expected := {
		'MetadataEmbedded.enabled': type_idx['bool']
		'MetadataEmbedded.ratio':   type_idx['f64']
		'id':                       type_idx['int']
		'alias':                    type_idx['int']
		'optional':                 type_idx['int']
		'created':                  time_
		'deleted':                  time_
		'status':                   enum_
		'optional_enum':            enum_
		'text':                     type_string
		'relation':                 type_idx['int']
	}
	assert meta.len == expected.len
	for field in meta {
		assert field.name in expected, field.name
		assert field.typ == expected[field.name], field.name
		assert field.nullable == (field.name in ['MetadataEmbedded.ratio', 'optional', 'deleted',
			'optional_enum', 'text']), field.name
	}
}

struct MetadataArrays {
	values          []string
	optional_values ?[]string
	skipped         string @[skip]
}

fn test_metadata_preserves_array_and_attribute_flags() {
	arrays := struct_meta[MetadataArrays]()
	assert arrays.map(it.name) == ['values', 'optional_values']
	assert arrays.all(it.is_arr)
	assert !arrays[0].nullable
	assert arrays[1].nullable
	model := struct_meta[MetadataModel]()
	id := model.filter(it.name == 'id')[0]
	assert id.attrs.any(it.name == 'primary')
}

fn infix_value() Primitive {
	leaf := Primitive(7)
	return InfixType{
		name:     'count'
		operator: .add
		right:    &leaf
	}
}

fn test_primitive_has_finite_inline_recursive_layout() {
	assert sizeof(Primitive) > sizeof(InfixType)
	value := infix_value()
	copy := value
	assert value is InfixType
	assert copy is InfixType
	assert *(copy as InfixType).right == Primitive(7)
	assert (copy as InfixType).name == 'count'
}
