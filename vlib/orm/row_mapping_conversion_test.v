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
