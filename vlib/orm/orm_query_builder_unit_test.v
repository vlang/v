// vtest vflags: -w
// SaveModel uses the deprecated `sql_insert_only` attribute on purpose.
module orm

import time

@[heap]
struct QbFakeConn {
mut:
	updates      int
	last_update  QueryData
	last_insert  QueryData
	last_deleted QueryData
}

fn (mut c QbFakeConn) select(config SelectConfig, data QueryData, where QueryData) ![][]Primitive {
	return [][]Primitive{}
}

fn (mut c QbFakeConn) insert(table Table, data QueryData) ! {
	c.last_insert = data
}

fn (mut c QbFakeConn) update(table Table, data QueryData, where QueryData) ! {
	c.updates++
	c.last_update = data
}

fn (mut c QbFakeConn) delete(table Table, where QueryData) ! {
	c.last_deleted = where
}

fn (mut c QbFakeConn) create(table Table, fields []TableField) ! {}

fn (mut c QbFakeConn) drop(table Table) ! {}

fn (mut c QbFakeConn) last_id() int {
	return 7
}

fn (mut c QbFakeConn) execute(query string) ![]Row {
	return []Row{}
}

struct QbGrandchild {
	id int @[primary]
}

struct QbChild {
	id         int @[primary]
	parent_id  int
	name       string
	grandchild QbGrandchild
}

struct QbParent {
	id             int       @[primary]
	name           string    @[sql: 'parent_name']
	children       []QbChild @[fkey: parent_id]
	child          QbChild
	optional_child ?QbChild
}

fn test_new_query_table_and_meta() {
	mut conn := &QbFakeConn{}
	q := new_query[QbParent](conn)
	assert q.config.table.name == 'qbparent'
	assert 'id' in q.meta.map(it.name)
	assert 'parent_name' in q.valid_sql_field_names
	assert 'parent_name' in q.config.table.columns
}

fn test_include_and_then_include_paths() {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.include('child')!
	assert q.include_paths.len == 1
	assert q.include_paths[0] == ['child']
	q.include('child')!
	assert q.include_paths.len == 1
	q.then_include('grandchild')!
	assert q.include_paths.len == 2
	assert q.include_paths[1] == ['child', 'grandchild']
	q.reset()
	assert q.include_paths.len == 0
	assert q.last_include_path.len == 0

	if _ := q.then_include('child') {
		assert false, 'the call must fail'
	} else {
		assert err.msg() == 'then_include: call `include` before `then_include`'
	}
	if _ := q.include('') {
		assert false, 'the call must fail'
	} else {
		assert err.msg() == 'include: expected a direct relationship name'
	}
	if _ := q.include('a.b') {
		assert false, 'the call must fail'
	} else {
		assert err.msg() == 'include: expected a direct relationship name'
	}
	if _ := q.include('missing') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('does not exist on `qbparent`')
	}
	if _ := q.include('name') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('is not a `@[fkey]` relationship')
	}
	q.include('children')!
	assert q.include_paths[0] == ['children']
}

fn test_repeated_limit_and_offset_replace_bindings() ! {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.limit(10)!.limit(5)!
	assert q.data.data == [Primitive(5)]
	assert q.data.types == [type_idx['int']]
	q.offset(20)!.offset(3)!.limit(4)!
	assert q.data.data == [Primitive(4), Primitive(3)]
	assert q.data.types == [type_idx['int'], type_idx['int']]
}

fn test_limit_offset_select_order_and_distinct() {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.limit(2)!
	assert q.config.has_limit
	assert q.data.data == [Primitive(2)]
	if _ := q.limit(0) {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('positive integer')
	}
	q.offset(0)!
	assert q.config.has_offset
	if _ := q.offset(-1) {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('integer > 0')
	}
	q.select('id')!
	assert q.config.fields == ['id']
	if _ := q.select('missing') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains("has no field's name: `missing`")
	}
	q.order(.desc, 'id')!
	assert q.config.has_order
	assert q.config.order == 'id'
	assert q.config.order_type == .desc
	if _ := q.order(.asc, 'missing') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains("has no field's name")
	}
	q.distinct()!
	assert q.config.has_distinct
}

fn test_set_validation_and_data() {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.set('parent_name = ?', 'x')!
	assert q.data.fields == ['parent_name']
	assert q.data.data == [Primitive('x')]
	if _ := q.set('') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('empty `set`')
	}
	if _ := q.set('parent_name = ?') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('requires `1` params but got `0`')
	}
	if _ := q.set('parent_name = 1') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('syntax error')
	}
	if _ := q.set('parent_name') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('syntax error')
	}
	if _ := q.set('missing = ?', 1) {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains("has no field's name")
	}
}

fn test_where_and_or_where_accumulate() {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.where('id = ?', 1)!
	assert q.where.fields == ['id']
	assert q.config.has_where
	q.or_where('id = ?', 2)!
	assert q.where.fields == ['id', 'id']
	assert q.where.is_and == [false]
	if _ := q.where('missing = ?', 1) {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains("has no field's name")
	}
}

fn test_where_rejects_incomplete_expressions() ! {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.where('id = ?', 1)!
	for condition in ['id', 'id =', '()', '(id =)', 'id = AND id IS NULL'] {
		if _ := q.where(condition) {
			assert false, 'accepted ${condition}'
		}
	}
	for condition in ['id = ? AND', 'id = ? OR id', '(id = ? AND)', 'id IS NULL ?'] {
		if _ := q.or_where(condition, 2) {
			assert false, 'accepted ${condition}'
		}
	}
	assert q.where.fields == ['id']
	assert q.where.data == [Primitive(1)]
	assert q.where.is_and.len == 0
	q.or_where('(id IS NULL OR id IS NOT NULL) ')!
	assert q.where.is_and == [false, false]
}

fn test_where_rejects_missing_closing_parenthesis() ! {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	if _ := q.where('id = ? AND ((id = ? OR id = ?)', 1, 2, 3) {
		assert false, 'accepted an unclosed group'
	} else {
		assert err.msg().contains('missing `)`')
	}
	assert !q.config.has_where
	assert q.where.fields.len == 0
	assert q.where.parentheses.len == 0
	q.where('((id = ? OR id = ?))', 1, 2)!
	assert q.where.parentheses == [[0, 1], [0, 1]]
}

fn test_reset_clears_state_but_keeps_table() {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.where('id = ?', 1)!
	q.set('parent_name = ?', 'x')!
	q.limit(1)!
	q.include('child')!
	q.reset()
	assert q.config.table.name == 'qbparent'
	assert q.where.fields.len == 0
	assert q.data.fields.len == 0
	assert !q.config.has_limit
	assert q.include_paths.len == 0
}

struct QbSmallNumbers {
	id       int @[primary]
	small    i16
	quantity u8
	amount   f32
}

fn test_sum_widens_small_fields_only_for_the_aggregate() ! {
	mut conn := &QbFakeConn{}
	q := new_query[QbSmallNumbers](conn)
	for field in ['small', 'quantity'] {
		cfg := q.build_aggregate_config(.sum, field)!
		assert cfg.types == [type_idx['i64']]
	}
	total := q.build_aggregate_config(.sum, 'amount')!
	assert total.types == [type_idx['f64']]
	minimum := q.build_aggregate_config(.min, 'small')!
	assert minimum.types == [type_idx['i16']]
	maximum := q.build_aggregate_config(.max, 'quantity')!
	assert maximum.types == [type_idx['u8']]
}

fn test_aggregate_config_and_aggregate_values() {
	mut conn := &QbFakeConn{}
	q := new_query[QbParent](conn)
	q.order(.asc, 'id')!.limit(1)!.offset(2)!
	count := q.build_aggregate_config(.count, '')!
	assert !count.has_order && !count.has_limit && !count.has_offset
	assert count.aggregate_kind == .count
	assert count.types == [type_idx['int']]
	assert count.fields.len == 0

	sum := q.build_aggregate_config(.sum, 'id')!
	assert sum.aggregate_field == 'id'
	assert sum.fields == ['id']
	assert sum.types == [type_idx['int']]

	avg := q.build_aggregate_config(.avg, 'id')!
	assert avg.types == [type_idx['f64']]

	if _ := q.build_aggregate_config(.sum, 'parent_name') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('`sum` requires a numeric field')
	}
	if _ := q.build_aggregate_config(.avg, 'parent_name') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('`avg` requires a numeric field')
	}
	if _ := q.build_aggregate_config(.min, 'missing') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains("has no field's name")
	}
	if _ := q.build_aggregate_config(.min, 'children') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('`min` requires a numeric, string, or time.Time field')
	}
	if _ := q.build_aggregate_config(.max, 'children') {
		assert false, 'the call must fail'
	} else {
		assert err.msg().contains('`max` requires a numeric, string, or time.Time field')
	}

	assert AggregateValue{
		has_value: true
		value:     Primitive(4)
	}.as_int() == ?int(4)
	assert AggregateValue{
		has_value: true
		value:     Primitive(f32(2.5))
	}.as_int() == ?int(2)
	assert AggregateValue{
		has_value: true
		value:     Primitive(i64(4))
	}.as_f64() == ?f64(4.0)
	assert AggregateValue{}.as_int() == none
	assert AggregateValue{
		has_value: true
		value:     Primitive('x')
	}.as_int() == none
	assert AggregateValue{
		has_value: true
		value:     Primitive('x')
	}.as_string() == ?string('x')
	assert AggregateValue{
		has_value: true
		value:     Primitive(1)
	}.as_string() == none
	assert AggregateValue{
		has_value: true
		value:     Primitive(time.Time{})
	}.as_time() == ?time.Time(time.Time{})
	assert AggregateValue{
		has_value: true
		value:     Primitive(1)
	}.as_time() == none
}

fn test_select_helpers() {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	assert q.v_sql_field_name('name') == 'parent_name'
	assert q.v_sql_field_name('id') == 'id'
	assert q.v_sql_field_name('unknown') == 'unknown'
	assert q.get_meta_field_by_sql_name('id') != none
	assert q.get_meta_field_by_sql_name('missing') == none

	q.v_sql_select_fields(['id'])
	assert q.config.fields == ['id']

	q.reset()
	q.v_sql_select_qualified_fields([])
	assert q.config.fields == ['id', 'parent_name', 'child', 'optional_child']
	assert q.config.select_exprs[0] == 'qbparent::v_orm_table::id'
	assert q.config.select_exprs[1] == 'qbparent::v_orm_table::parent_name'
}

fn test_where_data_helpers() {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.v_sql_where_primitive('id', .eq, Primitive(1))
	assert q.where.fields == ['id']
	assert q.where.kinds == [OperationKind.eq]
	assert q.config.has_where

	q.reset()
	q.v_sql_where_primitive('children', .in, Primitive([1, 2]))
	assert q.where.data[0] is []Primitive

	q.reset()
	q.v_sql_where_condition('id = ?', [Primitive(1)])
	assert q.where.fields == ['id']
	q.v_sql_where_condition('missing = ?', [Primitive(1)])
	assert q.builder_error.contains("has no field's name")
	assert q.where.fields == ['id']

	q.reset()
	q.v_sql_qualified_where_condition('id = ?', [Primitive(1)])
	assert q.where.fields == ['qbparent::v_orm_table::id']

	q.reset()
	q.v_sql_where_query_data(QueryData{
		fields: ['id']
		data:   [Primitive(1)]
		kinds:  [.eq]
	})
	assert q.where.fields == ['id']

	q.reset()
	q.v_sql_qualified_where_query_data(QueryData{
		fields: ['id']
		data:   [Primitive(1)]
		kinds:  [.eq]
	})
	assert q.where.fields == ['qbparent::v_orm_table::id']

	q.reset()
	q.v_sql_where_mapped_query_data(QueryData{})
	assert q.builder_error.len == 0
	q.data.fields = ['x']
	q.v_sql_where_mapped_query_data(QueryData{})
	assert q.builder_error.contains('requires a WHERE clause')
}

fn test_set_data_helpers() {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.v_sql_set_query_data(QueryData{})
	assert q.builder_error.contains('requires at least one assignment')

	q.reset()
	q.v_sql_set_query_data(QueryData{
		fields: ['name']
		data:   [Primitive('x')]
	})
	assert q.data.fields == ['parent_name']
	assert q.data.data == [Primitive('x')]

	q.reset()
	q.v_sql_set_primitive('id', Primitive(3))
	assert q.data.fields == ['id']
	assert q.data.types == [type_idx['int']]

	mapped := q.v_sql_mapped_query_data(QueryData{
		fields: ['name']
	})
	assert mapped.fields == ['parent_name']
}

fn test_order_join_and_table_helpers() {
	mut conn := &QbFakeConn{}
	mut q := new_query[QbParent](conn)
	q.v_sql_order('id', true)
	assert q.config.order == 'id'
	assert q.config.order_type == .desc
	q.v_sql_qualified_order('id', false)
	assert q.config.order == 'qbparent::v_orm_table::id'
	assert q.config.order_type == .asc

	q.v_sql_join(.left, new_table('pets', []), 'id', 'owner_id')
	assert q.config.joins[0].kind == .left
	assert q.config.joins[0].on_left_table == 'qbparent'
	assert q.config.joins[0].on_left_col == 'id'
	assert q.config.joins[0].on_right_col == 'owner_id'

	q.v_sql_join_from(.inner, new_table('left_t', []), new_table('right_t', []), 'id',
		'left_id')
	assert q.config.joins[1].on_left_table == 'left_t'
	assert q.config.joins[1].on_left_col == 'id'
	assert q.config.joins[1].on_right_col == 'left_id'

	q.v_sql_table_attrs([
		VAttribute{
			name:    'table'
			has_arg: true
			arg:     'renamed_t'
			kind:    .string
		},
	])
	assert q.config.table.name == 'renamed_t'
	assert q.config.table.attrs.len == 1

	q.v_sql_distinct()
	assert q.config.has_distinct
	q.v_sql_limit(4)
	assert q.config.has_limit
	q.v_sql_limit(-1)
	assert q.builder_error.contains('non-negative integer')
	q.v_sql_offset(4)
	assert q.config.has_offset
	q.v_sql_offset(-1)
	assert q.builder_error.contains('non-negative integer')
	q.v_sql_error('explicit error')
	assert q.builder_error == 'explicit error'
}

struct FillEmbedded {
	flag  bool
	ratio ?f64
}

enum FillStatus {
	one
	two
}

struct FillModel {
	FillEmbedded
	small        i8
	medium       i16
	plain        int
	wide         i64
	tiny         u8
	short        u16
	word         u32
	huge         u64
	real         f32
	double       f64
	text         string
	truth        bool
	when         time.Time
	opt_int      ?int
	opt_text     ?string
	opt_time     ?time.Time
	status       FillStatus
	tags         []string
	serial_field int @[serial]
}

fn test_fill_data_with_struct_converts_scalars() {
	model := FillModel{
		FillEmbedded: FillEmbedded{
			flag:  true
			ratio: ?f64(1.5)
		}
		small:        i8(-3)
		medium:       i16(-4)
		plain:        5
		wide:         i64(6)
		tiny:         u8(7)
		short:        u16(8)
		word:         u32(9)
		huge:         u64(10)
		real:         f32(1.5)
		double:       f64(2.5)
		text:         'hello'
		truth:        true
		when:         time.unix(1700000000)
		opt_int:      ?int(11)
		opt_text:     ?string('optional')
		opt_time:     ?time.Time(time.unix(1700000001))
		status:       .two
		tags:         ['skipped']
	}
	meta := struct_meta[FillModel]()
	filled := fill_data_with_struct(model, meta)
	assert filled.fields.len == filled.data.len
	assert 'tags' !in filled.fields
	assert filled.auto_fields.len == 1
	assert filled.fields[filled.auto_fields[0]] == 'serial_field'
	assert 'FillEmbedded.flag' in filled.fields
	assert filled.data[filled.fields.index('FillEmbedded.flag')] == Primitive(true)
	assert filled.data[filled.fields.index('FillEmbedded.ratio')] == Primitive(f64(1.5))
	for name, expected in {
		'small':    Primitive(i8(-3))
		'medium':   Primitive(i16(-4))
		'plain':    Primitive(5)
		'wide':     Primitive(i64(6))
		'tiny':     Primitive(u8(7))
		'short':    Primitive(u16(8))
		'word':     Primitive(u32(9))
		'huge':     Primitive(u64(10))
		'real':     Primitive(f32(1.5))
		'double':   Primitive(f64(2.5))
		'text':     Primitive('hello')
		'truth':    Primitive(true)
		'when':     Primitive(time.unix(1700000000))
		'opt_int':  Primitive(11)
		'opt_text': Primitive('optional')
		'opt_time': Primitive(time.unix(1700000001))
	} {
		assert filled.data[filled.fields.index(name)] == expected, name
	}
	status_index := filled.fields.index('status')
	assert filled.data[status_index] == Primitive(i64(1))
}

fn test_fill_data_with_struct_none_options_and_string_time() {
	meta := struct_meta[FillModel]()
	mut time_as_string := meta.clone()
	for i in 0 .. time_as_string.len {
		if time_as_string[i].name == 'when' {
			time_as_string[i].typ = type_string
		}
	}
	model := FillModel{
		when: time.unix(1700000000)
	}
	filled := fill_data_with_struct(model, time_as_string)
	assert filled.data[filled.fields.index('when')] == Primitive(time.unix(1700000000).format_ss())
	assert filled.data[filled.fields.index('opt_int')] == Primitive(Null{})
	assert filled.data[filled.fields.index('opt_text')] == Primitive(Null{})
	assert filled.data[filled.fields.index('opt_time')] == Primitive(Null{})
}

struct SaveModel {
	id      int @[primary]
	name    string
	created time.Time @[immutable]
	locked  string    @[sql_insert_only]
}

struct SaveNoKey {
	name string
}

struct SaveOnlyKey {
	id int @[primary]
}

fn test_build_save_query_data_splits_update_and_where() {
	meta := struct_meta[SaveModel]()
	data, where := build_save_query_data[SaveModel](meta, 'savemodel', SaveModel{
		id:   3
		name: 'x'
	})!
	assert where.fields == ['id']
	assert where.kinds == [OperationKind.eq]
	assert data.fields == ['name']
	assert 'created' !in data.fields
	assert 'locked' !in data.fields
}

fn test_build_save_query_data_errors() {
	build_save_query_data[SaveNoKey](struct_meta[SaveNoKey](), 'nokey', SaveNoKey{}) or {
		assert err.msg().contains('needs a primary key or `id` field')
		return
	}
	assert false, 'a model without a key must fail'
}

fn test_build_save_query_data_requires_updatable_fields() {
	build_save_query_data[SaveOnlyKey](struct_meta[SaveOnlyKey](), 'onlykey', SaveOnlyKey{}) or {
		assert err.msg().contains('no updatable fields were found')
		return
	}
	assert false, 'a model with only a key must fail'
}

fn test_validate_update_fields_rejects_immutable() {
	meta := struct_meta[SaveModel]()
	validate_update_fields[SaveModel](meta, ['created']) or {
		assert err.msg() == 'ORM: cannot update insert-only field `orm.SaveModel.created` (@[immutable])'
		return
	}
	assert false, 'immutable fields must be rejected'
}

fn test_validate_update_fields_accepts_mutable() {
	meta := struct_meta[SaveModel]()
	validate_update_fields[SaveModel](meta, ['name'])!
}
