// vtest retry: 3
import db.sqlite
import orm
import time

struct Account {
	id     int @[primary; sql: serial]
	name   string
	year   int
	mod_at string
}

struct Holder {
	name string
}

fn (h Holder) upper() string {
	return h.name.to_upper()
}

fn make_holder(name string) Holder {
	return Holder{
		name: name
	}
}

fn holder_upper(h Holder) string {
	return h.upper()
}

fn load_holder(name string) ?Holder {
	if name == '' {
		return none
	}
	return make_holder(name)
}

fn find_holder(name string) !Holder {
	if name == '' {
		return error('empty holder name')
	}
	return make_holder(name)
}

fn load_name(name string) ?string {
	if name == '' {
		return none
	}
	return name
}

fn find_name(name string) !string {
	if name == '' {
		return error('empty name')
	}
	return name
}

fn day_text(days int) string {
	return time.unix(0).add_days(days).format_ss()
}

fn make_names() []string {
	return ['first', 'second']
}

type HolderNames = []string

fn (names HolderNames) clone() []Holder {
	return [make_holder(names[0])]
}

type WrappedHolderNames = HolderNames

fn make_wrapped_holder_names() WrappedHolderNames {
	return WrappedHolderNames(HolderNames(['FIRST']))
}

fn HolderNames.make() WrappedHolderNames {
	return make_wrapped_holder_names()
}

fn make_holders() []Holder {
	return [make_holder('first'), make_holder('second')]
}

fn make_holder_groups() [][]Holder {
	return [make_holders()]
}

struct HolderBox {
	holder Holder
}

fn make_holder_box() HolderBox {
	return HolderBox{ holder: make_holder('first') }
}

fn load_holders() ?[]Holder {
	return none
}

struct ValueBox[T] {
	value T
}

fn (box ValueBox[T]) get() T {
	return box.value
}

fn make_value_box() ValueBox[string] {
	return ValueBox[string]{ value: 'FIRST' }
}

fn make_years() []int {
	return [1999, 2000]
}

enum Case {
	lower
	upper
}

fn cased(name string, c Case) string {
	return if c == .upper { name.to_upper() } else { name }
}

fn test_update_set_values_with_chained_calls() {
	mut db := sqlite.connect(':memory:')!
	sql db {
		create table Account
	}!
	account := Account{
		name: 'first'
	}
	sql db {
		insert account into Account
	}!

	sql db {
		update Account set mod_at = time.now().format_ss() where id == 1
	}!
	mut rows := sql db {
		select from Account where id == 1
	}!
	assert rows[0].mod_at.len == 'YYYY-MM-DD HH:mm:ss'.len

	sql db {
		update Account set mod_at = time.unix(0).add_days(1).format_ss(), year = time.unix(0).year
		where id == 1
	}!
	rows = sql db {
		select from Account where id == 1
	}!
	assert rows[0].mod_at == time.unix(0).add_days(1).format_ss()
	assert rows[0].year == 1970

	names := ['second', 'third']
	sql db {
		update Account set name = make_holder(names[0]).upper() where id == 1
	}!
	rows = sql db {
		select from Account where id == 1
	}!
	assert rows[0].name == make_holder('second').upper()

	sql db {
		update Account set name = names[1].to_upper() where id == 1
	}!
	rows = sql db {
		select from Account where id == 1
	}!
	assert rows[0].name == 'THIRD'

	sql db {
		update Account set mod_at = (time.unix(0)).format_ss(), name = (names[0]).to_upper()
		where id == 1
	}!
	rows = sql db {
		select from Account where id == 1
	}!
	assert rows[0].mod_at == time.unix(0).format_ss()
	assert rows[0].name == 'SECOND'

	sql db {
		update Account set name = make_names()[1].to_upper(), year = -1 where id == 1
	}!
	rows = sql db {
		select from Account where id == 1
	}!
	assert rows[0].name == 'SECOND'
	assert rows[0].year == -1

	sql db {
		update Account set mod_at = time.unix(0).get_fmt_time_str(.hhmm24), name = cased((make_names())[0], .upper)
		where id == 1
	}!
	rows = sql db {
		select from Account where id == 1
	}!
	assert rows[0].mod_at == '00:00'
	assert rows[0].name == 'FIRST'

	sql db {
		update Account set year = 1 + make_years()[1] - -1 where id == 1
	}!
	rows = sql db {
		select from Account where id == 1
	}!
	assert rows[0].year == 2002

	sql db {
		update Account set name = (load_holder('') or { make_holder('fourth') }).upper() where id == 1
	}!
	rows = sql db {
		select from Account where id == 1
	}!
	assert rows[0].name == 'FOURTH'
}

fn test_where_values_with_chained_calls() {
	mut db := sqlite.connect(':memory:')!
	sql db {
		create table Account
	}!
	first := Account{
		name:   'FIRST'
		mod_at: time.unix(0).format_ss()
	}
	second := Account{
		name:   'second'
		mod_at: time.unix(0).add_days(1).format_ss()
	}
	sql db {
		insert first into Account
		insert second into Account
	}!

	by_time := sql db {
		select from Account where mod_at == time.unix(0).format_ss()
	}!
	assert by_time.len == 1
	assert by_time[0].name == 'FIRST'

	by_call := sql db {
		select from Account where name == make_holder('first').upper()
	}!
	assert by_call.len == 1
	assert by_call[0].mod_at == first.mod_at

	by_args := sql db {
		select from Account where mod_at == day_text(1)
	}!
	assert by_args.len == 1
	assert by_args[0].name == 'second'

	by_nested_call := sql db {
		select from Account where name == holder_upper(make_holder('first'))
	}!
	assert by_nested_call.len == 1
	assert by_nested_call[0].mod_at == first.mod_at

	by_wrapped_receiver := sql db {
		select from Account where mod_at == (time.unix(0)).add_days(1).format_ss()
	}!
	assert by_wrapped_receiver.len == 1
	assert by_wrapped_receiver[0].name == 'second'

	by_indexed_call := sql db {
		select from Account where name == make_names()[1]
	}!
	assert by_indexed_call.len == 1
	assert by_indexed_call[0].mod_at == second.mod_at

	by_generic_method := sql db {
		select from Account where name == make_names().last()
	}!
	assert by_generic_method.len == 1
	assert by_generic_method[0].mod_at == second.mod_at

	by_collection_method := sql db {
		select from Account where name == make_names().reverse()[0] && name == make_names().clone()[1]
	}!
	assert by_collection_method.len == 1
	assert by_collection_method[0].mod_at == second.mod_at

	by_inherited_alias_method := sql db {
		select from Account where name == make_wrapped_holder_names().clone()[0].name
	}!
	assert by_inherited_alias_method.len == 1
	assert by_inherited_alias_method[0].mod_at == first.mod_at

	wrapped_names := make_wrapped_holder_names()
	by_local_inherited_alias_method := sql db {
		select from Account where name == wrapped_names.clone()[0].name
	}!
	assert by_local_inherited_alias_method.len == 1
	assert by_local_inherited_alias_method[0].mod_at == first.mod_at

	by_grouped_inherited_alias_method := sql db {
		select from Account where name == (wrapped_names).clone()[0].name
	}!
	assert by_grouped_inherited_alias_method.len == 1
	assert by_grouped_inherited_alias_method[0].mod_at == first.mod_at

	declared_names := HolderNames(['FIRST'])
	by_declared_alias_method := sql db {
		select from Account where name == declared_names.clone()[0].name
	}!
	assert by_declared_alias_method.len == 1
	assert by_declared_alias_method[0].mod_at == first.mod_at

	by_static_alias_call := sql db {
		select from Account where name == HolderNames.make().clone()[0].name
	}!
	assert by_static_alias_call.len == 1
	assert by_static_alias_call[0].mod_at == first.mod_at

	by_grouped_option := sql db {
		select from Account where name == (load_name('FIRST')) or { 'missing' }
	}!
	assert by_grouped_option.len == 1
	assert by_grouped_option[0].mod_at == first.mod_at

	by_grouped_result := sql db {
		select from Account where name == (find_name('')) or { 'second' }
	}!
	assert by_grouped_result.len == 1
	assert by_grouped_result[0].mod_at == second.mod_at

	by_signed_arg := sql db {
		select from Account where mod_at > day_text(-1) && mod_at < day_text(1)
	}!
	assert by_signed_arg.len == 1
	assert by_signed_arg[0].name == 'FIRST'

	by_wrapped_call_receiver := sql db {
		select from Account where name == (make_holder('first')).upper()
	}!
	assert by_wrapped_call_receiver.len == 1
	assert by_wrapped_call_receiver[0].mod_at == first.mod_at

	by_wrapped_index_base := sql db {
		select from Account where name == (make_names())[1] && mod_at > day_text(0).all_before(' ')
	}!
	assert by_wrapped_index_base.len == 1
	assert by_wrapped_index_base[0].mod_at == second.mod_at

	fallback := make_holder('second')
	by_option_receiver := sql db {
		select from Account where name == (load_holder('first') or { fallback }).upper()
	}!
	assert by_option_receiver.len == 1
	assert by_option_receiver[0].mod_at == first.mod_at

	by_result_fallback := sql db {
		select from Account where name == (find_holder('') or { make_holder('first') }).upper()
	}!
	assert by_result_fallback.len == 1
	assert by_result_fallback[0].mod_at == first.mod_at

	by_indexed_holder_field := sql db {
		select from Account where name == make_holders()[0].name.to_upper()
	}!
	assert by_indexed_holder_field.len == 1
	assert by_indexed_holder_field[0].mod_at == first.mod_at

	by_nested_indexed_holder := sql db {
		select from Account where name == make_holder_groups()[0][0].upper()
	}!
	assert by_nested_indexed_holder.len == 1
	assert by_nested_indexed_holder[0].mod_at == first.mod_at

	by_nonprimitive_field_receiver := sql db {
		select from Account where name == make_holder_box().holder.upper()
	}!
	assert by_nonprimitive_field_receiver.len == 1
	assert by_nonprimitive_field_receiver[0].mod_at == first.mod_at

	fallback_holders := make_holders()
	by_option_indexed_holder := sql db {
		select from Account where name == (load_holders() or { fallback_holders })[0].upper()
	}!
	assert by_option_indexed_holder.len == 1
	assert by_option_indexed_holder[0].mod_at == first.mod_at

	by_generic_receiver := sql db {
		select from Account where name == make_value_box().get()
	}!
	assert by_generic_receiver.len == 1
	assert by_generic_receiver[0].mod_at == first.mod_at
}

struct IncludeQueryLog {
mut:
	tables     []string
	fail_table string
}

// Embed the real adapter so counting does not replace query execution with a stub.
struct IncludeCountingConnection {
	sqlite.DB
mut:
	log &IncludeQueryLog
}

fn (mut db IncludeCountingConnection) record_select(config orm.SelectConfig) ! {
	db.log.tables << config.table.name
	if config.table.name == db.log.fail_table {
		return error('include test: database unavailable')
	}
}

fn (mut db IncludeCountingConnection) select_plan(config orm.SelectConfig, plan &orm.SqlQuery) ![][]orm.Primitive {
	db.record_select(config)!
	return db.DB.select_plan(config, plan)
}

fn (mut db IncludeCountingConnection) select(config orm.SelectConfig, data orm.QueryData, where orm.QueryData) ![][]orm.Primitive {
	db.record_select(config)!
	return db.DB.select(config, data, where)
}

@[table: 'orm_include_optional_singular_roots']
struct IncludeOptionalSingularRoot {
	id    int @[primary; sql: serial]
	name  string
	child ?IncludeSingularChild @[sql: 'child_id']
}

// Both APIs use the declared relationship lookup column.
@[table: 'orm_include_singular_roots']
struct IncludeFunctionSingularRoot {
	id    int @[primary; sql: serial]
	name  string
	child IncludeSingularChild @[sql: 'child_id']
}

@[table: 'orm_include_optional_singular_roots']
struct IncludeOptionalSqlRoot {
	id    int @[primary; sql: serial]
	name  string
	child ?IncludeSingularChild @[sql: 'child_id']
}

fn test_include_singular_and_optional_relationships_are_explicit() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	db.exec('create table orm_include_singular_roots (id integer primary key, name text, child_id integer)')!
	db.exec('create table orm_include_optional_singular_roots (id integer primary key, name text, child_id integer)')!
	mut children := orm.new_query[IncludeSingularChild](db)
	mut grandkids := orm.new_query[IncludeSingularGrandkid](db)
	children.create()!
	grandkids.create()!
	children.insert(IncludeSingularChild{ name: 'child' })!
	grandkids.insert(IncludeSingularGrandkid{ child_id: 1, name: 'grandkid' })!
	db.exec("insert into orm_include_singular_roots values (1, 'root', 1)")!
	db.exec("insert into orm_include_optional_singular_roots values (1, 'present', 1), (2, 'absent', null)")!
	mut log := &IncludeQueryLog{}
	mut counted := IncludeCountingConnection{
		DB:  db
		log: log
	}
	mut roots := orm.new_query[IncludeFunctionSingularRoot](counted)
	assert roots.query()![0].child.id == 0
	assert log.tables == ['orm_include_singular_roots']
	loaded := roots.include('child')!.query()!
	assert loaded[0].child.name == 'child'
	assert loaded[0].child.grandkids.len == 0
	nested := roots.select('name')!.include('child')!.then_include('grandkids')!.query()!
	assert nested[0].id == 0
	assert nested[0].child.grandkids[0].name == 'grandkid'
	mut optional := orm.new_query[IncludeOptionalSingularRoot](counted)
	unloaded := optional.query()!
	assert unloaded[0].child == none
	rows := optional.include('child')!.then_include('grandkids')!.order(.asc, 'id')!.query()!
	child := rows[0].child or { panic('missing child') }
	assert child.grandkids.len == 1
	assert rows[1].child == none
	implicit := sql db {
		select from IncludeOptionalSqlRoot order by id
	}!
	implicit_child := implicit[0].child or { panic('missing implicit child') }
	assert implicit_child.grandkids.len == 1
	log.fail_table = 'orm_include_singular_children'
	if _ := optional.include('child')!.query() {
		assert false
	} else {
		assert err.msg() == 'include test: database unavailable'
	}
}

fn test_implicit_optional_relation_distinguishes_missing_row_from_missing_column() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	db.exec('create table orm_include_optional_singular_roots (id integer primary key, name text, child_id integer)')!
	db.exec("insert into orm_include_optional_singular_roots values (1, 'root', 1)")!
	db.exec('create table orm_include_singular_children (id integer primary key, name text)')!
	rows := sql db {
		select from IncludeOptionalSqlRoot
	}!
	assert rows.len == 1
	assert rows[0].child == none

	db.exec('alter table orm_include_singular_children drop column name')!
	_ := sql db {
		select from IncludeOptionalSqlRoot
	} or {
		assert err.msg().contains('no such column: name')
		return
	}
	assert false, 'expected the dropped child column to fail the parent query'
}

fn test_include_counts_queries_and_deduplicates_paths() {
	mut db := new_include_database()!
	defer { db.close() or {} }
	mut log := &IncludeQueryLog{}
	mut counted := IncludeCountingConnection{
		DB:  db
		log: log
	}
	mut parents := orm.new_query[IncludeParent](counted)
	parents.insert(IncludeParent{ name: 'childless' })!
	assert parents.query()!.len == 2
	assert log.tables == ['orm_include_parents']
	log.tables.clear()
	rows := parents.include('children')!.include('children')!.order(.asc, 'id')!.query()!
	assert rows.len == 2
	assert rows[0].children.len == 1
	assert rows[1].children.len == 0
	assert log.tables == ['orm_include_parents', 'orm_include_children']
	log.tables.clear()
	assert parents.include('children')!.count()! == 2
	assert log.tables == ['orm_include_parents']
	log.tables.clear()
	assert parents.select('name')!.distinct()!.include('children')!.count()! == 2
	assert log.tables == ['orm_include_parents']
}

fn test_explicit_include_does_not_hide_a_missing_table() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut parents := orm.new_query[IncludeParent](db)
	parents.create()!
	parents.insert(IncludeParent{ name: 'parent' })!
	if _ := parents.include('children')!.query() {
		assert false
	} else {
		assert err.msg().contains('no such table')
	}
}

fn test_include_resolves_aliased_foreign_keys() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut parents := orm.new_query[IncludeAliasedFkeyParent](db)
	mut children := orm.new_query[IncludeAliasedFkeyChild](db)
	mut grandkids := orm.new_query[IncludeAliasedFkeyGrandkid](db)
	parents.create()!
	children.create()!
	grandkids.create()!
	parents.insert(IncludeAliasedFkeyParent{ name: 'parent' })!
	children.insert(IncludeAliasedFkeyChild{ parent_id: 1, name: 'child' })!
	grandkids.insert(IncludeAliasedFkeyGrandkid{ child_id: 1, name: 'grandkid' })!
	rows := parents.include('children')!.then_include('grandkids')!.query()!
	assert rows[0].children[0].name == 'child'
	assert rows[0].children[0].grandkids[0].name == 'grandkid'
}

fn test_include_failed_path_preserves_cursor_and_query_clears_it() {
	mut db := new_include_database()!
	defer { db.close() or {} }
	mut parents := orm.new_query[IncludeParent](db)
	parents.include('children')!
	if _ := parents.then_include('missing') {
		assert false
	}
	if _ := parents.include('missing') {
		assert false
	}
	rows := parents.then_include('grandkids')!.query()!
	assert rows[0].children[0].grandkids.len == 2
	if _ := parents.then_include('grandkids') {
		assert false
	}
	assert parents.query()![0].children.len == 0
	parents.include('children')!.reset()
	if _ := parents.then_include('grandkids') {
		assert false
	}
}

fn test_include_propagates_query_errors_and_resets() {
	mut db := new_include_database()!
	defer { db.close() or {} }
	mut log := &IncludeQueryLog{
		fail_table: 'orm_include_children'
	}
	mut counted := IncludeCountingConnection{
		DB:  db
		log: log
	}
	mut parents := orm.new_query[IncludeParent](counted)
	if _ := parents.include('children')!.query() {
		assert false
	} else {
		assert err.msg() == 'include test: database unavailable'
	}
	if _ := parents.then_include('grandkids') {
		assert false
	}
	log.tables.clear()
	assert parents.query()![0].children.len == 0
	assert log.tables == ['orm_include_parents']
}

fn test_include_three_levels_and_unselected_primary_key() {
	mut db := new_include_database()!
	defer { db.close() or {} }
	mut parents := orm.new_query[IncludeParent](db)
	rows := parents.select('name')!.include('children')!.then_include('grandkids')!
		.then_include('toys')!.query()!
	assert rows[0].id == 0
	assert rows[0].children[0].grandkids[0].toys[0].name == 'toy'
	if _ := parents.select('name')!.distinct()!.include('children')!.query() {
		assert false
	} else {
		assert err.msg().contains('requires selecting the relationship key')
	}
	assert parents.query()![0].children.len == 0
}

@[table: 'orm_include_optional_parents']
struct IncludeOptionalParent {
	id       int @[primary; sql: serial]
	name     string
	children ?[]IncludeOptionalChild @[fkey: 'parent_id']
}

@[table: 'orm_include_optional_children']
struct IncludeOptionalChild {
	id        int @[primary; sql: serial]
	parent_id int
	name      string
}

fn test_include_optional_collection() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut parents := orm.new_query[IncludeOptionalParent](db)
	mut children := orm.new_query[IncludeOptionalChild](db)
	parents.create()!
	children.create()!
	parents.insert(IncludeOptionalParent{ name: 'parent' })!
	children.insert(IncludeOptionalChild{ parent_id: 1, name: 'child' })!
	assert parents.query()![0].children == none
	rows := parents.include('children')!.query()!
	loaded := rows[0].children or { panic('missing included collection') }
	assert loaded.len == 1
	assert loaded[0].name == 'child'
}

@[table: 'orm_include_parents']
struct IncludeParent {
	id       int @[primary; sql: serial]
	name     string
	children []IncludeChild @[fkey: 'parent_id']
	pets     []IncludePet   @[fkey: 'parent_id']
}

@[table: 'orm_include_children']
struct IncludeChild {
	id         int @[primary; sql: serial]
	parent_id  int
	name       string
	active     bool
	grandkids  []IncludeGrandkid  @[fkey: 'child_id']
	grandkids2 []IncludeGrandkid2 @[fkey: 'child_id']
}

@[table: 'orm_include_grandkids']
struct IncludeGrandkid {
	id       int @[primary; sql: serial]
	child_id int
	name     string
	nickname ?string
	toys     []IncludeToy @[fkey: 'grandkid_id']
}

@[table: 'orm_include_grandkids2']
struct IncludeGrandkid2 {
	id       int @[primary; sql: serial]
	child_id int
	name     string
}

@[table: 'orm_include_toys']
struct IncludeToy {
	id          int @[primary; sql: serial]
	grandkid_id int
	name        string
}

@[table: 'orm_include_pets']
struct IncludePet {
	id        int @[primary; sql: serial]
	parent_id int
	name      string
}

@[table: 'orm_include_singular_children']
struct IncludeSingularChild {
	id        int @[primary; sql: serial]
	name      string
	grandkids []IncludeSingularGrandkid @[fkey: 'child_id']
}

@[table: 'orm_include_singular_grandkids']
struct IncludeSingularGrandkid {
	id       int @[primary; sql: serial]
	child_id int
	name     string
}

@[table: 'orm_include_aliased_fkey_parents']
struct IncludeAliasedFkeyParent {
	id       int @[primary; sql: serial]
	name     string
	children []IncludeAliasedFkeyChild @[fkey: 'parent_id']
}

@[table: 'orm_include_aliased_fkey_children']
struct IncludeAliasedFkeyChild {
	id        int                          @[primary; sql: serial]
	parent_id int                          @[sql: 'owner_id']
	name      string                       @[sql: 'display_name']
	grandkids []IncludeAliasedFkeyGrandkid @[fkey: 'child_id']
}

@[table: 'orm_include_aliased_fkey_grandkids']
struct IncludeAliasedFkeyGrandkid {
	id       int    @[primary; sql: serial]
	child_id int    @[sql: 'owner_child_id']
	name     string @[sql: 'display_name']
}

fn test_include_batches_every_level() {
	mut db := new_include_database()!
	defer { db.close() or {} }
	mut log := &IncludeQueryLog{}
	mut counted := IncludeCountingConnection{
		DB:  db
		log: log
	}
	mut parents := orm.new_query[IncludeParent](counted)
	mut children := orm.new_query[IncludeChild](db)
	mut grandkids := orm.new_query[IncludeGrandkid](db)
	mut toys := orm.new_query[IncludeToy](db)
	parents.insert(IncludeParent{ name: 'second parent' })!
	second_parent_id := parents.last_id()
	children.insert(IncludeChild{
		parent_id: second_parent_id
		name:      'second child'
	})!
	second_child_id := children.last_id()
	grandkids.insert(IncludeGrandkid{
		child_id: second_child_id
		name:     'second grandkid'
	})!
	second_grandkid_id := grandkids.last_id()
	toys.insert(IncludeToy{
		grandkid_id: second_grandkid_id
		name:        'second toy'
	})!
	log.tables.clear()
	rows := parents.include('children')!.then_include('grandkids')!.then_include('toys')!.order(.asc,
		'id')!.query()!
	assert rows.len == 2
	assert rows[0].children.len == 1
	assert rows[1].children.len == 1
	assert rows[1].children[0].grandkids[0].toys[0].name == 'second toy'
	// One query per table and level, however many parent rows exist.
	assert log.tables == ['orm_include_parents', 'orm_include_children', 'orm_include_grandkids',
		'orm_include_toys']
}

fn test_include_splits_large_key_sets_into_batches() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut log := &IncludeQueryLog{}
	mut counted := IncludeCountingConnection{
		DB:  db
		log: log
	}
	mut parents := orm.new_query[IncludeParent](counted)
	mut children := orm.new_query[IncludeChild](db)
	parents.create()!
	children.create()!
	total := 501
	for i in 0 .. total {
		parents.insert(IncludeParent{ name: 'parent ${i}' })!
		children.insert(IncludeChild{
			parent_id: i + 1
			name:      'child ${i}'
		})!
	}
	log.tables.clear()
	rows := parents.include('children')!.order(.asc, 'id')!.query()!
	assert rows.len == total
	assert rows[0].children.len == 1
	assert rows[total - 1].children[0].name == 'child ${total - 1}'
	// 501 keys exceed the 500-key batch, so children load in two queries.
	assert log.tables == ['orm_include_parents', 'orm_include_children', 'orm_include_children']
}

fn test_include_with_no_rows_skips_relation_queries() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut log := &IncludeQueryLog{}
	mut counted := IncludeCountingConnection{
		DB:  db
		log: log
	}
	mut parents := orm.new_query[IncludeParent](counted)
	parents.create()!
	log.tables.clear()
	rows := parents.include('children')!.query()!
	assert rows.len == 0
	assert log.tables == ['orm_include_parents']
}

fn new_include_database() !sqlite.DB {
	mut db := sqlite.connect(':memory:')!
	mut parents := orm.new_query[IncludeParent](db)
	mut children := orm.new_query[IncludeChild](db)
	mut grandkids := orm.new_query[IncludeGrandkid](db)
	mut grandkids2 := orm.new_query[IncludeGrandkid2](db)
	mut toys := orm.new_query[IncludeToy](db)
	mut pets := orm.new_query[IncludePet](db)
	parents.create()!
	children.create()!
	grandkids.create()!
	grandkids2.create()!
	toys.create()!
	pets.create()!
	parents.insert(IncludeParent{
		name: 'parent'
	})!
	parent_id := parents.last_id()
	children.insert(IncludeChild{
		parent_id: parent_id
		name:      'child'
		active:    true
	})!
	child_id := children.last_id()
	grandkids.insert(IncludeGrandkid{
		child_id: child_id
		name:     'grandkid'
	})!
	grandkid_id := grandkids.last_id()
	grandkids.insert(IncludeGrandkid{
		child_id: child_id
		name:     'excluded grandkid'
	})!
	grandkids2.insert(IncludeGrandkid2{
		child_id: child_id
		name:     'grandkid2'
	})!
	toys.insert(IncludeToy{
		grandkid_id: grandkid_id
		name:        'toy'
	})!
	return db
}

@[table: 'orm_include_required_owners']
struct IncludeRequiredOwner {
	id    int                  @[primary; sql: serial]
	name  string               @[required]
	pets  []IncludeRequiredPet @[fkey: 'owner_id']
	badge IncludeRequiredBadge
}

@[table: 'orm_include_required_pets']
struct IncludeRequiredPet {
	id       int @[primary; sql: serial]
	owner_id int
	name     string @[required]
}

@[table: 'orm_include_required_badges']
struct IncludeRequiredBadge {
	id    int    @[primary; sql: serial]
	label string @[required]
}

fn test_include_loads_relation_targets_with_required_fields() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	mut owners := orm.new_query[IncludeRequiredOwner](db)
	owners.create()!
	orm.new_query[IncludeRequiredPet](db).create()!
	orm.new_query[IncludeRequiredBadge](db).create()!
	owners.insert(IncludeRequiredOwner{
		name:  'ann'
		pets:  [IncludeRequiredPet{
			name: 'rex'
		}, IncludeRequiredPet{
			name: 'tom'
		}]
		badge: IncludeRequiredBadge{
			label: 'gold'
		}
	})!
	rows := owners.include('pets')!.include('badge')!.query()!
	assert rows.len == 1
	assert rows[0].name == 'ann'
	assert rows[0].pets.map(it.name) == ['rex', 'tom']
	assert rows[0].badge.label == 'gold'
	implicit := sql db {
		select from IncludeRequiredOwner
	}!
	assert implicit.len == 1
	assert implicit[0].pets.len == 2
	assert implicit[0].badge.label == 'gold'
}
