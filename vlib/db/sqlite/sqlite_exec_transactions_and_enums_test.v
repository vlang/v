// vtest build: present_sqlite3?
import db.sqlite
import orm
import os

const constraint_code = int(sqlite.Result.constraint)
const busy_code = int(sqlite.Result.busy)

fn test_exec_reports_step_errors() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('CREATE TABLE t (x INTEGER UNIQUE)')!
	db.exec('INSERT INTO t VALUES (1)')!
	if _ := db.exec('INSERT INTO t VALUES (1)') {
		assert false, 'exec should report the constraint violation'
	} else {
		assert err.code() == constraint_code
		assert err.msg().contains('UNIQUE constraint failed')
	}
	if _ := db.exec_map('INSERT INTO t VALUES (1)') {
		assert false, 'exec_map should report the constraint violation'
	} else {
		assert err.code() == constraint_code
	}
	if _ := db.exec_one('INSERT INTO t VALUES (1)') {
		assert false, 'exec_one should report the constraint violation'
	} else {
		assert err.code() == constraint_code
	}
	// a statement that completes without rows is still a success
	assert db.exec('INSERT INTO t VALUES (2)')!.len == 0
	assert db.q_int('SELECT COUNT(*) FROM t')! == 2
}

fn test_exec_accepts_queries_without_a_statement() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	for query in ['', '   ', '-- only a comment', ';'] {
		assert db.exec(query)!.len == 0
		assert db.exec_map(query)!.len == 0
	}
}

fn test_transaction_helpers_report_busy_and_commit_errors() {
	path := os.join_path(os.vtmp_dir(), 'sqlite_exec_step_error_${os.getpid()}.db')
	defer {
		os.rm(path) or {}
	}
	mut a := sqlite.connect(path)!
	defer {
		a.close() or {}
	}
	a.exec('CREATE TABLE t (x INTEGER)')!
	mut b := sqlite.connect(path)!
	defer {
		b.close() or {}
	}
	b.busy_timeout(0)
	a.exec('BEGIN IMMEDIATE')!
	if _ := b.exec('BEGIN IMMEDIATE') {
		assert false, 'BEGIN IMMEDIATE should fail while another connection holds the write lock'
	} else {
		assert err.code() == busy_code
	}
	if _ := b.exec('INSERT INTO t VALUES (1)') {
		assert false, 'INSERT should fail while another connection holds the write lock'
	} else {
		assert err.code() == busy_code
	}
	if _ := b.commit() {
		assert false, 'COMMIT should fail without an active transaction'
	} else {
		assert err.msg().contains('no transaction is active')
	}
	a.commit()!
	assert a.q_int('SELECT COUNT(*) FROM t')! == 0
}

@[table: 'items']
struct Item {
	id   int @[primary; sql: serial]
	name string
}

fn test_orm_select_reports_busy() {
	path := os.join_path(os.vtmp_dir(), 'sqlite_orm_select_busy_${os.getpid()}.db')
	defer {
		os.rm(path) or {}
	}
	mut a := sqlite.connect(path)!
	defer {
		a.close() or {}
	}
	sql a {
		create table Item
	}!
	item := Item{
		name: 'x'
	}
	sql a {
		insert item into Item
	}!
	mut b := sqlite.connect(path)!
	defer {
		b.close() or {}
	}
	b.busy_timeout(0)
	// load the schema on `b` first, so that only the step (not the prepare) meets the lock
	b.exec('SELECT count(*) FROM items')!
	a.exec('BEGIN EXCLUSIVE')!
	mut select_err_code := 0
	rows := sql b {
		select from Item
	} or {
		select_err_code = err.code()
		[]Item{}
	}
	assert select_err_code == busy_code, 'the ORM select should fail while another connection holds an exclusive lock, got ${rows.len} rows'
	a.rollback()!
	assert (sql b {
		select from Item
	}!).len == 1
}

fn new_db_with_rollback_trigger() !sqlite.DB {
	mut db := sqlite.connect(':memory:')!
	db.exec('CREATE TABLE t (x INTEGER)')!
	db.exec("CREATE TRIGGER no_negatives BEFORE INSERT ON t WHEN new.x < 0 BEGIN SELECT RAISE(ROLLBACK, 'negative x'); END")!
	return db
}

fn test_rollback_after_sqlite_ended_the_transaction() {
	mut db := new_db_with_rollback_trigger()!
	defer {
		db.close() or {}
	}
	db.begin()!
	db.exec('INSERT INTO t VALUES (1)')!
	if _ := db.exec('INSERT INTO t VALUES (-1)') {
		assert false, 'the trigger should reject the insert'
	} else {
		assert err.code() == constraint_code
	}
	// RAISE(ROLLBACK) already ended the transaction, so there is nothing left to roll back
	db.rollback()!
	db.rollback_to('missing')!
	db.release_savepoint('missing')!
	if _ := db.commit() {
		assert false, 'COMMIT should fail without an active transaction'
	} else {
		assert err.msg().contains('no transaction is active')
	}
	assert db.q_int('SELECT COUNT(*) FROM t')! == 0
	// inside an active transaction, a missing savepoint is still an error
	db.begin()!
	if _ := db.rollback_to('missing') {
		assert false, 'ROLLBACK TO an unknown savepoint should fail'
	} else {
		assert err.msg().contains('no such savepoint')
	}
	db.rollback()!
}

@[table: 't']
struct TRow {
	x int
}

fn insert_one_then_a_negative(mut tx orm.Tx) !int {
	good := TRow{
		x: 1
	}
	bad := TRow{
		x: -1
	}
	sql tx {
		insert good into TRow
	}!
	sql tx {
		insert bad into TRow
	}!
	return 0
}

fn test_orm_transactions_keep_the_callback_error_after_an_automatic_rollback() {
	mut db := new_db_with_rollback_trigger()!
	defer {
		db.close() or {}
	}
	mut root_err_code := 0
	orm.transaction[int](mut db, insert_one_then_a_negative) or {
		root_err_code = err.code()
		assert err.msg().contains('negative x'), err.msg()
		assert !err.msg().contains('rollback failed'), err.msg()
	}
	assert root_err_code == constraint_code
	mut nested_err_code := 0
	orm.transaction[int](mut db, fn (mut tx orm.Tx) !int {
		return tx.transaction[int](insert_one_then_a_negative)
	}) or {
		nested_err_code = err.code()
		assert !err.msg().contains('rollback failed'), err.msg()
	}
	assert nested_err_code == constraint_code
	assert db.q_int('SELECT COUNT(*) FROM t')! == 0
}

fn insert_two(mut tx orm.Tx) !int {
	row := TRow{
		x: 2
	}
	sql tx {
		insert row into TRow
	}!
	return 0
}

fn test_orm_transaction_rolls_back_after_a_busy_commit() {
	path := os.join_path(os.vtmp_dir(), 'sqlite_busy_commit_${os.getpid()}.db')
	defer {
		os.rm(path) or {}
	}
	mut a := sqlite.connect(path)!
	defer {
		a.close() or {}
	}
	a.exec('CREATE TABLE t (x INTEGER)')!
	mut b := sqlite.connect(path)!
	defer {
		b.close() or {}
	}
	// a read transaction on `b` keeps a shared lock, so COMMIT on `a` cannot write
	b.exec('BEGIN')!
	b.exec('SELECT * FROM t')!
	mut commit_err_code := 0
	orm.transaction[int](mut a, insert_two) or { commit_err_code = err.code() }
	assert commit_err_code == busy_code
	b.commit()!
	// the busy COMMIT was rolled back, so `a` is usable again and its row is gone
	orm.transaction[int](mut a, insert_two)!
	assert a.q_int('SELECT COUNT(*) FROM t')! == 1
}

fn test_q_int_reads_the_width_of_int() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	assert db.q_int('SELECT 42')! == 42
	assert db.q_int('SELECT -7')! == -7
	assert db.q_int('SELECT 2147483647')! == 2147483647
	db.exec('CREATE TABLE t (x INTEGER)')!
	db.exec('INSERT INTO t VALUES (5000000000), (-5000000000)')!
	$if new_int ?&& x64 {
		assert db.q_int('SELECT MAX(x) FROM t')! == 5_000_000_000
		assert db.q_int('SELECT MIN(x) FROM t')! == -5_000_000_000
		assert db.q_int('SELECT 9223372036854775807')! == max_int
	} $else {
		// the low 32 bits, as sqlite3_column_int returns them
		assert db.q_int('SELECT MAX(x) FROM t')! == 705_032_704
	}
	db.q_int('SELECT 1 WHERE 0') or {
		assert err.code() == sqlite.sqlite_done
		return
	}
	assert false, 'a query without rows should fail'
}

fn test_journal_mode_of_a_database_file() {
	path := os.join_path(os.vtmp_dir(), 'sqlite_journal_mode_${os.getpid()}.db')
	defer {
		for suffix in ['', '-wal', '-shm'] {
			os.rm(path + suffix) or {}
		}
	}
	mut a := sqlite.connect(path)!
	defer {
		a.close() or {}
	}
	assert a.current_journal_mode()! == .delete
	a.journal_mode(.wal)!
	assert a.current_journal_mode()! == .wal
	// the mode is stored in the database file
	assert journal_mode_of(path)! == .wal
	for mode in [sqlite.JournalMode.delete, .truncate, .persist, .memory, .wal] {
		a.journal_mode(mode)!
		assert a.current_journal_mode()! == mode
	}
	// SQLite refuses `.off` in defensive mode (SQLITE_DBCONFIG_DEFENSIVE), which the macOS
	// system library enables, and then keeps the current mode
	a.journal_mode(.off)!
	assert a.current_journal_mode()! in [.off, .wal]
	a.journal_mode(.wal)!
	a.begin()!
	a.journal_mode(.delete) or {
		assert err.msg().contains('cannot change out of wal mode from within a transaction')
		a.rollback()!
		assert a.current_journal_mode()! == .wal
		return
	}
	assert false, 'leaving wal mode inside a transaction should fail'
}

// journal_mode_of returns the journal mode seen by a new connection to `path`.
fn journal_mode_of(path string) !sqlite.JournalMode {
	mut db := sqlite.connect(path)!
	defer {
		db.close() or {}
	}
	return db.current_journal_mode()!
}

fn test_journal_mode_of_an_in_memory_database() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	assert db.current_journal_mode()! == .memory
	db.journal_mode(.wal)!
	assert db.current_journal_mode()! == .memory
	db.journal_mode(.delete)!
	assert db.current_journal_mode()! == .memory
}

fn test_begin_with_a_transaction_level() {
	path := os.join_path(os.vtmp_dir(), 'sqlite_transaction_level_${os.getpid()}.db')
	defer {
		os.rm(path) or {}
	}
	mut a := sqlite.connect(path)!
	defer {
		a.close() or {}
	}
	a.exec('CREATE TABLE t (x INTEGER)')!
	mut b := sqlite.connect(path)!
	defer {
		b.close() or {}
	}
	b.busy_timeout(0)
	for level in [sqlite.Sqlite3TransactionLevel.immediate, .exclusive] {
		a.begin(transaction_level: level)!
		// the write lock is taken by BEGIN itself
		b.begin(transaction_level: .immediate) or {
			assert err.code() == int(sqlite.Result.busy)
			a.commit()!
			continue
		}
		assert false, '${level}: the second BEGIN IMMEDIATE should fail'
	}
	// a deferred transaction takes no lock until it reads or writes
	a.begin(transaction_level: .immediate)!
	b.begin()!
	b.commit()!
	a.commit()!
}

enum Element {
	unset
	fire
	water
	air
	earth
}

enum Rank {
	novice = 10
	adept  = 20
	master = 30
}

struct Traits {
	element Element
	rank    Rank
}

@[table: 'mobs']
struct Mob {
	id      int @[primary; sql: serial]
	name    string
	element Element
	rank    Rank
}

@[table: 'embed_mobs']
struct EmbedMob {
	Traits
	id   int @[primary; sql: serial]
	name string
}

// TextMob is mapped onto a table that was *not* created by V, and whose enum columns
// keep the textual label of the value, the way a native PostgreSQL `ENUM` type does.
@[table: 'text_mobs']
struct TextMob {
	id      int @[primary; sql: serial]
	name    string
	element Element
	rank    Rank
}

// TextEmbedMob checks the same, for the fields of an embedded struct.
@[table: 'text_embed_mobs']
struct TextEmbedMob {
	Traits
	id   int @[primary; sql: serial]
	name string
}

fn test_enum_fields_round_trip() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table Mob
	}!
	gnome := Mob{
		name:    'gnome'
		element: .air
		rank:    .adept
	}
	imp := Mob{
		name:    'imp'
		element: .fire
		rank:    .master
	}
	sql db {
		insert gnome into Mob
	}!
	sql db {
		insert imp into Mob
	}!

	rows := sql db {
		select from Mob order by id
	}!
	assert rows.len == 2
	assert rows[0].element == .air
	assert rows[0].rank == .adept
	assert rows[1].element == .fire
	assert rows[1].rank == .master

	// enums are stored as their integer value
	raw := db.exec('select element, rank from mobs order by id')!
	assert raw[0].vals == ['3', '20']
	assert raw[1].vals == ['1', '30']

	filtered := sql db {
		select from Mob where element == Element.fire
	}!
	assert filtered.len == 1
	assert filtered[0].name == 'imp'
	assert filtered[0].element == .fire
	assert filtered[0].rank == .master
}

fn test_embedded_enum_fields_round_trip() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	sql db {
		create table EmbedMob
	}!
	orc := EmbedMob{
		Traits: Traits{
			element: .earth
			rank:    .master
		}
		name:   'orc'
	}
	sql db {
		insert orc into EmbedMob
	}!

	rows := sql db {
		select from EmbedMob
	}!
	assert rows.len == 1
	assert rows[0].element == .earth
	assert rows[0].rank == .master
}

fn test_embedded_enum_fields_read_from_text_columns() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('create table text_embed_mobs (`Traits.element` text not null, `Traits.rank` text not null, id integer primary key, name text not null)')!
	db.exec("insert into text_embed_mobs values ('water', 'novice', 1, 'nixie')")!

	rows := sql db {
		select from TextEmbedMob
	}!
	assert rows.len == 1
	assert rows[0].name == 'nixie'
	assert rows[0].element == .water
	assert rows[0].rank == .novice
}

fn test_enum_fields_read_from_text_columns() {
	mut db := sqlite.connect(':memory:')!
	defer {
		db.close() or {}
	}
	db.exec('create table text_mobs (id integer primary key, name text not null, element text not null, rank text not null)')!
	// the label of the enum value, like a native `ENUM` column returns it
	db.exec("insert into text_mobs values (1, 'orc', 'air', 'master')")!
	// the integer value of the enum, stored in a text column
	db.exec("insert into text_mobs values (2, 'troll', '2', '10')")!
	// a label that matches no enum value keeps the field at its default
	db.exec("insert into text_mobs values (3, 'ghost', 'plasma', 'novice')")!

	rows := sql db {
		select from TextMob order by id
	}!
	assert rows.len == 3
	assert rows[0].element == .air
	assert rows[0].rank == .master
	assert rows[1].element == .water
	assert rows[1].rank == .novice
	assert rows[2].element == .unset
	assert rows[2].rank == .novice
}

fn test_exec_rejects_extra_statements_before_writing() {
	mut db := sqlite.connect(':memory:')!
	defer { db.close() or {} }
	for sql in ['create table a(x); create table b(x);',
		'create table a(x); /* comment */ -- ignored\n; select 1', 'create table a(x); invalid sql'] {
		if _ := db.exec(sql) {
			assert false, sql
		} else {
			assert err.msg().contains('single SQL statement')
		}
	}
	assert db.tables()!.len == 0
	assert db.exec("select ';'; ; /* ; */ -- ok")![0].vals == [';']
	assert db.exec('/* no statement */')!.len == 0
}
