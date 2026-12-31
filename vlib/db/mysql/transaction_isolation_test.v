// vtest build: started_mysqld?
import db.mysql
import os

fn test_begin_uses_session_isolation_unless_overridden() {
	$if !network ? {
		return
	}
	config := mysql.Config{
		host:     '127.0.0.1'
		username: 'root'
		password: '12345678'
		dbname:   'mysql'
	}
	mut reader := mysql.connect(config)!
	defer { reader.close() or {} }
	mut writer := mysql.connect(config)!
	defer { writer.close() or {} }
	table := 'v_isolation_${os.getpid()}'
	writer.exec('CREATE TABLE ${table} (id INT) ENGINE=InnoDB')!
	defer {
		reader.rollback() or {}
		writer.exec_none('DROP TABLE ${table}')
	}
	reader.exec('SET SESSION TRANSACTION ISOLATION LEVEL READ COMMITTED')!
	count := 'SELECT COUNT(*) FROM ${table}'
	insert := 'INSERT INTO ${table} VALUES (1)'
	reader.begin()!
	assert reader.exec(count)![0].val(0) == '0'
	writer.exec(insert)!
	assert reader.exec(count)![0].val(0) == '1'
	reader.commit()!

	reader.begin(transaction_level: .repeatable_read)!
	assert reader.exec(count)![0].val(0) == '1'
	writer.exec(insert)!
	assert reader.exec(count)![0].val(0) == '1'
	reader.exec(insert)!
	mut rejected := false
	reader.begin() or { rejected = true }
	assert rejected, 'nested begin must not commit active work'
	reader.rollback()!
	assert writer.exec(count)![0].val(0) == '2'
}
