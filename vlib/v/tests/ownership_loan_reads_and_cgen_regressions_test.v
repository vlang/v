// vtest ownership
// vtest vflags: -ownership -check

interface File {
	close()
}

interface Reader {
	read() string
}

struct Log {
	text string
}

fn (l Log) close() {
	println('close')
}

fn (l Log) read() string {
	return l.text
}

fn show(file File) string {
	defer {
		file.close()
	}
	if file is Reader {
		return file.read()
	}
	return ''
}

fn show_int(n int) {
	_ = n
}

fn loan_reads_end_at_last_use() {
	mut n := 3
	r := &n
	println(*r + 1)
	n = 4
	assert n == 4
	mut m := 3
	rm := &m
	x := *rm
	m = x + 1
	assert m == 4
	mut k := 3
	rk := &k
	show_int(*rk)
	k = 5
	assert k == 5
}

fn dsl_names_do_not_read_moved_locals() {
	n := 1
	a := ['x${n}']
	rows := [a]
	mut ports := [3, 1, 2]
	ports.sort(a < b)
	assert ports == [1, 2, 3]
	assert rows == [['x1']]
}

fn defer_body_uses_declaration_type() {
	n := 1
	assert show(Log{'log ${n}'}) == 'log 1'
}

fn scalar_assignment_does_not_store_param_storage() {
	mut total := 0
	parts := ['x', 'y']
	total += parts.len
	assert total == 2
}

struct Config {
	env map[string]string
}

fn read_env(n int) map[string]string {
	return {
		'home': 'a${n}'
	}
}

fn load_config(n int) Config {
	return Config{ env: read_env(n) }
}

fn fresh_string_copy_survives_reassignment() {
	n := 1
	mut name := 'x${n}'
	other := name
	name = 'z'
	assert other == 'x1'
	mut lines := []string{}
	mut line := ''
	for i in 0 .. 3 {
		line = 'x${i}'
		lines << line
	}
	assert lines == ['x0', 'x1', 'x2']
}

fn map_field_drop_uses_map_type() {
	config := load_config(1)
	env := config.env
	assert env['home'] == 'a1'
}

fn test_ownership_loan_reads_and_cgen_regressions() {
	loan_reads_end_at_last_use()
	dsl_names_do_not_read_moved_locals()
	defer_body_uses_declaration_type()
	scalar_assignment_does_not_store_param_storage()
	fresh_string_copy_survives_reassignment()
	map_field_drop_uses_map_type()
}
