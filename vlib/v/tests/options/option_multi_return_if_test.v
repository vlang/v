module main

fn test_optional_tuple_from_if_expression() {
	s := 'post = [id:66][title:A link 2 Ze Past][date:1737560206][dir:./push_66]'

	id, title, date, dir := parse_post_values('post', s) or {
		eprintln('Failed to parse !')
		return
	}
	assert 'Results : id=${id} title=${title} date=${date} dir=${dir}' == 'Results : id=66 title=A link 2 Ze Past date=1737560206 dir=./push_66'
}

pub fn parse_post_values(label string, s string) ?(u64, string, i64, string) {
	if s.starts_with(label) {
		id := s.find_between('[id:', ']').u64()
		title := s.find_between('[title:', ']')
		date := s.find_between('[date:', ']').i64()
		dir := s.find_between('[dir:', ']')

		return if title.len == 0 {
			none
		} else {
			println('${@FILE_LINE} ${@FN}: Success -> id=${id} title=${title} date=${date} dir=${dir}')
			return id, title, date, dir
		}
	}
	return none
}

type Cmd = fn () string

fn cplx() (bool, ?Cmd) {
	return true, stringer
}

fn stringer() string {
	return 'a string'
}

fn test_optional_function_in_multiple_returns() {
	mut cmd := ?Cmd(none)
	mut truth := false
	truth, cmd = cplx()
	if cmd != none {
		println(cmd())
		assert true
	} else {
		assert false
	}
}

fn t() (string, string) {
	return 'foo', 'bar'
}

fn test_assign_multiple_returns_to_optional_variable() {
	mut a := ?string(none)
	mut b := ''
	a, b = t()
	assert a? == 'foo'
	assert b == 'bar'
}

fn fails(i int) !(int, ?int) {
	return error('fails')
}

fn test_multiple_return_fallback_with_optional_value() {
	a2, b2 := fails(2) or { 22, 22 }
	c2 := b2? as int
	assert b2 != none
	assert a2 == c2
}
