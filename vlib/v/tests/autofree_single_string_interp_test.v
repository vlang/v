// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree -gc none
// `'${s}'` lowers to `s` itself, but autofree owns the interpolation as a new string,
// so storing it must not keep `s`'s buffer after `s` is freed.
struct Box {
mut:
	name string
}

// churn reuses freed buffers, so a dangling string reads different bytes.
fn churn(n int) {
	mut keep := []string{}
	for i in 0 .. 64 {
		keep << 'z'.repeat(n)
	}
	assert keep.len == 64
}

fn pushed(base string) []string {
	mut out := []string{}
	s := base.repeat(2)
	out << '${s}'
	return out
}

fn field(base string) Box {
	mut b := Box{}
	s := base.repeat(2)
	b.name = '${s}'
	return b
}

fn struct_literal(base string) Box {
	s := base.repeat(2)
	return Box{
		name: '${s}'
	}
}

fn returned(base string) string {
	s := base.repeat(2)
	return '${s}'
}

fn declared_then_pushed(base string) []string {
	mut out := []string{}
	s := base.repeat(2)
	t := '${s}'
	out << t
	return out
}

fn both_used(base string) string {
	s := base.repeat(2)
	t := '${s}'
	return s + '|' + t
}

fn map_value(base string) map[string]string {
	mut m := map[string]string{}
	s := base.repeat(2)
	m['k'] = '${s}'
	return m
}

fn map_literal(base string) map[string]string {
	s := base.repeat(2)
	return {
		'k': '${s}'
	}
}

fn array_literal(base string) []string {
	s := base.repeat(2)
	return ['${s}']
}

fn returned_if(base string, cond bool) string {
	s := base.repeat(2)
	return if cond { '${s}' } else { 'fallback' }
}

fn returned_match(base string, k int) string {
	s := base.repeat(2)
	return match k {
		1 { '${s}' }
		else { 'other' }
	}
}

fn declared_match_then_pushed(base string, k int) []string {
	mut out := []string{}
	s := base.repeat(2)
	t := match k {
		1 { '${s}' }
		else { 'other' }
	}
	out << t
	return out
}

fn pushed_if(base string, cond bool) []string {
	mut out := []string{}
	s := base.repeat(2)
	out << if cond { '${s}' } else { 'x' }
	return out
}

fn or_value(base string, m map[string]string) string {
	s := base.repeat(2)
	return m['missing'] or { '${s}' }
}

// A map key temporary built from an interpolation is freed after the lookup,
// but `'${s}'` is `s` itself, which is still used afterwards.
fn map_keys(base string) (map[string]int, int, bool, string) {
	s := base.repeat(2)
	mut m := map[string]int{}
	m['${s}'] = 1
	lit := {
		'${s}': 2
	}
	got := lit['${s}']
	found := '${s}' in m
	return m, got, found, s + '!'
}

fn read_only(base string) int {
	s := base.repeat(2)
	mut n := '${s}'.len
	if '${s}' == 'abab' {
		n++
	}
	return n
}

fn test_pushed() {
	out := pushed('ab')
	churn(4)
	assert out == ['abab']
}

fn test_field() {
	b := field('ab')
	churn(4)
	assert b.name == 'abab'
}

fn test_struct_literal() {
	b := struct_literal('ab')
	churn(4)
	assert b.name == 'abab'
}

fn test_returned() {
	s := returned('ab')
	churn(4)
	assert s == 'abab'
}

fn test_declared_then_pushed() {
	out := declared_then_pushed('ab')
	churn(4)
	assert out == ['abab']
}

fn test_both_used() {
	assert both_used('ab') == 'abab|abab'
}

fn test_map_value() {
	m := map_value('ab')
	churn(4)
	assert m['k'] == 'abab'
}

fn test_map_literal() {
	m := map_literal('ab')
	churn(4)
	assert m['k'] == 'abab'
}

fn test_array_literal() {
	a := array_literal('ab')
	churn(4)
	assert a == ['abab']
}

fn test_read_only() {
	assert read_only('ab') == 5
}

fn test_returned_if() {
	s := returned_if('ab', true)
	churn(4)
	assert s == 'abab'
}

fn test_returned_match() {
	s := returned_match('ab', 1)
	churn(4)
	assert s == 'abab'
}

fn test_declared_match_then_pushed() {
	out := declared_match_then_pushed('ab', 1)
	churn(4)
	assert out == ['abab']
}

fn test_pushed_if() {
	out := pushed_if('ab', true)
	churn(4)
	assert out == ['abab']
}

fn test_or_value() {
	s := or_value('ab', map[string]string{})
	churn(4)
	assert s == 'abab'
}

fn test_map_keys() {
	m, got, found, s := map_keys('ab')
	churn(4)
	assert m == {
		'abab': 1
	}
	assert got == 2
	assert found
	assert s == 'abab!'
}

fn initialized_array(base string) []string {
	s := base.repeat(2)
	return []string{len: 2, init: '${s}'}
}

fn test_array_init_owns_each_interpolation() {
	a := initialized_array('ab')
	churn(4)
	assert a == ['abab', 'abab']
	assert a[0].str != a[1].str
}
