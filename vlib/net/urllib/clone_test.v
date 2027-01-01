module urllib

fn test_url_clone_is_independent() {
	u := parse('https://user:pass@example.com:8443/a/b?x=1#frag')!
	mut c := u.clone()
	assert c.str() == u.str()
	assert c.debug() == u.debug()
	c.path = '/other'
	c.fragment = 'changed'
	c.force_query = true
	assert u.path == '/a/b'
	assert u.fragment == 'frag'
	assert !u.force_query
	assert u.str() == 'https://user:pass@example.com:8443/a/b?x=1#frag'
}

fn test_url_clone_preserves_raw_path_and_empty_password() {
	u := parse('http://user:@example.com/%61?')!
	c := u.clone()
	assert c.raw_path == u.raw_path
	assert c.raw_query == u.raw_query
	assert c.force_query == u.force_query
	if user := c.user {
		assert user.username == 'user'
		assert user.password_set
	} else {
		assert false, 'expected userinfo in cloned URL'
	}
	assert c.str() == u.str()
}

fn test_values_clone_is_independent() {
	mut v := parse_query('a=1&a=2&b=3')!
	mut c := v.clone()
	assert c.len == v.len
	assert c.get_all('a') == ['1', '2']
	assert c.encode() == v.encode()
	c.add('a', '4')
	c.set('b', '9')
	c.del('a')
	assert v.get_all('a') == ['1', '2']
	b_val := v.get('b') or { '' }
	assert b_val == '3'
	assert v.len == 3
	assert v.encode() == 'a=1&a=2&b=3'
}

fn test_empty_values_clone() {
	v := new_values()
	c := v.clone()
	assert c.len == 0
	assert c.encode() == ''
}
