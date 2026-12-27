module veb

import net.http

struct BindUnicodeInput {
	name string @[min: 5; max: 5]
}

fn test_bind_form_counts_unicode_code_points() {
	mut ctx := Context{
		query: {}
		form:  {
			'name': 'Žofie'
		}
		files: {}
	}
	input := ctx.bind[BindUnicodeInput]()!
	assert input.name == 'Žofie'
	ctx.form['name'] = 'Žofie!'
	if _ := ctx.bind[BindUnicodeInput]() {
		assert false, 'six code points exceed the maximum'
	} else {
		assert err.msg() == 'field "name" is longer than 5 characters'
	}
}

fn test_bind_json_rejects_too_few_unicode_code_points() {
	ctx := Context{
		req:   http.Request{
			header: http.new_header(key: .content_type, value: 'application/json')
			data:   '{"name":"éééé"}'
		}
		query: {}
		form:  {}
		files: {}
	}
	if _ := ctx.bind[BindUnicodeInput]() {
		assert false, 'four code points fall below the minimum'
	} else {
		assert err.msg() == 'field "name" is shorter than 5 characters'
	}
}
