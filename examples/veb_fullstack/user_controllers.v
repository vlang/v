module main

import veb

@['/controller/users'; get]
pub fn (mut app App) controller_get_all_user(mut ctx Context) veb.Result {
	app.user_id_from_bearer(mut ctx) or {
		ctx.res.set_status(.unauthorized)
		return ctx.text('invalid token: ${err.msg()}')
	}
	response := app.service_get_all_user() or {
		ctx.res.set_status(.internal_server_error)
		return ctx.text('${err}')
	}
	return ctx.json(response)
}

@['/controller/user'; get]
pub fn (mut app App) controller_get_user(mut ctx Context) veb.Result {
	user_id := app.user_id_from_bearer(mut ctx) or {
		ctx.res.set_status(.unauthorized)
		return ctx.text('invalid token: ${err.msg()}')
	}
	response := app.service_get_user(user_id) or {
		ctx.res.set_status(.not_found)
		return ctx.text('${err}')
	}
	return ctx.json(response)
}

@['/controller/user/create'; post]
pub fn (mut app App) controller_create_user(mut ctx Context) veb.Result {
	input := ctx.bind[AuthRequestDto]() or { return ctx.request_error(err.msg()) }
	app.service_add_user(input.username, input.password) or {
		ctx.res.set_status(.bad_request)
		return ctx.text('error: ${err.msg()}')
	}
	ctx.res.set_status(.created)
	return ctx.text('User created successfully')
}
