module main

import strconv
import veb

@['/user/:id/get'; get]
pub fn (mut app App) controller_get_user_by_id(mut ctx Context, id string) veb.Result {
	user_id := strconv.atoi(id) or {
		ctx.res.set_status(.bad_request)
		return ctx.text('invalid user id')
	}
	response := app.service_get_user_by_id(user_id) or {
		ctx.res.set_status(.not_found)
		return ctx.text('${err}')
	}
	return ctx.json(response)
}

@['/user/create'; post]
pub fn (mut app App) controller_create_user(mut ctx Context) veb.Result {
	input := ctx.bind[AuthRequestDto]() or { return ctx.request_error(err.msg()) }
	response := app.service_add_user(input.username, input.password) or {
		ctx.res.set_status(.bad_request)
		return ctx.text('error: ${err}')
	}
	ctx.res.set_status(.created)
	return ctx.json(response)
}

@['/user/get_all'; get]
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

@['/user/get_by_username/:username'; get]
pub fn (mut app App) controller_get_by_username(mut ctx Context, username string) veb.Result {
	response := app.service_get_by_username(username) or {
		ctx.res.set_status(.not_found)
		return ctx.text('${err}')
	}
	return ctx.json(response)
}

@['/user/drop'; delete]
pub fn (mut app App) delete(mut ctx Context) veb.Result {
	app.user_id_from_bearer(mut ctx) or {
		ctx.res.set_status(.unauthorized)
		return ctx.text('invalid token: ${err.msg()}')
	}
	app.service_drop_users() or {
		ctx.res.set_status(.internal_server_error)
		return ctx.text('${err}')
	}
	return ctx.text('Successfully deleted table')
}
