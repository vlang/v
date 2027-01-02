module main

import strconv
import veb

@['/user/:id/get'; get]
pub fn (mut app App) controller_get_user_by_id(mut ctx Context, id string) veb.Result {
	app.authenticate(ctx) or { return ctx.fail(err) }
	user_id := strconv.atoi(id) or { return ctx.request_error('invalid user id') }
	response := app.service_get_user_by_id(user_id) or { return ctx.fail(err) }
	return ctx.json(response)
}

@['/user/create'; post]
pub fn (mut app App) controller_create_user(mut ctx Context) veb.Result {
	input := ctx.bind[AuthRequestDto]() or { return ctx.request_error(err.msg()) }
	response := app.service_add_user(input.username, input.password) or { return ctx.fail(err) }
	ctx.res.set_status(.created)
	return ctx.json(response)
}

@['/user/get_all'; get]
pub fn (mut app App) controller_get_all_user(mut ctx Context) veb.Result {
	app.authenticate(ctx) or { return ctx.fail(err) }
	response := app.service_get_all_user() or { return ctx.fail(err) }
	return ctx.json(response)
}

@['/user/get_by_username/:username'; get]
pub fn (mut app App) controller_get_by_username(mut ctx Context, username string) veb.Result {
	app.authenticate(ctx) or { return ctx.fail(err) }
	response := app.service_get_by_username(username) or { return ctx.fail(err) }
	return ctx.json(response)
}

@['/user/me'; delete]
pub fn (mut app App) controller_delete_me(mut ctx Context) veb.Result {
	user := app.authenticate(ctx) or { return ctx.fail(err) }
	app.service_delete_user(user) or { return ctx.fail(err) }
	return ctx.text('user deleted')
}
