module main

import veb

@['/controller/user'; get]
pub fn (mut app App) controller_get_user(mut ctx Context) veb.Result {
	user := app.authenticate(ctx.bearer_token()) or { return ctx.fail(err) }
	return ctx.json(user)
}

@['/controller/user/create'; post]
pub fn (mut app App) controller_create_user(mut ctx Context) veb.Result {
	input := ctx.bind[AuthRequestDto]() or { return ctx.request_error(err.msg()) }
	app.service_add_user(input.username, input.password) or { return ctx.fail(err) }
	ctx.res.set_status(.created)
	return ctx.text('User created successfully')
}
