module main

import veb

@['/controller/auth'; post]
pub fn (mut app App) controller_auth(mut ctx Context) veb.Result {
	input := ctx.bind[AuthRequestDto]() or { return ctx.request_error(err.msg()) }
	token := app.service_auth(input.username, input.password) or {
		ctx.res.set_status(.unauthorized)
		return ctx.text(err.msg())
	}
	return ctx.json(token)
}
