module main

import veb

@['/products'; get]
pub fn (mut app App) products(mut ctx Context) veb.Result {
	token := ctx.get_cookie('token') or { return ctx.redirect('/') }
	mut user := app.authenticate(token) or {
		if err is HttpError {
			return ctx.redirect('/')
		}
		return ctx.fail(err)
	}
	user.products = app.service_get_all_products_from(user.id) or { return ctx.fail(err) }
	return $veb.html()
}
