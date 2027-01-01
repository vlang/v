module main

import veb

@['/products'; get]
pub fn (mut app App) products(mut ctx Context) veb.Result {
	token := ctx.get_cookie('token') or { return ctx.redirect('/') }
	claims := app.verify_token(token) or { return ctx.redirect('/') }
	user_id := claim_user_id(claims) or { return ctx.redirect('/') }
	mut user := app.service_get_user(user_id) or { return ctx.redirect('/') }
	user.products = app.service_get_all_products_from(user_id) or {
		ctx.res.set_status(.internal_server_error)
		return ctx.text('could not load products: ${err}')
	}
	return $veb.html()
}
