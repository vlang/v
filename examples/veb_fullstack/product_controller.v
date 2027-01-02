module main

import veb

@['/controller/products'; get]
pub fn (mut app App) controller_get_all_products(mut ctx Context) veb.Result {
	user := app.authenticate(ctx.bearer_token()) or { return ctx.fail(err) }
	response := app.service_get_all_products_from(user.id) or { return ctx.fail(err) }
	return ctx.json(response)
}

@['/controller/product/create'; post]
pub fn (mut app App) controller_create_product(mut ctx Context) veb.Result {
	user := app.authenticate(ctx.bearer_token()) or { return ctx.fail(err) }
	input := ctx.bind[ProductRequestDto]() or { return ctx.request_error(err.msg()) }
	app.service_add_product(input.product_name, user.id) or { return ctx.fail(err) }
	ctx.res.set_status(.created)
	return ctx.text('product created successfully')
}
