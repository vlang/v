module main

import veb

@['/controller/products'; get]
pub fn (mut app App) controller_get_all_products(mut ctx Context) veb.Result {
	user_id := app.user_id_from_bearer(mut ctx) or {
		ctx.res.set_status(.unauthorized)
		return ctx.text('invalid token: ${err.msg()}')
	}
	response := app.service_get_all_products_from(user_id) or {
		ctx.res.set_status(.internal_server_error)
		return ctx.text('${err}')
	}
	return ctx.json(response)
}

@['/controller/product/create'; post]
pub fn (mut app App) controller_create_product(mut ctx Context) veb.Result {
	input := ctx.bind[ProductRequestDto]() or { return ctx.request_error(err.msg()) }
	user_id := app.user_id_from_bearer(mut ctx) or {
		ctx.res.set_status(.unauthorized)
		return ctx.text('invalid token: ${err.msg()}')
	}
	app.service_add_product(input.product_name, user_id) or {
		ctx.res.set_status(.bad_request)
		return ctx.text('error: ${err.msg()}')
	}
	ctx.res.set_status(.created)
	return ctx.text('product created successfully')
}
