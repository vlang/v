module main

fn (mut app App) service_add_product(product_name string, user_id int) ! {
	product := Product{
		name:    product_name
		user_id: user_id
	}
	sql app.db {
		insert product into Product
	} or { return error(err.msg()) }
}

fn (mut app App) service_get_all_products_from(user_id int) ![]Product {
	results := sql app.db {
		select from Product where user_id == user_id
	}!
	return results
}
