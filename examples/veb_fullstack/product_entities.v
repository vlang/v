module main

@[table: 'products']
pub struct Product {
pub mut:
	id         int @[primary; sql: serial]
	user_id    int
	name       string @[sql_type: 'TEXT']
	created_at string @[default: 'CURRENT_TIMESTAMP']
}

struct ProductRequestDto {
	product_name string @[required; max: 128]
}
