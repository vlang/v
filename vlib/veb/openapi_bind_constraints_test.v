module veb

import json2

struct BindConstraintApi {}

@['/search'; get]
fn (app &BindConstraintApi) search(mut ctx Context) Result {
	return ctx.text('ok')
}

struct BindConstraintsDto {
	required_name string @[required; max: 64]
	required_min  string @[required; min: 12]
	email         string @[required; email]
	max_only      string @[max: 10]
	min_zero      string @[min: 0]
	unbounded     string
	age           int     @[min: 13]
	range         i64     @[min: 5; max: 5]
	quantity      u32     @[min: 1; max: 10]
	count         u64     @[max: 100]
	small         u8      @[max: 10]
	optional      ?string @[max: 10]
	flag          bool    @[required]
}

struct BindConstraintsQuery {
	q     string @[required; max: 5]
	page  int    @[min: 1]
	email string @[email]
}

fn api_bind_schema_at(any json2.Any, keys ...string) json2.Any {
	mut current := any
	for key in keys {
		current = current.as_map()[key]!
	}
	return current
}

fn test_openapi_schema_reflects_bind_constraints() {
	mut doc := new_openapi()!
	schema := json2.Any(doc.resolve_schema(doc.schema[BindConstraintsDto]()))
	props := api_bind_schema_at(schema, 'properties')
	assert api_bind_schema_at(props, 'required_name', 'minLength').int() == 1
	assert api_bind_schema_at(props, 'required_name', 'maxLength').int() == 64
	assert api_bind_schema_at(props, 'required_min', 'minLength').int() == 12
	assert api_bind_schema_at(props, 'email', 'minLength').int() == 1
	assert api_bind_schema_at(props, 'email', 'format').str() == 'email'
	assert api_bind_schema_at(props, 'max_only', 'maxLength').int() == 10
	assert 'minLength' !in api_bind_schema_at(props, 'max_only').as_map()
	assert 'minLength' !in api_bind_schema_at(props, 'min_zero').as_map()
	assert 'minLength' !in api_bind_schema_at(props, 'unbounded').as_map()
	assert 'maxLength' !in api_bind_schema_at(props, 'unbounded').as_map()
	assert 'format' !in api_bind_schema_at(props, 'unbounded').as_map()
	assert api_bind_schema_at(props, 'age', 'minimum').int() == 13
	assert 'maximum' !in api_bind_schema_at(props, 'age').as_map()
	assert api_bind_schema_at(props, 'range', 'minimum').int() == 5
	assert api_bind_schema_at(props, 'range', 'maximum').int() == 5
	assert api_bind_schema_at(props, 'quantity', 'minimum').int() == 1
	assert api_bind_schema_at(props, 'quantity', 'maximum').int() == 10
	assert api_bind_schema_at(props, 'count', 'minimum').int() == 0
	assert api_bind_schema_at(props, 'count', 'maximum').int() == 100
	assert api_bind_schema_at(props, 'small', 'maximum').int() == 10
	assert 'maxLength' !in api_bind_schema_at(props, 'optional').as_map()
	assert 'minimum' !in api_bind_schema_at(props, 'flag').as_map()
}

fn test_openapi_query_dto_reflects_bind_constraints() {
	mut app := &BindConstraintApi{}
	mut doc := new_openapi()!
	doc.add_app[BindConstraintApi, Context](app)!
	doc.request[BindConstraintsQuery]('/search', .get)!
	raw := json2.decode[json2.Any](doc.json(false)!)!
	parameters := api_bind_schema_at(raw, 'paths', '/search', 'get', 'parameters').as_array()
	q := parameters.filter(it.as_map()['name']!.str() == 'q')[0]
	page := parameters.filter(it.as_map()['name']!.str() == 'page')[0]
	email := parameters.filter(it.as_map()['name']!.str() == 'email')[0]
	assert api_bind_schema_at(q, 'schema', 'minLength').int() == 1
	assert api_bind_schema_at(q, 'schema', 'maxLength').int() == 5
	assert api_bind_schema_at(page, 'schema', 'minimum').int() == 1
	assert api_bind_schema_at(email, 'schema', 'format').str() == 'email'
}
