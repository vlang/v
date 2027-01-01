module veb

import json2
import net.http

struct BindConstraintApi {}

@['/search'; get]
fn (app &BindConstraintApi) search(mut ctx Context) Result {
	return ctx.text('ok')
}

struct BindConstraintsDto {
	required_name string @[required; max: 64]
	required_min  string @[required; min: 12]
	email         string @[required; email]
	email_min     string @[email; min: 6]
	email_empty   string @[email]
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
	owner string @[required; email]
}

type BindConstraintName = string
type BindConstraintAge = int
type BindConstraintTotal = u64

struct BindConstraintAliases {
	name  BindConstraintName  @[email; max: 5; min: 3; required]
	age   BindConstraintAge   @[max: 5; min: 3]
	total BindConstraintTotal @[max: 5; min: 3]
}

struct BindConstraintBase {
	code  string @[max: 5; min: 4; required]
	level int    @[min: 3]
}

struct BindConstraintEmbedded {
	BindConstraintBase
	title string @[min: 2]
}

struct BindConstraintNested {
	inner BindConstraintBase
	list  []BindConstraintBase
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
	// Components also describe responses and bodies that ctx.bind never validates.
	assert 'minLength' !in api_bind_schema_at(props, 'required_name').as_map()
	assert api_bind_schema_at(props, 'required_name', 'maxLength').int() == 64
	assert api_bind_schema_at(props, 'required_min', 'minLength').int() == 12
	assert 'minLength' !in api_bind_schema_at(props, 'email').as_map()
	assert 'format' !in api_bind_schema_at(props, 'email').as_map()
	assert api_bind_schema_at(props, 'email_min', 'minLength').int() == 6
	assert api_bind_schema_at(props, 'email_min', 'format').str() == 'email'
	assert 'format' !in api_bind_schema_at(props, 'email_empty').as_map()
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
	assert 'format' !in api_bind_schema_at(email, 'schema').as_map()
	owner := parameters.filter(it.as_map()['name']!.str() == 'owner')[0]
	assert api_bind_schema_at(owner, 'schema', 'minLength').int() == 1
	assert api_bind_schema_at(owner, 'schema', 'format').str() == 'email'
	ctx := Context{
		query: {
			'q':     'v'
			'page':  '1'
			'email': ''
			'owner': 'a@b.cz'
		}
	}
	assert ctx.bind[BindConstraintsQuery]()!.email == ''
}

fn bind_constraint_json[T](body string) !T {
	ctx := Context{
		req: http.Request{
			data:   body
			header: http.new_header(key: .content_type, value: 'application/json')
		}
	}
	return ctx.bind[T]()
}

fn assert_no_bind_constraints(field json2.Any) {
	schema := field.as_map()
	for key in ['minLength', 'maxLength', 'maximum', 'format'] {
		// Integer schemas always carry their width as a format.
		if key == 'format' && schema['type'] or { json2.Any('') }.str() == 'integer' {
			continue
		}
		assert key !in schema, key
	}
	assert schema['minimum'] or { json2.Any(0) }.int() == 0
}

fn test_openapi_schema_skips_aliases_that_bind_does_not_validate() {
	value := bind_constraint_json[BindConstraintAliases]('{"name":"","age":1,"total":9}')!
	assert value.age == 1
	assert value.total == 9
	mut doc := new_openapi()!
	schema := json2.Any(doc.resolve_schema(doc.schema[BindConstraintAliases]()))
	for name in ['name', 'age', 'total'] {
		assert_no_bind_constraints(api_bind_schema_at(schema, 'properties', name))
	}
}

fn test_openapi_schema_skips_embedded_fields_that_bind_does_not_validate() {
	value := bind_constraint_json[BindConstraintEmbedded]('{"code":"","level":1,"title":"ab"}')!
	assert value.code == ''
	assert value.level == 1
	mut doc := new_openapi()!
	schema := json2.Any(doc.resolve_schema(doc.schema[BindConstraintEmbedded]()))
	assert_no_bind_constraints(api_bind_schema_at(schema, 'properties', 'code'))
	assert_no_bind_constraints(api_bind_schema_at(schema, 'properties', 'level'))
	assert api_bind_schema_at(schema, 'properties', 'title', 'minLength').int() == 2
}

// The documented difference: nested components keep the constraints of their own struct.
fn test_openapi_nested_component_describes_its_own_constraints() {
	value := bind_constraint_json[BindConstraintNested]('{"inner":{"code":"","level":1},"list":[{"code":"a","level":2}]}')!
	assert value.inner.level == 1
	assert value.list[0].code == 'a'
	mut doc := new_openapi()!
	schema := json2.Any(doc.resolve_schema(doc.schema[BindConstraintNested]()))
	ref := api_bind_schema_at(schema, 'properties', 'inner', '$ref').str()
	assert api_bind_schema_at(schema, 'properties', 'list', 'items', '$ref').str() == ref
	inner := json2.Any(doc.resolve_schema(doc.schema[BindConstraintBase]()))
	assert api_bind_schema_at(inner, 'properties', 'code', 'minLength').int() == 4
	assert api_bind_schema_at(inner, 'properties', 'level', 'minimum').int() == 3
}
