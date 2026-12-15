import json2
import veb

struct OpenApiNamedAttributeContext {
	veb.Context
}

struct OpenApiNamedAttributeRoot {
	veb.Controller
}

struct OpenApiNamedAttributeController {}

@[veb.OpenApiSummary(value: 'Summary named field')]
@['/summary'; post]
fn (app &OpenApiNamedAttributeController) summary(mut ctx OpenApiNamedAttributeContext) veb.Result {
	return ctx.text('summary')
}

@[veb.OpenApiOperationId(value: 'operationIdNamedField')]
@['/operation-id'; post]
fn (app &OpenApiNamedAttributeController) operation_id(mut ctx OpenApiNamedAttributeContext) veb.Result {
	return ctx.text('operation id')
}

@[veb.OpenApiSummary(value: 'Both named fields'); veb.OpenApiOperationId(value: 'bothNamedFields')]
@['/both'; post]
fn (app &OpenApiNamedAttributeController) both(mut ctx OpenApiNamedAttributeContext) veb.Result {
	return ctx.text('both')
}

@[veb.OpenApiSummary(value: ''); veb.OpenApiOperationId(value: '')]
@['/empty'; post]
fn (app &OpenApiNamedAttributeController) empty(mut ctx OpenApiNamedAttributeContext) veb.Result {
	return ctx.text('empty')
}

fn named_attribute_api_at(value json2.Any, keys ...string) json2.Any {
	mut result := value
	for key in keys {
		result = result.as_map()[key] or { json2.Any(json2.Null{}) }
	}
	return result
}

fn test_openapi_named_operation_attributes_register_routes() {
	mut app := &OpenApiNamedAttributeRoot{}
	mut controller := &OpenApiNamedAttributeController{}
	app.register_controller[OpenApiNamedAttributeController, OpenApiNamedAttributeContext]('/v1',
		mut controller)!
	mut doc := veb.new_openapi()!
	doc.add_app[OpenApiNamedAttributeRoot, OpenApiNamedAttributeContext](app)!
	raw := json2.decode[json2.Any](doc.json(false)!)!

	summary := named_attribute_api_at(raw, 'paths', '/v1/summary', 'post')
	assert named_attribute_api_at(summary, 'summary').str() == 'Summary named field'
	assert named_attribute_api_at(summary, 'operationId').str().contains('5fsummary_5fpost')

	operation_id := named_attribute_api_at(raw, 'paths', '/v1/operation-id', 'post')
	assert named_attribute_api_at(operation_id, 'summary').str() == 'operation_id'
	assert named_attribute_api_at(operation_id, 'operationId').str() == 'operationIdNamedField'

	both := named_attribute_api_at(raw, 'paths', '/v1/both', 'post')
	assert named_attribute_api_at(both, 'summary').str() == 'Both named fields'
	assert named_attribute_api_at(both, 'operationId').str() == 'bothNamedFields'

	empty := named_attribute_api_at(raw, 'paths', '/v1/empty', 'post')
	assert named_attribute_api_at(empty, 'summary').str() == 'empty'
	assert named_attribute_api_at(empty, 'operationId').str().contains('5fempty_5fpost')
}
