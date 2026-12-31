module veb

import json2
import net.http

struct DescribedApiContext {
	Context
}

struct DescribedApiApp {
	Controller
}

struct DescribedApiChild {}

@[description: 'The root operation.']
fn (app &DescribedApiApp) index(mut ctx DescribedApiContext) Result {
	return ctx.text('root')
}

@['/plain'; get]
fn (app &DescribedApiApp) plain(mut ctx DescribedApiContext) Result {
	return ctx.text('plain')
}

@[description: r'C:\items']
@['/raw'; get]
fn (app &DescribedApiApp) raw_description(mut ctx DescribedApiContext) Result {
	return ctx.text('raw')
}

@[description: '"Create" an item: first line.\nSecond line.']
@['/items'; get; post; host: 'api.example.com'; OpenApi('items_metadata')]
fn (app &DescribedApiChild) items(mut ctx DescribedApiContext) !Result {
	return ctx.text('items')
}

fn (app &DescribedApiChild) items_metadata(mut handler OpenApiHandler) ! {
	handler.response[string]()!
}

fn described_api() !&DescribedApiApp {
	mut app := &DescribedApiApp{}
	mut child := &DescribedApiChild{}
	app.register_controller[DescribedApiChild, DescribedApiContext]('/v1', mut child)!
	return app
}

fn description_operation(doc OpenApiDocument, path string, method string) map[string]json2.Any {
	return doc.paths[path][method]
}

const described_index_paths = ['/', '/index']!
const item_operation_names = ['get', 'post']!
const item_request_methods = [http.Method.get, .post]!

fn test_openapi_handler_descriptions_follow_mounts_and_index_aliases() {
	mut app := described_api()!
	routes := route_info[DescribedApiApp, DescribedApiContext](app)!
	assert routes.len == 5
	for route in routes {
		match route.path {
			'/', '/index' {
				assert route.description == 'The root operation.'
			}
			'/plain' {
				assert route.description == ''
			}
			'/raw' {
				assert route.description == r'C:\items'
			}
			'/v1/items' {
				assert route.description == '"Create" an item: first line.\nSecond line.'
				assert route.methods == [http.Method.get, .post]
				assert route.host == 'api.example.com'
			}
			else {
				assert false, 'unexpected route ${route.path}'
			}
		}
	}
	mut doc := new_openapi(title: 'Handler descriptions')!
	doc.add_app[DescribedApiApp, DescribedApiContext](app)!
	for path in described_index_paths {
		assert description_operation(doc, path, 'get')['description']!.str() == 'The root operation.'
	}
	for method in item_operation_names {
		operation := description_operation(doc, '/v1/items', method)
		assert operation['description']!.str() == '"Create" an item: first line.\nSecond line.'
		assert operation['x-veb-host']!.str() == 'api.example.com'
		response := operation['responses']!.as_map()['200']!.as_map()
		schema := response['content']!.as_map()['application/json']!.as_map()['schema']!.as_map()
		assert schema['type']!.str() == 'string'
	}
	assert 'description' !in description_operation(doc, '/plain', 'get')
	assert description_operation(doc, '/raw', 'get')['description']!.str() == r'C:\items'
	raw := json2.decode[json2.Any](doc.json(false)!)!
	paths := raw.as_map()['paths']!.as_map()
	get := paths['/v1/items']!.as_map()['get']!.as_map()
	assert get['description']!.str() == '"Create" an item: first line.\nSecond line.'
	for method in item_request_methods {
		response := render_request[DescribedApiApp, DescribedApiContext](mut app, http.Request{
			method: method
			url:    '/v1/items'
			header: http.new_header(key: .host, value: 'api.example.com')
		})!
		assert response.res.body == 'items'
	}
}

struct MethodInputsApp {}

@['/rename'; put; patch; delete; head; options; trace]
fn (app &MethodInputsApp) rename(mut ctx DescribedApiContext, name string) Result {
	return ctx.text(name)
}

fn test_openapi_handler_parameters_follow_method_binding() {
	app := &MethodInputsApp{}
	mut doc := new_openapi()!
	doc.add_app[MethodInputsApp, DescribedApiContext](app)!
	for method in ['put', 'patch'] {
		op := description_operation(doc, '/rename', method)
		assert op['parameters']!.as_array().len == 0
		content := op['requestBody']!.as_map()['content']!.as_map()
		schema := content['application/json']!.as_map()['schema']!.as_map()
		assert schema['properties']!.as_map()['name']!.as_map()['type']!.str() == 'string'
	}
	for method in ['delete', 'head', 'options', 'trace'] {
		op := description_operation(doc, '/rename', method)
		assert 'requestBody' !in op
		params := op['parameters']!.as_array()
		assert params.len == 1
		assert params[0].as_map()['name']!.str() == 'name'
		assert params[0].as_map()['in']!.str() == 'query'
	}
}

fn test_openapi_explicit_description_overrides_one_operation() {
	app := described_api()!
	mut doc := new_openapi(title: 'Description overrides')!
	doc.add_app[DescribedApiApp, DescribedApiContext](app)!
	doc.operation('/v1/items', .post, description: 'An explicit description.')!
	assert description_operation(doc, '/v1/items', 'post')['description']!.str() == 'An explicit description.'
	assert description_operation(doc, '/v1/items', 'get')['description']!.str() == '"Create" an item: first line.\nSecond line.'
	doc.operation('/v1/items', .get, summary: 'List items')!
	assert description_operation(doc, '/v1/items', 'get')['description']!.str() == '"Create" an item: first line.\nSecond line.'
}

fn test_route_description_preserves_routing_attributes_and_quoted_text() {
	attrs := ['description: \'"quoted"\'', '/items', 'post', 'host: Example.COM', 'unsafe']
	methods, path, host := parse_attrs('items', attrs)!
	assert methods == [http.Method.post]
	assert path == '/items'
	assert host == 'example.com'
	assert route_description(attrs) == '"quoted"'
	for text in ['"quoted"', '  padded  ', "r'raw'"] {
		typed := [VAttribute{
			name:    'description'
			arg:     text
			has_arg: true
		}]
		assert route_description(route_attrs_strings(typed)) == text
	}
	assert route_description(['description: "A description"']) == 'A description'
	assert route_description(["description: r'C:\\items'"]) == r'C:\items'
	assert route_description(['description: ']) == ''
	assert route_description([]) == ''
}

// The route table prints itself as an OpenAPI document.
//
// API clients are generated from documents, and documents rot because they
// are written separately from the routes they describe. `openapi_json` reads
// the same `generate_routes` output the dispatcher reads, so the two cannot
// disagree: adding a route or a parameter changes the document, deleting one
// removes it. These tests pin the exact bytes.

struct OApiApp {}

struct OApiContext {
	Context
}

@['/']
fn (app &OApiApp) index(mut ctx OApiContext) Result {
	return ctx.text('home')
}

@['/user/:id'; get; post]
fn (app &OApiApp) user(mut ctx OApiContext, id int) Result {
	return ctx.text('user ${id}')
}

@['/files/:path...']
fn (app &OApiApp) files(mut ctx OApiContext, path string) Result {
	return ctx.text(path)
}

fn oapi_spec() string {
	app := OApiApp{}
	return openapi_json[OApiApp, OApiContext](app, 'Shop API', '1.0.0') or {
		assert false, 'openapi_json failed: ${err}'
		return ''
	}
}

fn test_openapi_document_has_version_and_info() {
	spec := oapi_spec()
	assert spec.starts_with('{"openapi":"3.0.0","info":{"title":"Shop API","version":"1.0.0"},"paths":{')
	assert spec.ends_with('}}')
}

fn test_openapi_document_lists_a_static_route() {
	spec := oapi_spec()
	assert spec.contains('"/":{"get":{"parameters":[],"responses":{"200":{"description":"OK"}}}}')
}

fn test_openapi_document_lists_each_method_and_the_path_parameter() {
	spec := oapi_spec()
	assert spec.contains('"/user/{id}":{"get":{"parameters":[{"name":"id","in":"path","required":true,"schema":{"type":"string"}}]')
	assert spec.contains('"post":{"parameters":[{"name":"id","in":"path","required":true,"schema":{"type":"string"}}]')
}

fn test_openapi_document_renders_a_variadic_tail_as_a_path_parameter() {
	spec := oapi_spec()
	assert spec.contains('"/files/{path}":{"get":{"parameters":[{"name":"path","in":"path","required":true')
}

struct OApiDocument {
	openapi string
	paths   map[string]map[string]OApiOperation
}

struct OApiOperation {
	responses map[string]OApiResponse
}

struct OApiResponse {
	description string
}

fn test_openapi_document_is_valid_json() {
	spec := oapi_spec()
	doc := json2.decode[OApiDocument](spec) or {
		assert false, 'openapi document does not decode: ${err}'
		return
	}
	assert doc.openapi == '3.0.0'
	assert '/' in doc.paths
	assert '/user/{id}' in doc.paths
	assert '/files/{path}' in doc.paths
	user_ops := doc.paths['/user/{id}']
	assert 'get' in user_ops
	assert 'post' in user_ops
	assert user_ops['get'].responses['200'].description == 'OK'
}

struct OApiMergeApp {}

struct OApiMergeContext {
	Context
}

@['/users'; get]
fn (app &OApiMergeApp) list_users(mut ctx OApiMergeContext) Result {
	return ctx.text('list')
}

@['/users'; post]
fn (app &OApiMergeApp) create_user(mut ctx OApiMergeContext) Result {
	return ctx.text('create')
}

fn test_openapi_document_merges_handlers_sharing_a_path() {
	app := OApiMergeApp{}
	spec := openapi_json[OApiMergeApp, OApiMergeContext](app, 'Shop API', '1.0.0') or {
		assert false, 'openapi_json failed: ${err}'
		return
	}
	doc := json2.decode[OApiDocument](spec) or {
		assert false, 'openapi document does not decode: ${err}'
		return
	}
	assert '/users' in doc.paths
	users_ops := doc.paths['/users']
	assert 'get' in users_ops
	assert 'post' in users_ops
}

struct DeclarativeTagContext {
	Context
}

struct DeclarativeTagRoot {
	Controller
}

struct DeclarativeTagDomain {
	Controller
}

@[OpenApiControllerTag('base.currency', 'Currencies', 'base')]
struct DeclarativeCurrency {}

struct DeclarativeLanguage {}

@[OpenApiControllerTag('shared', '', '')]
struct DeclarativeSharedTags {}

struct DeclarativeUnannotated {}

@[OpenApiControllerTag('ignored', '', '')]
struct DeclarativeUnregistered {}

@['/currencies'; get]
fn (app &DeclarativeCurrency) currencies(mut ctx DeclarativeTagContext) Result {
	return ctx.text('currencies')
}

$if declarative_currency_extra ? {
	@['/currencies/extra'; get]
	fn (app &DeclarativeCurrency) extra(mut ctx DeclarativeTagContext) Result {
		return ctx.text('extra')
	}
}

@['/languages'; get]
fn (app &DeclarativeLanguage) languages(mut ctx DeclarativeTagContext) Result {
	return ctx.text('languages')
}

// Helpers beside a tag provider may return anything, including a bare `!`.
fn (app &DeclarativeLanguage) validate_language() ! {}

@[OpenApiTagProvider]
fn (app &DeclarativeLanguage) openapi_tags() []OpenApiTagConfig {
	return [
		OpenApiTagConfig{
			name:    'base.language'
			summary: 'Languages'
			parent:  'base'
		},
		OpenApiTagConfig{
			name: 'shared'
		},
	]
}

@['/shared'; get]
fn (app &DeclarativeSharedTags) shared(mut ctx DeclarativeTagContext) Result {
	return ctx.text('shared')
}

@['/plain'; get]
fn (app &DeclarativeUnannotated) plain(mut ctx DeclarativeTagContext) Result {
	return ctx.text('plain')
}

@['/ignored'; get]
fn (app &DeclarativeUnregistered) ignored(mut ctx DeclarativeTagContext) Result {
	return ctx.text('ignored')
}

fn declarative_tag_app() !&DeclarativeTagRoot {
	mut app := &DeclarativeTagRoot{}
	mut domain := &DeclarativeTagDomain{}
	domain.register_openapi_tag_group(OpenApiTagGroup{
		name:        'base'
		summary:     'Base data'
		description: 'Currencies and languages.'
	})
	app.register_openapi_tag_group(OpenApiTagGroup{
		name:    'empty'
		summary: 'Reserved for future controllers'
	})
	app.register_openapi_tag_group(OpenApiTagGroup{
		name:    'empty'
		summary: 'Reserved for future controllers'
	})
	mut currency_one := &DeclarativeCurrency{}
	mut currency_two := &DeclarativeCurrency{}
	mut languages := &DeclarativeLanguage{}
	mut shared := &DeclarativeSharedTags{}
	domain.register_controller[DeclarativeCurrency, DeclarativeTagContext]('/v1', mut currency_one)!
	domain.register_controller[DeclarativeCurrency, DeclarativeTagContext]('/v2', mut currency_two)!
	domain.register_controller[DeclarativeLanguage, DeclarativeTagContext]('/languages', mut languages)!
	domain.register_controller[DeclarativeSharedTags, DeclarativeTagContext]('/shared', mut shared)!
	app.register_controller[DeclarativeTagDomain, DeclarativeTagContext]('/base', mut domain)!
	mut plain := &DeclarativeUnannotated{}
	app.register_controller[DeclarativeUnannotated, DeclarativeTagContext]('/plain', mut plain)!
	return app
}

fn declarative_api_at(value json2.Any, keys ...string) json2.Any {
	mut result := value
	for key in keys {
		result = result.as_map()[key] or { json2.Any(json2.Null{}) }
	}
	return result
}

fn declarative_tag_names(raw json2.Any) []string {
	return declarative_api_at(raw, 'tags').as_array().map(declarative_api_at(it, 'name').str())
}

const currency_mount_prefixes = ['/base/v1', '/base/v2']!
const controller_tag_paths = ['/base/shared/shared', '/plain/plain']!
const expected_group_tags = ['base', 'base.currency', 'base.language', 'empty']!

fn test_openapi_collects_route_groups_and_controller_tag_metadata() {
	app := declarative_tag_app()!
	mut doc := new_openapi(
		openapi_version: '3.2.0'
		tag_definitions: [
			OpenApiTagConfig{
				name:        'audit'
				summary:     'Audit'
				controllers: [typeof(DeclarativeLanguage{}).name]
			},
		]
	)!
	doc.add_app[DeclarativeTagRoot, DeclarativeTagContext](app)!
	raw := json2.decode[json2.Any](doc.json(false)!)!
	names := declarative_tag_names(raw)
	assert names.contains('base')
	assert names.contains('empty')
	assert names.contains('base.currency')
	assert names.contains('base.language')
	assert names.contains('shared')
	assert names.contains('audit')
	assert 'ignored' !in names
	assert names.index('base') < names.index('base.currency')
	assert names.index('base') < names.index('base.language')

	for prefix in currency_mount_prefixes {
		assert declarative_api_at(raw, 'paths', prefix + '/currencies', 'get', 'tags').as_array().map(it.str()) == [
			'base.currency',
		]
	}
	assert declarative_api_at(raw, 'paths', '/base/languages/languages', 'get', 'tags').as_array().map(it.str()) == [
		'audit',
		'base.language',
		'shared',
	]
	for path in controller_tag_paths {
		assert declarative_api_at(raw, 'paths', path, 'get', 'tags').as_array().map(it.str()) == if path != '/plain/plain' {
			['shared']
		} else {
			[typeof(DeclarativeUnannotated{}).name]
		}
	}
	assert '/ignored/ignored' !in declarative_api_at(raw, 'paths').as_map()
	for name in expected_group_tags {
		tag := declarative_api_at(raw, 'tags').as_array().filter(declarative_api_at(it, 'name').str() == name)[0]
		if name == 'base.currency' {
			assert declarative_api_at(tag, 'parent').str() == 'base'
			assert declarative_api_at(tag, 'summary').str() == 'Currencies'
		} else if name == 'base.language' {
			assert declarative_api_at(tag, 'parent').str() == 'base'
			assert declarative_api_at(tag, 'summary').str() == 'Languages'
		} else {
			assert declarative_api_at(tag, 'name').str() == name
		}
	}
	shared_tag := declarative_api_at(raw, 'tags').as_array().filter(declarative_api_at(it, 'name').str() == 'shared')[0]
	assert declarative_api_at(shared_tag, 'name').str() == 'shared'
	assert 'parent' !in shared_tag.as_map()
	currency_tag := doc.automatic_tags['base.currency'] or { panic('missing currency tag') }
	assert currency_tag.config.controllers == [typeof(DeclarativeCurrency{}).name]
	shared_controllers := (doc.automatic_tags['shared'] or { panic('missing shared tag') }).config.controllers
	assert shared_controllers.len == 2
	assert doc.json(false)! == doc.json(false)!
}

struct DeclarativeConflictRoot {
	Controller
}

@[OpenApiControllerTag('same', 'First', '')]
struct DeclarativeConflictFirst {}

@[OpenApiControllerTag('same', 'Second', '')]
struct DeclarativeConflictSecond {}

@['/first'; get]
fn (app &DeclarativeConflictFirst) first(mut ctx DeclarativeTagContext) Result {
	return ctx.text('first')
}

@['/second'; get]
fn (app &DeclarativeConflictSecond) second(mut ctx DeclarativeTagContext) Result {
	return ctx.text('second')
}

fn test_openapi_automatic_tag_validation() {
	mut conflict := &DeclarativeConflictRoot{}
	mut first := &DeclarativeConflictFirst{}
	mut second := &DeclarativeConflictSecond{}
	conflict.register_controller[DeclarativeConflictFirst, DeclarativeTagContext]('/first',
		mut first)!
	conflict.register_controller[DeclarativeConflictSecond, DeclarativeTagContext]('/second',
		mut second)!
	mut doc := new_openapi(openapi_version: '3.2.0')!
	if _ := doc.add_app[DeclarativeConflictRoot, DeclarativeTagContext](conflict) {
		assert false, 'conflicting automatic tag definitions must be rejected'
	}

	mut missing_parent := &DeclarativeTagRoot{}
	missing_parent.register_openapi_tag_group(OpenApiTagGroup{
		name:   'child'
		parent: 'missing'
	})
	mut missing_doc := new_openapi(openapi_version: '3.2.0')!
	if _ := missing_doc.add_app[DeclarativeTagRoot, DeclarativeTagContext](missing_parent) {
		assert false, 'a missing automatic tag parent must be rejected'
	}

	mut cycle := &DeclarativeTagRoot{}
	cycle.register_openapi_tag_group(OpenApiTagGroup{
		name:   'a'
		parent: 'b'
	})
	cycle.register_openapi_tag_group(OpenApiTagGroup{
		name:   'b'
		parent: 'a'
	})
	mut cycle_doc := new_openapi(openapi_version: '3.2.0')!
	if _ := cycle_doc.add_app[DeclarativeTagRoot, DeclarativeTagContext](cycle) {
		assert false, 'automatic tag parent cycles must be rejected'
	}

	mut version_doc := new_openapi()!
	if _ := version_doc.add_app[DeclarativeTagRoot, DeclarativeTagContext](declarative_tag_app()!) {
		assert false, 'automatic hierarchical tags require OpenAPI 3.2'
	}
}

struct DeclarativeMetadataRequest {
	name string
}

struct DeclarativeMetadataResponse {
	id int
}

struct DeclarativeMetadataRoot {
	Controller
}

struct DeclarativeMetadataController {}

@[OpenApiControllerMetadata]
fn (app &DeclarativeMetadataController) openapi_metadata(mut operation OpenApiHandler) ! {
	match operation.handler_name {
		'create_item' {
			operation.request[DeclarativeMetadataRequest]()!
			operation.response[DeclarativeMetadataResponse](status: 201)!
		}
		'list_items' {
			operation.operation(
				summary:      'List items'
				operation_id: 'listItems_${operation.path.trim('/').replace('/', '_')}_${operation.method.str().to_lower()}'
			)!
		}
		else {}
	}
}

@['/items'; post; put]
fn (app &DeclarativeMetadataController) create_item(mut ctx DeclarativeTagContext) Result {
	return ctx.text('created')
}

@['/items'; get]
fn (app &DeclarativeMetadataController) list_items(mut ctx DeclarativeTagContext) Result {
	return ctx.text('items')
}

$if declarative_metadata_extra ? {
	@['/extra'; get]
	fn (app &DeclarativeMetadataController) extra(mut ctx DeclarativeTagContext) Result {
		return ctx.text('extra')
	}
}

@[OpenApiSummary('Create named item')]
@['/named'; post]
fn (app &DeclarativeMetadataController) create_named(mut ctx DeclarativeTagContext) Result {
	return ctx.text('named')
}

@['/generated'; get]
fn (app &DeclarativeMetadataController) generated(mut ctx DeclarativeTagContext) Result {
	return ctx.text('generated')
}

const metadata_mount_prefixes = ['/v1', '/v2']!
const metadata_item_verbs = ['post', 'put']!

fn test_openapi_shared_controller_metadata_follows_routes_and_mounts() {
	mut app := &DeclarativeMetadataRoot{}
	mut first := &DeclarativeMetadataController{}
	mut second := &DeclarativeMetadataController{}
	app.register_controller[DeclarativeMetadataController, DeclarativeTagContext]('/v1', mut first)!
	app.register_controller[DeclarativeMetadataController, DeclarativeTagContext]('/v2', mut second)!
	mut doc := new_openapi(title: 'Declarative metadata')!
	doc.add_app[DeclarativeMetadataRoot, DeclarativeTagContext](app)!
	raw := json2.decode[json2.Any](doc.json(false)!)!
	for prefix in metadata_mount_prefixes {
		for verb in metadata_item_verbs {
			operation := declarative_api_at(raw, 'paths', prefix + '/items', verb)
			assert declarative_api_at(operation, 'requestBody', 'content', 'application/json',
				'schema', '$ref').str().ends_with('DeclarativeMetadataRequest')
			assert declarative_api_at(operation, 'responses', '201', 'content',
				'application/json', 'schema', '$ref').str().ends_with('DeclarativeMetadataResponse')
		}
		items := declarative_api_at(raw, 'paths', prefix + '/items', 'get')
		assert declarative_api_at(items, 'summary').str() == 'List items'
		assert declarative_api_at(items, 'operationId').str() == 'listItems_${prefix.trim('/').replace('/', '_')}_items_get'
		named := declarative_api_at(raw, 'paths', prefix + '/named', 'post')
		assert declarative_api_at(named, 'summary').str() == 'Create named item'
		assert declarative_api_at(named, 'operationId').str().contains('5fcreate_5fnamed_5fpost')
		generated := declarative_api_at(raw, 'paths', prefix + '/generated', 'get')
		assert declarative_api_at(generated, 'summary').str() == 'generated'
		assert declarative_api_at(generated, 'operationId').str().contains('5fgenerated_5fget')
		$if declarative_metadata_extra ? {
			assert prefix + '/extra' in declarative_api_at(raw, 'paths').as_map()
		} $else {
			assert prefix + '/extra' !in declarative_api_at(raw, 'paths').as_map()
		}
	}
	// A central override still runs after add_app and wins for both mounts.
	doc.operation('/v1/named', .post, summary: 'Central override', operation_id: 'centralNamed')!
	doc.operation('/v2/named', .post, summary: 'Central override', operation_id: 'centralNamed2')!
	overridden := json2.decode[json2.Any](doc.json(false)!)!
	assert declarative_api_at(overridden, 'paths', '/v1/named', 'post', 'summary').str() == 'Central override'
	assert declarative_api_at(overridden, 'paths', '/v1/named', 'post', 'operationId').str() == 'centralNamed'
}

struct DeclarativeNamedMetadataRoot {
	Controller
}

struct DeclarativeNamedMetadataController {}

@[OpenApiSummary('Custom summary'); OpenApiOperationId('customOperation')]
@['/custom'; post]
fn (app &DeclarativeNamedMetadataController) custom(mut ctx DeclarativeTagContext) Result {
	return ctx.text('custom')
}

@[OpenApiSummary(''); OpenApiOperationId('')]
@['/empty'; post]
fn (app &DeclarativeNamedMetadataController) empty(mut ctx DeclarativeTagContext) Result {
	return ctx.text('empty')
}

@[OpenApiSummary(value: 'Named field summary'); OpenApiOperationId(value: 'namedFieldOperation')]
@['/named-field'; post]
fn (app &DeclarativeNamedMetadataController) named_field(mut ctx DeclarativeTagContext) Result {
	return ctx.text('named field')
}

fn test_openapi_declarative_operation_metadata_overrides_generated_defaults() {
	mut app := &DeclarativeNamedMetadataRoot{}
	mut controller := &DeclarativeNamedMetadataController{}
	app.register_controller[DeclarativeNamedMetadataController, DeclarativeTagContext]('/v1',
		mut controller)!
	mut doc := new_openapi()!
	doc.add_app[DeclarativeNamedMetadataRoot, DeclarativeTagContext](app)!
	raw := json2.decode[json2.Any](doc.json(false)!)!
	custom := declarative_api_at(raw, 'paths', '/v1/custom', 'post')
	assert declarative_api_at(custom, 'summary').str() == 'Custom summary'
	assert declarative_api_at(custom, 'operationId').str() == 'customOperation'
	empty := declarative_api_at(raw, 'paths', '/v1/empty', 'post')
	assert declarative_api_at(empty, 'summary').str() == 'empty'
	assert declarative_api_at(empty, 'operationId').str().contains('5fempty_5fpost')
	named_field := declarative_api_at(raw, 'paths', '/v1/named-field', 'post')
	assert declarative_api_at(named_field, 'summary').str() == 'Named field summary'
	assert declarative_api_at(named_field, 'operationId').str() == 'namedFieldOperation'
}

struct DeclarativeDuplicateIdRoot {
	Controller
}

struct DeclarativeDuplicateIdController {}

@[OpenApiOperationId('duplicateOperation')]
@['/items'; post; put]
fn (app &DeclarativeDuplicateIdController) duplicate(mut ctx DeclarativeTagContext) Result {
	return ctx.text('duplicate')
}

fn test_openapi_declarative_operation_ids_are_validated_at_render_time() {
	mut app := &DeclarativeDuplicateIdRoot{}
	mut controller := &DeclarativeDuplicateIdController{}
	app.register_controller[DeclarativeDuplicateIdController, DeclarativeTagContext]('/v1',
		mut controller)!
	mut doc := new_openapi()!
	doc.add_app[DeclarativeDuplicateIdRoot, DeclarativeTagContext](app)!
	if _ := doc.json(false) {
		assert false, 'duplicate explicit operation IDs must be rejected while rendering'
	}
}

struct DeclarativeMultipleMetadataController {}

@[OpenApiControllerMetadata]
fn (app &DeclarativeMultipleMetadataController) first_metadata(mut operation OpenApiHandler) ! {
	_ = operation.handler_name
}

@[OpenApiControllerMetadata]
fn (app &DeclarativeMultipleMetadataController) second_metadata(mut operation OpenApiHandler) ! {
	_ = operation.handler_name
}

@['/multiple'; get]
fn (app &DeclarativeMultipleMetadataController) multiple(mut ctx DeclarativeTagContext) Result {
	return ctx.text('multiple')
}

fn test_openapi_rejects_multiple_shared_metadata_methods() {
	mut doc := new_openapi()!
	app := &DeclarativeMultipleMetadataController{}
	if _ := doc.add_app[DeclarativeMultipleMetadataController, DeclarativeTagContext](app) {
		assert false, 'multiple shared metadata methods must be rejected'
	}
}

struct HostApiApp {}

@['/info'; host: 'a.test']
fn (app &HostApiApp) info_a(mut ctx DescribedApiContext) Result {
	return ctx.text('a')
}

@['/info'; host: 'b.test']
fn (app &HostApiApp) info_b(mut ctx DescribedApiContext) Result {
	return ctx.text('b')
}

struct DuplicateHostApiApp {}

@['/info'; host: 'b.test']
fn (app &DuplicateHostApiApp) repeated(mut ctx DescribedApiContext) Result {
	return ctx.text('duplicate')
}

fn test_openapi_distinguishes_hosts_on_the_same_path() ! {
	app := &HostApiApp{}
	mut doc := new_openapi(title: 'Hosts')!
	doc.add_app[HostApiApp, DescribedApiContext](app)!
	raw := json2.decode[json2.Any](doc.json(false)!)!
	op := raw.as_map()['paths']!.as_map()['/info']!.as_map()['get']!.as_map()
	assert op['x-veb-host']!.str() == 'a.test'
	assert op['summary']!.str() == 'info_a'
	assert op['x-veb-additional-hosts']!.as_array().map(it.str()) == ['b.test']
	doc.add_app[DuplicateHostApiApp, DescribedApiContext](&DuplicateHostApiApp{}) or {
		assert err.msg() == 'duplicate OpenAPI operation: GET /info'
		return
	}
	assert false, 'same-host duplicates must fail'
}
