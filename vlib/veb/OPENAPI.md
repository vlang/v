# Typed OpenAPI documents

`openapi_json[A, X](app, title, version)!` keeps its existing minimal output. For DTOs,
controllers and authentication contracts, build an `OpenApiDocument` instead:

```v ignore
mut doc := veb.new_openapi(title: 'Users', version: '1.0.0')!
doc.add_app[App, Context](app)!
doc.operation('/users', .post, summary: 'Create a user', tags: ['users'])!
doc.request[CreateUser]('/users', .post)!
doc.response[User]('/users', .post, status: 201)!
doc.write('openapi.json', true)!
```

See [the complete application](../../examples/veb/openapi/main.v). Run it with `--write`
to export a document, or without arguments to serve `/openapi.json` and the sample API.

## Routes and metadata

`route_info[A, X](app)!` exposes the dispatcher metadata, including recursively mounted
controllers, selected compile-time routes, methods, typed parameters and host restrictions.
Controller metadata is captured when registered, just like dispatcher routes. Register all
nested controllers before registering their parent. Paths are normalized and `:id` and
`:path...` become OpenAPI templates. Variadic parameters retain `x-veb-variadic`; host
restrictions appear as `x-veb-host`. When distinct explicit hosts share a path and method,
the first route supplies the operation and its metadata. The operation lists the remaining
host names in `x-veb-additional-hosts`. Their metadata callbacks do not run. Repeating a host
or combining a host-specific route with an unrestricted route still returns a duplicate error.
Index handlers include the dispatcher's implicit `/` alias, including controller mount roots.
Path parameter types follow dispatcher argument order, even when placeholder names differ.
Static handler arguments become query parameters for GET, DELETE, HEAD, OPTIONS and TRACE.
For POST, PUT and PATCH they become object properties in JSON, URL-encoded and multipart
request bodies. An explicit `request[T]` call can replace the generated body. Parameter schemas
retain integer widths for every V integer type.
`RouteInfo.parameter_schemas` contains these schemas; `parameter_required` follows the dispatcher's
missing-value checks for `int` and `bool`, independently of the declared schema type.
Methods outside OpenAPI's GET, PUT, POST, DELETE, OPTIONS, HEAD, PATCH and TRACE operation keys
return an error.

Applications serving a previously generated document can build with
`-d veb_skip_route_metadata` to skip capturing controller metadata. Controller routes then
do not appear in `route_info` or generated OpenAPI documents; root application routes still
appear. Generate the document without this flag. Controller dispatch, nested mounts, host
restrictions and middleware continue to work with the flag enabled.

Use `operation(path, method, ...)` for summaries, multiline descriptions, tags, explicit
operation IDs, path schemas and additional parameter objects. Generated IDs include the
controller, handler, method and path, escaping punctuation as hexadecimal bytes so distinct
mount paths retain distinct IDs. Output rejects duplicate IDs. Structured metadata
replaces application-specific source-comment parsing: migrate each `@summary`,
`@description`, `@tag` and `@security` into `OpenApiOperation`, and each `@response` into
`response[T]` or `raw_response`. Source comments and decorative dividers are never parsed.

Attach `@[description: 'Create an item.']` to a handler to include its description in
`RouteInfo.description` and every operation generated for that handler by `add_app`.
Descriptions also follow controller mounts and implicit index aliases. An explicit
`operation(path, method, description: '...')` call overrides the handler description for
that operation. Handlers without descriptions omit the OpenAPI `description` property.

```v ignore
@[description: 'Create an item.']
@['/items'; post]
pub fn (app &App) create_item(mut ctx Context) veb.Result {
	return ctx.text('created')
}
```

Declare operation names next to a handler with `OpenApiSummary` and
`OpenApiOperationId`. Both attributes are optional and retain the generated default when
their value is empty:

```v ignore
@[
    '/items'; post;
    veb.OpenApiSummary('Create item');
    veb.OpenApiOperationId('createItem')
]
pub fn (app &Items) create_item(mut ctx Context) veb.Result {
    return ctx.text('created')
}
```

The values apply to every HTTP method and mount of that handler. An explicitly supplied
operation ID is not rewritten, so mounting the same handler at multiple paths, or exposing
multiple methods from it, can produce duplicates. Rendering rejects duplicate IDs; use a
central `doc.operation()` override when each mounted operation needs a distinct ID.

## Typed metadata beside handlers

Use `@[veb.OpenApiControllerMetadata]` on one controller-wide metadata method to share typed request
and response declarations across many handlers:

```v ignore
struct Items {}

@[veb.OpenApiControllerMetadata]
fn (app &Items) openapi_metadata(mut operation veb.OpenApiHandler) ! {
    match operation.handler_name {
        'create_item' {
            operation.request[CreateItem]()!
            operation.response[Item](status: 201)!
            operation.response[ApiError](status: 422)!
        }
        'list_items' {
            operation.operation(
                summary: 'List items'
                operation_id: 'listItems_' +
                    operation.path.trim('/').replace('/', '_') + '_' +
                    operation.method.str().to_lower()
            )!
        }
        else {}
    }
}
```

The method receives every operation emitted by that controller, including each mounted path and
HTTP method. `OpenApiHandler.handler_name`, `.path` and `.method` identify the current operation.
DTO generic calls remain compile-time checked, and handlers without a matching branch retain
the generic operation. A controller may declare only one such method.

For metadata that applies to only one handler, link a typed companion with
`veb.OpenApi('method_name')`. The companion method
receives the operation already resolved to its mounted path and HTTP method:

```v ignore
@['/items'; post; veb.OpenApi('create_metadata')]
pub fn (app &Items) create(mut ctx Context) veb.Result {
    // Decode CreateItem and return the application's usual response.
    return ctx.text('created')
}

fn (app &Items) create_metadata(mut operation veb.OpenApiHandler) ! {
    operation.request[CreateItem]()!
    operation.response[Item](status: 201)!
    operation.response[ApiError](status: 422)!
}
```

`add_app()` calls the companion for each documented method and mount, without invoking the
handler. Companion methods must have an immutable receiver, one mutable `veb.OpenApiHandler`
parameter, and return `!`. They may be private, and their ordinary generic calls keep DTO types
checked by the compiler. Module-qualified types, shared DTOs and all existing schema reflection
work here, including nested DTOs, optional fields, JSON names, maps, arrays, enums and sums.
V attributes currently carry scalar metadata rather than type arguments, so the handler links
to this typed companion instead of naming DTO types in attribute strings.

Use `request[T]` with no options for a JSON body on POST/PUT/PATCH. GET/DELETE/HEAD use query
fields only when the DTO is a struct and every field is a top-level `string`, `int` or `bool`;
all other DTOs default to a JSON body so fields are not silently omitted. This is a compatibility
change for existing implicit GET/DELETE/HEAD requests: complex DTOs now emit a `requestBody`
instead of documenting only their scalar fields as query parameters. Pass `query: true` to retain
the old query-parameter shape. An explicit `query` value otherwise overrides this selection.
`response[T]` supports multiple status codes and inherits `success_field` for successful
responses. `raw_response` supports full custom envelopes. Registering explicit
`doc.request`, `doc.response` or `doc.raw_response` after `add_app()` overrides the corresponding
reflected body or response; query fields with the same name are replaced. Handlers without an
`OpenApi` attribute keep the existing defaults.
Conditional compilation and nested controller mounting follow the dispatcher's route metadata.
If shared and handler-specific metadata are both present, the shared method runs first and
the handler-specific companion can apply a narrower override. Calls made directly on the
document after `add_app()` still take final precedence.

To migrate a centralized metadata block, move each route's `request` and `response` calls into
its companion, remove their path and HTTP method arguments, and add the handler attribute.
Only `add_app()` remains in the document setup, avoiding duplicated mount and path strings.

## Requests and schemas

`request[T]` documents a required JSON body for POST, PUT and PATCH. An implicit GET, DELETE
or HEAD request uses query parameters only for a scalar-only struct DTO, as described above;
other DTOs use a JSON body. Set `query`, `required`, `description` or `media_type` explicitly
to override this. Call it for both locations when a handler binds a query and a body.
Query parameters follow `Context.bind`: scalar `string`, `int` and `bool` fields use their V
names, ignoring JSON renames, and only `required` attributes make parameters required.

`schema[T]()` registers referenced component schemas recursively. Reflection handles
primitives, integer widths, floats, timestamps, options, arrays, maps, enums, sum types
and named structs. `json2.Any` permits any JSON value. Recursive structs and sums use references.
Named structs and sums return a component reference on their first use too, so subsequent
`custom_schema` overrides also apply to existing fields and responses. Unsigned 64-bit integers
use a nonnegative integer schema without the signed `int64` format.
JSON field renames, `json: '-'` and `skip` are honored. Embedded fields are flattened with
the same collision prefixes as `json2`. Enum schemas honor member JSON names and
`json_as_number`. Struct sum variants include their required `_type` discriminator.
Time variants use a tagged object with Unix seconds in `value`. Absent option variants use an
empty object, matching `json2`. Untagged sum variants and duplicate short type tags use `anyOf`
because their JSON representations can overlap.
Nonoptional fields are required unless marked `omitempty` or holding a pointer, which `json2`
can omit. Optional fields are omitted from `required` unless marked `required` or `json_null`;
`omitempty` can still omit them. Set `nullable_options` to allow null for options, including
referenced structs and sums. `json_null` fields allow null independently of that setting.
Pointer schemas always allow null, including response values and array or map elements.
OpenAPI 3.0.x uses `nullable: true`; 3.2.x uses a JSON Schema `anyOf` with a `type: null`
branch, retaining the non-null branch's references and enum constraints.

Types with a custom `json2.JsonEncoder` or `json2.Encodable` implementation use an unconstrained
named component, since their methods can emit any JSON shape. Supply `custom_schema` for a precise
contract; reflection does not inspect encoder implementation details. Struct variants inside sums
use json2's separate sum context: reflected fields plus `_type`, bypassing custom hooks. Their
inline schemas avoid discriminator mappings to the custom top-level component.

Field attributes `description: '...'` and `example: '...'` supply schema metadata. Examples
are decoded as JSON, including objects and arrays; invalid JSON becomes a string example.
Validation attributes understood by `ctx.bind` are reflected as well: string `min`/`max` become
`minLength`/`maxLength`, and signed and unsigned integer `min`/`max` become `minimum`/`maximum`.
A `required` string query parameter gets `minLength: 1`, or its larger `min`. Component schemas
do not derive `minLength` from `required`, because responses and bodies decoded without
`ctx.bind` may hold an empty string. `email` sets `format: 'email'` only when `minLength` is
positive, because that format would forbid an allowed empty string. `ctx.bind` itself only checks
for a `local@domain.tld` shape, which is looser than a strict `format: 'email'` validator.
Option fields, fields with an alias type, fields flattened from embedded structs, and fields
that are neither strings nor integers are skipped because `ctx.bind` does not validate them.
`ctx.bind[T]()` checks only the direct fields of `T`. A component schema describes the
constraints declared on its own struct, also where that struct is nested in another DTO or is an
array element; `ctx.bind` does not check those nested values.
Use `@[example: '"true"']` for the string `true`, or `@[example: 'true']` for the boolean.
Default component names use the reflected module-qualified type name. Map these names
with `schema_names` (names allow letters, digits, `.`, `_` and `-`), or call
`custom_schema(name, schema)` to replace a component with a
project-specific schema. `OpenApiSchema` is a map of `json2.Any` values, so validation
constraints and project-specific envelopes do not require new generator APIs.

## Responses and security

`response[T]` accepts a status, description, media type and optional envelope field.
A non-200 success replaces the generated default 200 response. `success_field` wraps only
2xx responses; errors remain direct by default. Set `envelope: ''` to disable a wrapper.
Mark a response DTO with `@[veb.OpenApiDataEnvelope]` to wrap its successful responses in a
top-level `data` field without configuring the document or passing `envelope`. An explicit
`envelope` option takes precedence over the attribute.
For envelopes with additional fields, headers, or empty 204 responses, supply a complete
Response Object through `raw_response`. `error_responses` configures shared response
objects; default 400 and 500 descriptions can be disabled with `default_errors: false`.
`response_descriptions` overrides generated descriptions by status code.
`validation_response: true` adds a default 422 when a request body is documented.

Configure `security_schemes` using OpenAPI Security Scheme Objects. For a bearer token,
use `type: http`, `scheme: bearer`, and optionally `bearerFormat: JWT`. Requirement groups
are maps from scheme names to scope arrays: entries in one map are ANDed, separate maps
are alternatives. `security` sets the document default; `controller_security` overrides it
by reflected controller name. An operation with `security: []map[string][]string{}`
explicitly allows anonymous access. Secured operations receive default 401 and 403
responses unless `security_errors: false`. Undefined scheme names return an error.

## Rendering and serving

The default format is OpenAPI 3.0.3; `openapi_version` accepts 3.0.x and 3.2.x versions.
Configure `title`, `description`, `version`, `tags` and `servers`, or set `version_file`
to read a v.mod manifest. JSON keys are sorted, strings escaped and operation IDs checked.
`json(pretty)!` renders, `write(path, pretty)!` saves, and `serve(mut ctx, pretty)!` sends
an `application/json` response from a veb handler. Viewer integrations can consume the
same endpoint without coupling the generator to a particular UI.


## Public tag hierarchy

Use `tag_definitions` as the public taxonomy instead of exposing internal module paths.
No hierarchy is inferred from module names or URL prefixes: those are implementation details
and may differ from the API domains presented to readers.

```v ignore
mut doc := veb.new_openapi(
    title: 'Shop'
    openapi_version: '3.2.0'
    tag_definitions: [
        veb.OpenApiTagConfig{ name: 'catalog', summary: 'Catalog' },
        veb.OpenApiTagConfig{
            name: 'catalog.items'
            summary: 'Items'
            parent: 'catalog'
            controllers: [typeof(Items{}).name]
        },
    ]
)!
doc.add_app[App, Context](app)!
```

Each definition supports `name`, `summary`, `description`, `parent`, `kind` (default `nav`),
`external_docs` (an OpenAPI External Documentation Object), and `controllers`. A controller
can appear in multiple definitions to give all its operations multiple public tags. Controllers
without a mapping retain their reflected name as a flat tag. Explicit `operation(..., tags: [...])`
overrides the controller mapping; these tags are declared automatically in the document too.
Mounted controller paths and shared controllers use the same mapping regardless of mount prefix.

Names must be nonempty and unique across `tags` and `tag_definitions`. Parents must exist and
parent chains cannot contain cycles. Rendering orders parents before descendants deterministically.
OpenAPI 3.0.x accepts controller mappings and flat descriptions, but rejects parents and omits the
3.2-only `summary` and `kind` fields. Use 3.2.x for native hierarchical tags.

### Automatic route tag collection

Register parent groups beside the route domain that owns them. Parent groups declare hierarchy
but are not added to operation tags:

```v ignore
fn (mut app App) routes_base(mut ctx Context) {
    app.register_openapi_tag_group(veb.OpenApiTagGroup{
        name:        'base'
        summary:     'Base data'
        description: 'Currencies, languages and shared reference data.'
    })
    app.register_controller[Currency, Context]('/base/currency', mut currency, mut ctx)
}
```

Annotate a mounted controller to map all of its operations to one leaf tag:

```v ignore
@[veb.OpenApiControllerTag('base.currency', 'Currencies', 'base')]
pub struct Currency {}
```

Use one `@[veb.OpenApiTagProvider]` method when a controller needs multiple leaves:

```v ignore
@[veb.OpenApiTagProvider]
fn (app &Currency) openapi_tags() []veb.OpenApiTagConfig {
    return [
        veb.OpenApiTagConfig{
            name:    'base.currency'
            summary: 'Currencies'
            parent:  'base'
        },
        veb.OpenApiTagConfig{
            name: 'reference-data'
        },
    ]
}
```

Automatic tags merge with explicit `tag_definitions`. Identical declarations are deduplicated,
the same leaf used by multiple controllers merges their mappings, and conflicting metadata is
rejected. Only controllers reachable from the current route dispatcher and its conditional build
are collected. Repeated mounts do not duplicate controller mappings. Missing parents and cycles
are validation errors, and deterministic rendering keeps parents before descendants.
