module veb

import compress.gzip
import net.http

struct NestedMiddlewareContext {
	Context
}

struct NestedMiddlewareHolder {
	Middleware[NestedMiddlewareContext]
}

@[heap]
struct NestedMiddlewareApp {
	NestedMiddlewareHolder
}

fn nested_middleware_before(mut ctx NestedMiddlewareContext) bool {
	ctx.res.header.set_custom('X-Nested-Before', '1') or { panic(err) }
	return true
}

fn nested_middleware_after(mut ctx NestedMiddlewareContext) bool {
	ctx.res.header.set_custom('X-Nested-After', '1') or { panic(err) }
	return true
}

fn nested_middleware_route_before(mut ctx NestedMiddlewareContext) bool {
	ctx.res.header.set_custom('X-Nested-Route-Before', '1') or { panic(err) }
	return true
}

fn nested_middleware_route_after(mut ctx NestedMiddlewareContext) bool {
	ctx.res.header.set_custom('X-Nested-Route-After', '1') or { panic(err) }
	return true
}

@['/nested'; get]
fn (app &NestedMiddlewareApp) nested(mut ctx NestedMiddlewareContext) Result {
	return ctx.text('nested')
}

fn test_nested_embedded_middleware_handlers_are_discovered() {
	mut app := &NestedMiddlewareApp{}
	app.NestedMiddlewareHolder.Middleware.use(handler: nested_middleware_before)
	app.NestedMiddlewareHolder.Middleware.use(handler: nested_middleware_after, after: true)
	app.NestedMiddlewareHolder.Middleware.route_use('/nested',
		handler: nested_middleware_route_before
	)
	app.NestedMiddlewareHolder.Middleware.route_use('/nested',
		handler: nested_middleware_route_after
		after:   true
	)
	routes := generate_routes[NestedMiddlewareApp, NestedMiddlewareContext](app) or { panic(err) }
	completed := handle_request_and_route[NestedMiddlewareApp, NestedMiddlewareContext](mut app,
		http.Request{
			method: .get
			url:    '/nested'
			header: http.new_header_from_map({
				http.CommonHeader.host: 'localhost'
			})
		}, 0, RequestParams{ routes: &routes })
	assert completed.res.body == 'nested'
	assert completed.res.header.get_custom('X-Nested-Before') or { '' } == '1'
	assert completed.res.header.get_custom('X-Nested-After') or { '' } == '1'
	assert completed.res.header.get_custom('X-Nested-Route-Before') or { '' } == '1'
	assert completed.res.header.get_custom('X-Nested-Route-After') or { '' } == '1'
}

struct MiddlewareCoverageContext {
	Context
}

fn test_send_compressed_response_skips_when_compression_is_ineligible() {
	mut skipped := Context{
		already_compressed: true
	}
	skipped.res.body = 'compressible content '.repeat(100)
	skipped.res.header.set(.content_type, 'text/plain')
	skipped.req.header.set(.accept_encoding, 'gzip')
	assert send_compressed_response(mut skipped, .gzip)
	assert skipped.res.body == 'compressible content '.repeat(100)

	mut no_body := Context{}
	no_body.res.status_code = 204
	no_body.res.body = 'compressible content '.repeat(100)
	no_body.res.header.set(.content_type, 'text/plain')
	no_body.req.header.set(.accept_encoding, 'gzip')
	assert send_compressed_response(mut no_body, .gzip)
	assert no_body.res.body == 'compressible content '.repeat(100)

	mut binary := Context{}
	binary.res.body = 'compressible content '.repeat(100)
	binary.res.header.set(.content_type, 'image/png')
	binary.req.header.set(.accept_encoding, 'gzip')
	assert send_compressed_response(mut binary, .gzip)
	assert binary.res.body == 'compressible content '.repeat(100)
	assert binary.res.header.values(.vary) == ['Accept-Encoding']

	mut incompressible := Context{}
	mut random := []u8{len: 300}
	mut state := u32(2463534242)
	for i in 0 .. random.len {
		state = (state << 13) ^ state
		state = state ^ (state >> 17)
		state = state ^ (state << 5)
		random[i] = u8(state & 0xff)
	}
	incompressible.res.body = random.bytestr()
	incompressible.res.header.set(.content_type, 'text/plain')
	incompressible.req.header.set(.accept_encoding, 'gzip')
	assert send_compressed_response(mut incompressible, .gzip)
	assert incompressible.res.body.len == 300
	assert !incompressible.res.header.contains(.content_encoding)
	assert incompressible.res.header.values(.vary) == ['Accept-Encoding']
}

fn test_encode_middlewares_skip_when_compression_is_disabled() {
	for middleware in [encode_zstd[MiddlewareCoverageContext](),
		encode_auto[MiddlewareCoverageContext](), encode_gzip[MiddlewareCoverageContext]()] {
		mut ctx := MiddlewareCoverageContext{}
		ctx.already_compressed = true
		ctx.res.body = 'compressible content '.repeat(100)
		ctx.res.header.set(.content_type, 'text/plain')
		ctx.req.header.set(.accept_encoding, 'gzip, zstd')
		assert middleware.handler(mut ctx)
		assert ctx.res.body == 'compressible content '.repeat(100)
		assert !ctx.res.header.contains(.content_encoding)
		assert !ctx.res.header.contains(.vary)
	}
}

fn test_decode_gzip_recognizes_case_and_alias() {
	middleware := decode_gzip[MiddlewareCoverageContext]()
	compressed := gzip.compress('hi'.bytes())!.bytestr()
	for encoding in ['gzip', 'GZIP', 'x-gzip', ' \tX-Gzip '] {
		mut ctx := MiddlewareCoverageContext{}
		ctx.req.header.set(.content_encoding, encoding)
		ctx.req.data = compressed
		assert middleware.handler(mut ctx)
		assert ctx.req.data == 'hi', encoding
	}
	mut other := MiddlewareCoverageContext{}
	other.req.header.set(.content_encoding, 'gzip, br')
	other.req.data = 'unchanged'
	assert middleware.handler(mut other)
	assert other.req.data == 'unchanged'
	mut repeated := MiddlewareCoverageContext{}
	repeated.req.header.add(.content_encoding, 'GZIP')
	repeated.req.header.add(.content_encoding, 'br')
	repeated.req.data = 'unchanged'
	assert middleware.handler(mut repeated)
	assert repeated.req.data == 'unchanged'
}

fn test_decode_middlewares_reject_invalid_compressed_bodies() {
	mut gzip_ctx := MiddlewareCoverageContext{}
	gzip_ctx.req.header.set(.content_encoding, 'gzip')
	gzip_ctx.req.data = 'not gzip data'
	gzip_middleware := decode_gzip[MiddlewareCoverageContext]()
	assert !gzip_middleware.handler(mut gzip_ctx)
	assert gzip_ctx.res.status_code == 400
	assert gzip_ctx.res.body.contains('invalid gzip encoding')

	mut zstd_ctx := MiddlewareCoverageContext{}
	zstd_ctx.req.header.set(.content_encoding, 'zstd')
	zstd_ctx.req.data = 'not zstd data'
	zstd_middleware := decode_zstd[MiddlewareCoverageContext]()
	assert !zstd_middleware.handler(mut zstd_ctx)
	assert zstd_ctx.res.status_code == 400
	assert zstd_ctx.res.body.contains('invalid zstd encoding')
}
