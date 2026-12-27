module lwm2m

import net
import net.coap

// not_found builds a 4.04 Not Found response.
fn not_found() coap.Message {
	return coap.response(coap.code_not_found, []u8{}, none)
}

// bad_request builds a 4.00 Bad Request response.
fn bad_request() coap.Message {
	return coap.response(coap.code_bad_request, []u8{}, none)
}

// internal_error builds a 5.00 Internal Server Error response.
fn internal_error() coap.Message {
	return coap.response(coap.code_internal_server_error, []u8{}, none)
}

// is_discover reports whether a request asks for a DISCOVER, a GET with
// Accept: application/link-format.
fn is_discover(request coap.Message) bool {
	accept := request.option(coap.opt_accept) or { return false }
	return coap.option_uint(accept) == u32(coap.format_application_link_format)
}

// handle_request dispatches one server-initiated CoAP request on the object
// tree: GET is READ (or DISCOVER with Accept: link-format), PUT is WRITE and
// POST is EXECUTE. OBSERVE and CANCEL OBSERVE are handled by the CoAP server
// around the GET.
fn handle_request(request coap.Message, _addr net.Addr, state &ClientState) coap.Message {
	path := request.uri_path()
	match request.code {
		coap.code_get {
			if is_discover(request) {
				return handle_discover(path, state)
			}
			return handle_read(path, state)
		}
		coap.code_post { return handle_execute(path, request, state) }
		coap.code_put { return handle_write(path, request, state) }
		else { return coap.response(coap.code_method_not_allowed, []u8{}, none) }
	}
}

// handle_read answers READ: text/plain for a resource, TLV for an object or
// instance.
fn handle_read(path string, state &ClientState) coap.Message {
	ids := parse_path(path) or { return bad_request() }
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	match ids.len {
		1 {
			state.objects.find_object(ids[0]) or { return not_found() }
			data := state.objects.to_tlv(path) or { return internal_error() }
			return coap.response(coap.code_content, data, ?u16(format_lwm2m_tlv))
		}
		2 {
			state.objects.find_instance(ids[0], ids[1]) or { return not_found() }
			data := state.objects.to_tlv(path) or { return internal_error() }
			return coap.response(coap.code_content, data, ?u16(format_lwm2m_tlv))
		}
		3 {
			value := state.objects.find(path) or { return not_found() }
			if value is MultiResource {
				// A multiple resource has no text form.
				data := state.objects.to_tlv(path) or { return internal_error() }
				return coap.response(coap.code_content, data, ?u16(format_lwm2m_tlv))
			}
			text := value_to_text(value) or { return internal_error() }
			return coap.response(coap.code_content, text.bytes(), ?u16(coap.format_text_plain))
		}
		else { return bad_request() }
	}
}

// handle_write answers WRITE: text/plain (or a TLV Resource with Value) for a
// resource, TLV for an object or instance.
fn handle_write(path string, request coap.Message, state &ClientState) coap.Message {
	ids := parse_path(path) or { return bad_request() }
	content_format := request.content_format() or {
		if ids.len == 3 { coap.format_text_plain } else { format_lwm2m_tlv }
	}
	if content_format != format_lwm2m_tlv && !(ids.len == 3 && content_format == coap.format_text_plain) {
		return coap.response(coap.code_unsupported_content_format, []u8{}, none)
	}
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	match ids.len {
		1 {
			state.objects.find_object(ids[0]) or { return not_found() }
			state.objects.apply_tlv(path, request.payload) or { return bad_request() }
		}
		2 {
			state.objects.find_instance(ids[0], ids[1]) or { return not_found() }
			state.objects.apply_tlv(path, request.payload) or { return bad_request() }
		}
		3 {
			existing := state.objects.find(path) or { return not_found() }
			if content_format == format_lwm2m_tlv {
				state.objects.apply_tlv(path, request.payload) or { return bad_request() }
			} else {
				value := text_to_value(request.payload.bytestr(), existing) or {
					return bad_request()
				}
				state.objects.set(path, value) or { return bad_request() }
			}
		}
		else { return bad_request() }
	}
	return coap.response(coap.code_changed, []u8{}, none)
}

// handle_execute answers EXECUTE: the POST payload is passed to the resource's
// registered handler.
fn handle_execute(path string, request coap.Message, state &ClientState) coap.Message {
	ids := parse_path(path) or { return bad_request() }
	if ids.len != 3 {
		return coap.response(coap.code_method_not_allowed, []u8{}, none)
	}
	state.mu.lock()
	handler, has_handler := state.objects.executable(path)
	exists := state.objects.has(path)
	state.mu.unlock()
	if !has_handler {
		if exists {
			return coap.response(coap.code_method_not_allowed, []u8{}, none)
		}
		return not_found()
	}
	handler(request.payload) or { return internal_error() }
	return coap.response(coap.code_changed, []u8{}, none)
}

// handle_discover answers DISCOVER with the link-format list of the paths at
// and below the requested path.
fn handle_discover(path string, state &ClientState) coap.Message {
	ids := parse_path(path) or { return bad_request() }
	state.mu.lock()
	defer {
		state.mu.unlock()
	}
	mut links := []string{}
	match ids.len {
		0 {
			links << '</>;rt="oma.lwm2m"'
			for object in state.objects.objects {
				links << '</${object.id}>'
				for instance in object.instances {
					links << '</${object.id}/${instance.id}>'
					for resource in instance.resources {
						links << '</${object.id}/${instance.id}/${resource.id}>'
					}
				}
			}
		}
		1 {
			object := state.objects.find_object(ids[0]) or { return not_found() }
			links << '</${object.id}>'
			for instance in object.instances {
				links << '</${object.id}/${instance.id}>'
				for resource in instance.resources {
					links << '</${object.id}/${instance.id}/${resource.id}>'
				}
			}
		}
		2 {
			instance := state.objects.find_instance(ids[0], ids[1]) or { return not_found() }
			links << '</${ids[0]}/${instance.id}>'
			for resource in instance.resources {
				links << '</${ids[0]}/${instance.id}/${resource.id}>'
			}
		}
		3 {
			state.objects.find_resource(ids[0], ids[1], ids[2]) or { return not_found() }
			links << '</${ids[0]}/${ids[1]}/${ids[2]}>'
		}
		else { return bad_request() }
	}
	return coap.response(coap.code_content, links.join(',').bytes(), ?u16(coap.format_application_link_format))
}
