// LwM2M (OMA Lightweight M2M) 1.1 client over CoAP.
//
// The module implements the client side of LwM2M: the object data model, the
// TLV payload codec, registration with a LwM2M server and the CoAP endpoint
// that answers server-initiated operations (READ, WRITE, EXECUTE, OBSERVE,
// CANCEL OBSERVE and DISCOVER).
//
// The client connects to an already-provisioned server: the bootstrap
// interface and the DTLS/OSCORE security modes are out of scope, so the
// server address is configured directly and the client speaks plain CoAP.
module lwm2m

import time

// format_lwm2m_tlv is the CoAP Content-Format of an LwM2M TLV payload.
pub const format_lwm2m_tlv = u16(11542)

// err_bad_path is returned for a path that is not `/object[/instance[/resource]]`
// with numeric ids.
pub const err_bad_path = error('lwm2m: malformed path')

// err_object_not_found is returned when the object id of a path is unknown.
pub const err_object_not_found = error('lwm2m: object not found')

// err_instance_not_found is returned when the instance id of a path is unknown.
pub const err_instance_not_found = error('lwm2m: object instance not found')

// err_resource_not_found is returned when the resource id of a path is unknown.
pub const err_resource_not_found = error('lwm2m: resource not found')

// err_type_mismatch is returned when a value does not have the type of the
// resource it is written to.
pub const err_type_mismatch = error('lwm2m: value type does not match the resource type')

// err_not_executable is returned for an EXECUTE on a resource without a handler.
pub const err_not_executable = error('lwm2m: resource is not executable')

// err_tlv_truncated is returned for a TLV entry that ends before its value.
pub const err_tlv_truncated = error('lwm2m: TLV entry is truncated')

// err_tlv_type is returned for a TLV entry type that is not valid at its
// position, for example a resource instance at the top level.
pub const err_tlv_type = error('lwm2m: unexpected TLV entry type')

// err_value_length is returned for a value whose length does not fit its type.
pub const err_value_length = error('lwm2m: invalid value length')

// err_multi_value is returned when a multiple resource is used where a single
// value is required.
pub const err_multi_value = error('lwm2m: a multiple resource has no single value')

// err_text_multi is returned when a multiple resource is encoded as text.
pub const err_text_multi = error('lwm2m: a multiple resource cannot be encoded as text')

// err_bad_value is returned when a text value cannot be parsed as its type.
pub const err_bad_value = error('lwm2m: malformed value')

// err_empty_endpoint is returned when a client is created without an endpoint name.
pub const err_empty_endpoint = error('lwm2m: endpoint name is empty')

// err_empty_server is returned when a client is created without a server address.
pub const err_empty_server = error('lwm2m: server address is empty')

// err_registration_rejected is returned when the server does not answer the
// registration with 2.01 Created.
pub const err_registration_rejected = error('lwm2m: registration was rejected by the server')

// err_no_location is returned when a 2.01 registration response carries no
// Location-Path option.
pub const err_no_location = error('lwm2m: registration response has no Location-Path')

// err_not_registered is returned for an update or deregistration before a
// successful registration.
pub const err_not_registered = error('lwm2m: client is not registered')

// err_update_rejected is returned when the server does not answer a
// registration update with 2.04 Changed.
pub const err_update_rejected = error('lwm2m: registration update was rejected by the server')

// err_deregister_rejected is returned when the server does not answer a
// deregistration with 2.02 Deleted.
pub const err_deregister_rejected = error('lwm2m: deregistration was rejected by the server')

// err_already_serving is returned when serve is called twice without stop.
pub const err_already_serving = error('lwm2m: client is already serving')

// err_not_serving is returned when an operation needs a running CoAP server.
pub const err_not_serving = error('lwm2m: client is not serving')

// ObjLink is an Object Link value: a reference to an object instance.
pub struct ObjLink {
pub:
	object_id   u16
	instance_id u16
}

// str renders the link as `object:instance`, the LwM2M text form.
pub fn (l ObjLink) str() string {
	return '${l.object_id}:${l.instance_id}'
}

// ResourceInstance is one instance of a multiple resource.
pub struct ResourceInstance {
pub:
	id    u16
	value ResourceValue
}

// MultiResource is the value of a multiple resource: a list of resource
// instances with distinct ids.
pub struct MultiResource {
pub:
	instances []ResourceInstance
}

// ResourceValue is the value of an LwM2M resource, one variant per data type
// of the specification: boolean, float (32 or 64 bit), integer, multiple
// resource, object link, string, time and opaque.
pub type ResourceValue = bool
	| f32
	| f64
	| i64
	| MultiResource
	| ObjLink
	| string
	| time.Time
	| []u8

// Resource is one resource of an object instance.
pub struct Resource {
pub:
	id    u16
	value ResourceValue
}

// Instance is one instance of an object.
pub struct Instance {
pub:
	id        u16
	resources []Resource
}

// Object is one LwM2M object with its instances.
pub struct Object {
pub:
	id        u16
	instances []Instance
}

// ExecuteHandler runs an EXECUTE on an executable resource. The payload of the
// request, the execute arguments, is passed as is; an error becomes a 5.00
// Internal Server Error response.
pub type ExecuteHandler = fn (args []u8) !

// value_type_name returns the LwM2M name of the variant held by value.
pub fn value_type_name(value ResourceValue) string {
	return match value {
		bool { 'boolean' }
		f32 { 'float32' }
		f64 { 'float64' }
		i64 { 'integer' }
		MultiResource { 'multiple resource' }
		ObjLink { 'object link' }
		string { 'string' }
		time.Time { 'time' }
		[]u8 { 'opaque' }
	}
}
