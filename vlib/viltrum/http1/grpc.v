module http1

import viltrum.protobuf

pub const ct_grpc = 'application/grpc'

// GrpcCode is a gRPC call's status, sent as the grpc-status trailer field.
pub enum GrpcCode {
	ok = 0
	cancelled
	unknown
	invalid_argument
	deadline_exceeded
	not_found
	already_exists
	permission_denied
	resource_exhausted
	failed_precondition
	aborted
	out_of_range
	unimplemented
	internal
	unavailable
	data_loss
	unauthenticated
}

const grpc_codes = ['0', '1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12', '13', '14',
	'15', '16']

// grpc_read decodes the call's request message into msg (viltrum.protobuf; strings and
// []u8 fields are views into the body). When the body is not one uncompressed, well-formed
// message it answers the call itself, INTERNAL or UNIMPLEMENTED for a compressed one, and
// returns false: the handler then returns.
pub fn (mut c Context) grpc_read[T](mut msg T) bool {
	b := c.body_bytes
	if b.len >= 5 && b[0] != 0 {
		// compressed: no grpc-accept-encoding was offered, so the client should not
		c.grpc_fail(.unimplemented)
		return false
	}
	if b.len < 5 {
		c.grpc_fail(.internal)
		return false
	}
	n := int(u32(b[1]) << 24 | u32(b[2]) << 16 | u32(b[3]) << 8 | u32(b[4]))
	if n != b.len - 5 || !protobuf.decode(view(b, 5, n), mut msg) {
		c.grpc_fail(.internal)
		return false
	}
	return true
}

// grpc_reply answers the call with msg, encoded and framed as one gRPC message, and
// grpc-status 0.
pub fn (mut c Context) grpc_reply[T](msg T) {
	unsafe {
		c.jbuf.len = 0
	}
	for _ in 0 .. 5 {
		c.jbuf << u8(0)
	}
	// an assignment, which V does not pin msg around (see jsonenc.encode_into)
	n := protobuf.encode_into(mut c.jbuf, msg)
	c.jbuf[1] = u8(n >> 24)
	c.jbuf[2] = u8(n >> 16)
	c.jbuf[3] = u8(n >> 8)
	c.jbuf[4] = u8(n)
	c.set_trailer('grpc-status', '0')
	_ = c.respond(200, ct_grpc, c.jbuf.data, c.jbuf.len)
}

// grpc_fail answers the call with code and no message. A grpc-message trailer, if
// wanted, is the handler's: c.set_trailer before this call, percent-encoded.
pub fn (mut c Context) grpc_fail(code GrpcCode) {
	i := int(code)
	c.set_trailer('grpc-status', if i >= 0 && i < grpc_codes.len { grpc_codes[i] } else { '2' })
	_ = c.respond(200, ct_grpc, unsafe { nil }, 0)
}
