# net.coap

CoAP (RFC 7252) message codec, client and server.

CoAP is the constrained-device counterpart of HTTP: compact binary messages
over UDP, confirmable requests with retransmission, and piggybacked
responses. Options carry the URI path, content format and block-wise or
observe state, so CBOR, SenML and COSE payloads travel unchanged.

## Client

```v ignore
import net.coap
import time

mut client := coap.new_client('127.0.0.1:5683', coap.ClientOptions{
	timeout: 2 * time.second
})!
response := client.get('/sensors/temp')!
if response.code == coap.code_content {
	println(response.payload.bytestr())
}
```

`post`, `put` and `delete` mirror `get`. `get_with` and `request` accept extra
options, a query string and a payload.

## Server

```v ignore
import net
import net.coap

fn handle(request coap.Message, _addr net.Addr) coap.Message {
	if request.uri_path() == '/hello' {
		return coap.response(coap.code_content, 'world'.bytes(), ?u16(coap.format_text_plain))
	}
	return coap.response(coap.code_not_found, []u8{}, none)
}

mut server := coap.new_server('0.0.0.0:5683', handle)!
server.serve()!
```

The server answers confirmable requests with a piggybacked ACK, deduplicates
retransmissions, and caches responses. The client retransmits confirmable
requests with exponential backoff and accepts both piggybacked and separate
responses. It matches empty ACKs and resets by peer and message ID, and matches
responses by peer and token. Block-wise transfer and observe are not implemented yet; their
option numbers are defined.
