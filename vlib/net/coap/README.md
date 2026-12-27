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
responses by peer and token. The server replies to an empty confirmable message
(a CoAP ping) with an empty Reset carrying the same message ID.
An unencodable handler response produces a 5.00 reply and the server keeps running.
The server caches up to 1024 replies for 247 seconds, evicting the oldest first.

## Block-wise transfer

Block1 uploads and Block2 downloads (RFC 7959) are automatic. `request`
splits a payload larger than `block_size` into Block1 chunks, follows the
server's 2.31 Continue responses, and reassembles a Block2 response up to
`max_payload_size` (1 MiB by default):

```v ignore
response := client.request(coap.code_post, '/echo', coap.RequestOptions{
	payload:    large_payload
	block_size: 512
})!
```

The server reassembles Block1 uploads per peer and token and slices a
handler's response into Block2 blocks when it exceeds `ServerOptions.block_size`
(default 1024). `coap.Block` is the option value itself: `encode()` packs it
into a u32, `decode(value)` unpacks it, and `size()` returns the block size
(16..1024 bytes). The server rejects short non-final upload blocks, oversized
block options and requests past the end of a representation. A non-GET
follow-up requires a cached response for the same method. The server rejects
it after eviction to avoid repeating a write. A 2.31 Continue response must
acknowledge the same Block1 number with the more flag set. A smaller acknowledged
size makes the client continue at the next byte using that size. The server also
acknowledges the final upload block with the more flag cleared.

## Observe

Mark a resource observable on the server, then notify its observers:

```v ignore
mut server := coap.new_server('0.0.0.0:5683', handle)!
server.set_observable('/sensors/temp')
// later, from any thread:
server.notify('/sensors/temp', '22.0'.bytes(), ?u16(coap.format_text_plain))!
```

Clients register with `observe`, which dispatches notifications on a
background thread, and deregister with `cancel`. The client filters stale sequence
numbers, including across wraparound. A response without Observe ends the
observation and is delivered once unless the client cancelled it. The reader
closes its socket on exit, including when deregistration fails.

```v ignore
mut handle := client.observe('/sensors/temp', fn (msg coap.Message) {
	println(msg.payload.bytestr())
})!
handle.cancel()!
```

Registration requires a successful 2.xx response to the GET request. An error
response omits Observe and leaves no registration for that resource and token.

The server drops a registration on Observe=1 or when the client resets a
notification, and each notification carries an increasing Observe sequence
number.

The server retries the latest unacknowledged notification up to four times with exponential
backoff. A newer value supersedes it. Large notifications use Block2. The built-in observer
assembles up to 1 MiB before dispatching a value, discarding incomplete older values.
