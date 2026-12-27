# net.lwm2m

OMA LwM2M 1.1 client over CoAP.

`net.lwm2m` implements the client side of LwM2M: the object data model, the
TLV payload codec, registration with a LwM2M server and the CoAP endpoint
that answers server-initiated operations.

## Scope

The client connects to an **already-provisioned server**:

- no bootstrap interface: the server address is configured directly,
- no DTLS or OSCORE: the traffic is plain CoAP over UDP.

The module uses `net.coap` for block-wise transfers and observations.

## Example

```v
import net.lwm2m
import time

fn run() ! {
	mut client := lwm2m.new_client(lwm2m.ClientOptions{
		server:   '127.0.0.1:5683'
		endpoint: 'my-device'
		objects:  lwm2m.ObjectTree{
			objects: [
				lwm2m.Object{
					id:        3
					instances: [
						lwm2m.Instance{
							id:        0
							resources: [
								lwm2m.Resource{
									id:    0
									value: lwm2m.ResourceValue(i64(21))
								},
							]
						},
					]
				},
			]
		}
	})!
	client.register()!
	client.serve()!
	time.sleep(10 * time.second)
	client.deregister()!
	client.close()!
}

fn main() {
	run() or { panic(err) }
}
```

## Data model

- `Object`, `Instance` and `Resource` hold the objects of a client.
- `ResourceValue` is a sum type with one variant per LwM2M data type:
  `bool`, `f32`/`f64`, `i64`, `MultiResource`, `ObjLink`, `string`,
  `time.Time` and `[]u8` (opaque).
- `ObjectTree` addresses them by path. `find('/3/0/0')` returns a value,
  `set('/3/0/0', value)` replaces it, `has(path)` tests a path, `to_tlv(path)`
  and `apply_tlv(path, data)` convert object, instance or resource subtrees to
  and from TLV. If any entry is invalid, the entire tree remains unchanged.

## TLV codec

The TLV Content-Format number is 11542. Unsupported WRITE formats return CoAP 4.15
without changing the object tree.

`encode_tlv([]TlvEntry) []u8` and `decode_tlv(data []u8) ![]TlvEntry` implement
the four entry types (`object_instance`, `resource_instance`,
`multiple_resource`, `resource_with_value`), 8-bit and 16-bit ids, and the
inline, 8-bit, 16-bit and 24-bit length encodings. Object Instance and
Multiple Resource entries are decoded recursively into `children`.

`value_to_bytes`/`value_from_bytes` and `value_to_text`/`text_to_value`
convert resource values; TLV carries no type information, so decoding takes
an existing value as the type hint.

## Client

- `new_client(ClientOptions) !&Client` validates the options and opens the
  connection to the server. `ClientOptions` carries `server`, `endpoint`,
  `local_port`, `objects`, `lifetime` and `binding`.
- `register()`, `update()` and `deregister()` run the LwM2M registration
  interface (`POST /rd`, `POST` and `DELETE` on the returned Location-Path).
- `serve()` binds the CoAP server on `local_port` and answers requests from a
  background thread; `stop()` ends it. `local_addr()` returns the bound
  address, useful when `local_port` is 0.
- `notify(path)` sends the current value to the peers observing a path.
- `find(path)` and `set(path, value)` read and write the served tree.
- `on_execute(path, handler)` registers the action of an executable resource.

Server-initiated operations answered by `serve`:

| Operation      | Request                    | Response                              |
| -------------- | -------------------------- | ------------------------------------- |
| READ           | GET `/3`, `/3/0`, `/3/0/0`  | TLV for objects/instances, text for a resource |
| WRITE          | PUT, text or TLV           | 2.04 Changed                          |
| EXECUTE        | POST `/3/0/4`              | 2.04 Changed, 4.05 without a handler   |
| OBSERVE        | GET with Observe=0         | 2.05 Content with an Observe option   |
| CANCEL OBSERVE | GET with Observe=1         | 2.05 Content                          |
| DISCOVER       | GET with Accept: link-format | 2.05 Content, link format           |

## Limitations

- The registration state (Location-Path) lives in memory only; it is not
  persisted across restarts and the client does not re-register on its own.
- A server WRITE can only change existing objects, instances and resources:
  creating a resource from TLV is not possible because TLV does not carry its
  type.
- Executable resources are ordinary resources with a registered handler; the
  object model has no per-resource operations or attributes (`pmin`, `pmax`,
  `dim`, ...).
- Multiple resources are supported in TLV and in the tree as
  `MultiResource`; a READ of one falls back to TLV, since there is no text
  form.
- JSON, CBOR and SenML payload formats are not implemented.
