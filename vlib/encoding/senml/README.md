# encoding.senml

SenML (RFC 8428) sensor measurement codec for JSON and CBOR.

SenML is a compact telemetry envelope: an array of records with short labels
(`n` name, `v` number, `vs` string, `t` time, `u` unit) and base fields that
let a batch share a prefix, unit or time. It is commonly carried by CoAP and
MQTT.

```v
import encoding.senml

pack := senml.Pack{
	base_name: 'sensors/'
	records:   [
		senml.Record{
			name:  'temp'
			unit:  'Cel'
			value: 21.5
		},
	]
}
json := pack.encode_json()!
cbor := pack.encode_cbor()!
decoded := senml.decode_json(json)!
assert decoded.records[0].value or { 0 } == 21.5
```

Each record carries one numeric, string, boolean or data value. A record with a
`sum` may omit its value. Both encoders and decoders enforce this rule from
[RFC 8428 section 4.2](https://www.rfc-editor.org/rfc/rfc8428.html#section-4.2).
The codec also accepts an empty pack as an extension to the one-record minimum
in section 3. Records can include `update_time`. JSON rejects non-finite numbers.

JSON data uses unpadded base64url. CBOR uses integer labels and byte strings for data.
A pack shares one set of base fields. Decoders reject later base fields to avoid changing
the meaning of earlier records. Unknown extensions are ignored unless their name ends in
an underscore, which marks them as mandatory.
