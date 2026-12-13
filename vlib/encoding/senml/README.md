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

Numeric, string, boolean and data values are supported, with `sum` and
`update_time` fields. Non-finite numbers are rejected because JSON cannot
represent them.

JSON data uses unpadded base64url. CBOR uses integer labels and byte strings for data.
A pack shares one set of base fields. Decoders reject later base fields to avoid changing
the meaning of earlier records. Unknown extensions are ignored unless their name ends in
an underscore, which marks them as mandatory.
