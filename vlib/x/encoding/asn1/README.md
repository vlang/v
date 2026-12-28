# asn1

`asn1` is a pure V Language module for X.690 Abstract Syntax Notation One (ASN.1)
Distinguished Encoding Rules (DER) encoding and decoding.

`decode` and `decode_with_options` consume exactly one element and reject trailing bytes.
`UtcTime.into_utctime()` uses the fixed year range 1950–2049. Years 50–99 map to 1950–1999
and 00–49 map to 2000–2049.
`IA5String` and the supported `GeneralString` subset accept all seven-bit ASCII values,
including control characters and DEL.
`GeneralizedTime` currently accepts the `YYYYMMDDhhmmssZ` form, with `Z` terminating the value.
Decoding limits nested `SEQUENCE` and `SET` values to 128 levels. Deeper input returns an error.
These containers are decoded with an explicit stack, including on fixed-size goroutine stacks.

`INTEGER` and `ENUMERATED` require minimal signed two's complement encodings.
`Integer.as_i64()` accepts any value that fits in a signed 64-bit integer. Decoded
`INTEGER` values with eight or more content bytes remain available through `as_bigint()`.
`Integer.equal` compares signed values across both representations.
`ENUMERATED` values must fit in V's `int` type.

`decode_with_field_options` decodes a single plain element when no wrapper class is set.
A present `Optional` encodes its underlying element. An absent one emits no bytes.
`Sequence.into_sequence_of[T]()` preserves order and accepts empty sequences. It returns
an error if any element has a different type.

`Sequence.set_size` and `Set.set_size` limit later additions. Setting a limit below the
current field count returns an error and preserves the previous limit.
`SetOf.add_element` accepts repeated values of the declared type.

`FieldOptions.install_default` requires `has_default` to be set. It returns success after
installing a default value; replacing an existing default also requires `force` to be `true`.

This module provides you with the ability to generate and parse ASN.1 encoded data.
More precisely, it provides you with the ability to generate and parse data encoded 
with ASN.1’s DER (Distinguished Encoding Rules) encoding. It does not support other than DER.

> [!CAUTION]
> This module is marked as an experimental, so its subject to change (possibly rapidly).
> Use with caution, submit bugs when found, and please gives feedback.

## Supported ASN.1 Type

Currently supports the following basic ASN1 types:

- [x] Boolean
- [x] BitString
- [x] Integer (through int, i64, and `math.big.Integer`)
- [x] ObjectIdentifier
- [x] NumericString
- [x] Null
- [x] Enumerated
- [x] IA5String (ascii string)
- [x] OctetString
- [x] PrintableString
- [x] UTF8String
- [x] UTCTime
- [x] GeneralizedTime
- [x] VisibleString
- [x] Sequence,
- [x] SequenceOf
- [x] Set
- [x] SetOf

## **Features**

---

- Supports most basic ASN.1 tag types.
- Supports single and multi-byte (high form) tag formats for tag number > 31.
- Serializing and deserializing of ASN.1 objcet to bytes and vice versa.

## Code Examples

Here are some simple usage examples.

```v
import x.encoding.asn1

fn main() {
	value := asn1.Integer.from_int(32)

	output := asn1.encode(value)!
	assert output == [u8(0x02), 0x01, 0x20]

	// you can encode (serialize) with string options
	output2 := asn1.encode_with_options(value, 'context_specific:5;explicit;inner:2')!
	assert output2 == [u8(0xa5), 0x03, 0x02, 0x01, 0x20]

	// You can decode (deserialize) back the bytes into Element.
	el := asn1.decode_with_options([u8(0xa5), 0x03, 0x02, 0x01, 0x20], 'context_specific:5;explicit;inner:2')!

	// el is an Element, turn it into underlying object
	int_el := el.into_object[asn1.Integer]()!

	int_el_value := int_el.as_i64()!
	assert int_el_value == 32
}
```
See more complete examples in the [examples](https://github.com/vlang/v/tree/master/vlib/x/encoding/asn1/examples/) directory.

## Documentation

See the [documentation](https://github.com/vlang/v/blob/master/vlib/x/encoding/asn1/DOCS.md) for more detailed information on 
how to use functionality in this module.

## License

This project is licensed under the MIT License (see LICENSE file)
