# Request binding

`ctx.bind[T]()` decodes a JSON body when `Content-Type` is `application/json`.
The media type is case-insensitive, and parameters such as `charset=utf-8` are ignored.
Other media types fill scalar `string`, `int`, and `bool` fields from the query and form,
with form values taking precedence. Binding validates `required`, `min`, `max`, and `email`
attributes and returns an error when decoding or validation fails.

For strings, `min` and `max` count Unicode code points. For example, `Žofie` satisfies
both `min: 5` and `max: 5`. For integers, these bounds apply to the numeric value.

`required` rejects a missing key and, for a field declared as `string`, an empty value.
The non-empty, `min`, `max`, and `email` checks apply only to direct fields of `T` declared as
`string` or, for `min` and `max`, as a built-in integer type. Fields with an option or alias type
and fields inside embedded structs, nested structs, or arrays are decoded from JSON without
these checks.
An empty string passes `email` unless `required` or a positive `min` rejects it.

`OpenApiDocument` reflects these attributes into schema constraints (`minLength`, `maxLength`,
`minimum`, `maximum`, and `format: 'email'`). A component schema describes the constraints
declared on its struct, also where that struct is nested and `ctx.bind` does not check it. See
[OPENAPI.md](OPENAPI.md#requests-and-schemas) for the exact mapping.
