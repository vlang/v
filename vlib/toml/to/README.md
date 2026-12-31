## Description

`toml.to` converts TOML values to other representations: `json(doc_or_any)`
renders a TOML document or value as JSON, and `json_any(value)` converts a
`toml.Any` into a `json2.Any`.

Document and value conversion both escape strings and keys, write integers in decimal,
and represent non-finite numbers as `null`.

```v
import toml
import toml.to

fn main() {
	doc := toml.parse_text('[a]\nb = 1\n') or { panic(err) }
	println(to.json(doc))
}
```
