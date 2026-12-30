## Description

`rand.cuid2` generates collision-resistant CUID2 identifiers. `new(params)`
returns a `Cuid2Generator` with a `prng` and a `length` (from 2 to 32, 24 by
default); `generate()` (also `cuid2()`) returns an identifier and `next() ?string`
returns one as an option. `is_cuid(id)` validates an identifier.
`Cuid2Param` is `@[params]`, so the fields can be passed directly.
The host fingerprint uses environment variable names and excludes their values.

```v
import rand.cuid2

fn main() {
	mut g := cuid2.new()
	id := g.generate()
	assert cuid2.is_cuid(id)
	assert id.len == 24
	other := g.next() or { panic('cuid generation failed') }
	assert other != id
}
```
