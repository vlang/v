## Description

`toml.token` defines the lexical tokens of TOML. `Kind` enumerates them:
values (`bare`, `boolean`, `number`, `quoted`), punctuation (`assign`,
`period`, `comma`, `colon`, `plus`, `minus`, brackets and braces), formatting
(`nl`, `cr`, `tab`, `whitespace`), comments (`hash`) and `eof`. `Pos` records
a source position, `Token` carries a kind and its position, and
`Kind.from(input)` parses a kind from text.

```v
import toml.token

fn main() {
	kind := token.Kind.from('=') or { panic(err) }
	println(kind)
}
```
