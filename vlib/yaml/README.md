## Description

`yaml` provides a pure-V YAML reader and writer for common configuration files.
It supports nested mappings, sequences, flow-style collections, block scalars,
tree access through `yaml.Any`, and generic struct encode/decode.
Literal (`|`) and folded (`>`) blocks preserve whitespace beyond the content indentation, even on
lines containing only whitespace.
The parser reads one document, with optional `---` and `...` markers.
A tag after `---`, including a bare `!`, can precede a root mapping or sequence on the next lines.
A `!!str` tag keeps an unquoted scalar a string: `version: !!str 1.10` gives `'1.10'`. Other tags
are accepted and ignored.
Unquoted `.inf`, `-.inf` and `.nan` are floating-point values. JSON output uses quoted
YAML spellings for nonfinite numbers.
Digit separators are allowed in numbers such as `1_000`. A leading underscore, even after
a sign, keeps a scalar such as `_42` or `-_1` a string.
A colon in a plain flow key separates only before white space or a flow indicator, so `{a:1}`
has the single key `a:1`.
Block mappings support anchored scalar keys and explicit `? key` entries.
A following `: value` line supplies the value. An omitted value becomes null.
When a mapping starts after a sequence dash, align its other keys with the first key.
Spaces establish indentation. A tab can separate those spaces from a scalar.
In single- and double-quoted scalars, one unescaped line break folds to a space.
Two consecutive breaks give one newline, three give two, and so on, even next to a quote.

Block scalars accept a single indentation digit from 1 to 9 and an optional chomping indicator.
Tabs after the required spaces in a block scalar are part of the content.
Folded scalars preserve line breaks next to more-indented content.
It rejects additional documents, content after `...`, undefined aliases, and
duplicate keys within a mapping.
Parsing returns an error above 64 nested collections; with aliases, it also
rejects more than 1,000,000 expanded values or JSON/YAML output exceeding the
source size by 16 MiB.
`encode` may emit JSON deeper than this limit, but the parser rejects that output.

The generic `encode`/`decode` path delegates to the main `json` module so it
matches existing JSON field behavior, including `@[json: 'name']`.

## Usage

```v
import yaml

struct Config {
	name    string
	enabled bool
	ports   []int
}

const config_text = '
name: app
enabled: true
ports:
  - 8080
  - 9090
'

fn main() {
	doc := yaml.parse_text(config_text)!
	assert doc.value('ports[1]').int() == 9090

	config := yaml.decode[Config](config_text)!
	assert config.name == 'app'
	assert yaml.encode(config).contains('"name": "app"')
}
```

## File helpers

```v
import yaml

struct Config {
	name string
}

fn main() {
	config := yaml.decode_file[Config]('config.yml')!
	yaml.encode_file('config.out.yml', config)!
}
```
