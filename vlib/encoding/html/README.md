## Description

`encoding.html` escapes and unescapes HTML text.

- `html.escape(input, config)` replaces special characters with entities.
  `EscapeConfig{quote: true}` is the default, so quotes are escaped too.
- `html.unescape(input, config)` decodes entities. With
  `UnescapeConfig{all: true}` it also decodes numeric references, mapping
  zero, surrogates and values above U+10FFFF to U+FFFD. As in the HTML
  standard, `&#128;` to `&#159;` are read as Windows-1252, so `&#150;` is `–`.

Both configuration structs are `@[params]`, so the second argument can be
omitted.

```v
import encoding.html

fn main() {
	raw := '<b class="x">bold & bright</b>'
	escaped := html.escape(raw)
	assert escaped.contains('&lt;b')
	assert html.unescape(escaped) == raw
}
```
