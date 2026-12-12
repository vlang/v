## Description

`encoding.utf8.east_asian` implements the Unicode East Asian Width property:

- `east_asian_width_property_at(s, index)` returns the
  `EastAsianWidthProperty` (`full`, `half`, `wide`, `narrow`, `ambiguous` or
  `neutral`) of the character at a byte index.
- `display_width(s, ambiguous_width)` returns the terminal display width of a
  string: wide characters count as two columns, and ambiguous characters use
  `ambiguous_width`.

```v
import encoding.utf8.east_asian

fn main() {
	assert east_asian.display_width('hello', 1) == 5
	assert east_asian.display_width('µùÑµ£¼Φ¬₧', 1) == 6
}
```
