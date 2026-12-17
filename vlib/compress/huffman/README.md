## Description

`compress.huffman` builds canonical Huffman code tables for decoders.

- `build(cfg)` returns a `Table` with the per-symbol `codes`, `lengths`,
  `max_bits` and `bit_order`; `flat_table(cfg)` returns the same table as a
  flat lookup array.
- `Config` is `@[params]`: `lengths` holds the code length of each symbol
  (0 marks an unused symbol), `max_bits` the largest allowed length, and
  `bit_order` selects `.msb_first` (canonical order, for HPACK) or
  `.lsb_first` (bit-reversed, for DEFLATE).
- `Table.decode_map()` returns the code-to-symbol map.

```v
import compress.huffman

fn main() {
	table := huffman.build(lengths: [1, 2, 2], max_bits: 2, bit_order: .msb_first) or {
		panic(err)
	}
	println(table.codes)
}
```
