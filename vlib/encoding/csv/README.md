## Writer example

```v
import encoding.csv

mut writer := csv.new_writer()
writer.write(['   ', 'b'])!
assert writer.str() == '"   ",b\n'
```

The writer quotes fields that contain the delimiter, double quotes, carriage returns, or newlines.
It also quotes fields that begin with Unicode whitespace, including spaces and tabs, preserving
them when read by CSV readers that trim unquoted leading whitespace.
A record containing a single empty field is written as `""` so it survives readers that skip blank
lines. The writer quotes a leading `#` in the first field to preserve the record when read with
the default comment marker.

## Random access

The random access reader includes single-row inputs and the last cell without a final newline.
A comment marker starts a comment only at the start of a row. Quotes in comments are ignored.
Both mapped and unmapped row counts include an unterminated final record and respect
the exclusive `end_index`.
Header inference keeps a column as a string when its first sample is empty.

## Reader example

```v
import encoding.csv

data := 'x,y\na,b,c\n'
mut parser := csv.new_reader(data)
// read each line
for {
	items := parser.read() or { break }
	println(items)
}
```

It prints:
```
['x', 'y']
['a', 'b', 'c']
```

Unquoted fields cannot contain double quotes. Enclose a field containing quotes in double
quotes and escape each embedded quote by doubling it; `read()` returns an error for a bare quote.
After a closing quote, only the delimiter or the end of the record is allowed; trailing text
and whitespace return `encoding.csv: unexpected character after closing quote`.

The writer preserves carriage returns and line feeds inside quoted fields by default. With
`use_crlf: true`, it preserves bare carriage returns and existing CRLF pairs, and writes each
other line feed as CRLF, matching the record terminator. The reader normalizes CRLF to LF
inside quoted fields.

The final record does not need a trailing line ending, including when the document contains
only one record. Empty documents and comment-only input contain no records.

A quoted field must have a closing quote, including in the final record. Truncated quoted
fields return `encoding.csv: unterminated quoted field`; clean end of input returns
`encoding.csv: end of file`.

Quoted fields can span multiple lines. Comment markers inside a quoted field are field data,
including on the line containing its closing quote.
