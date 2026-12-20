## Description

`xml` is a module to parse XML documents into a tree structure. It also supports
validation of XML documents against a DTD.

Note that this is not a streaming XML parser. It reads the entire document into
memory and then parses it. This is not a problem for small documents, but it
might be a problem for extremely large documents (several hundred megabytes or more).

The public function `parse_single_node` can be used to parse a single node from
an implementation of `io.Reader`, which can help parse large XML documents on an
element-by-element basis. Sample usage is provided in the `parser_test.v` file.

XML element nesting is limited to 256 levels by default. Elements beyond that depth return a parse error.
The parsing options configure this depth and also bound the DOCTYPE size, the number of entities,
each entity value and the cumulative expansion of DTD entities; see `XMLStringOptions`.

## Usage

### Parsing XML Files

There are three different ways to parse an XML Document:

1. Pass the entire XML document as a string to `XMLDocument.from_string`.
2. Specify a file path to `XMLDocument.from_file`.
3. Use a source that implements `io.Reader` and pass it to `XMLDocument.from_reader`,
   or to `XMLDocument.from_reader_with_options` to configure text handling and the
   defensive limits.

```v
import encoding.xml

//...
doc := xml.XMLDocument.from_file('test/sample.xml')!
```

Attribute names must be unique within an element. Repeated attribute names produce a parse error.
Literal tabs, line breaks and CRLF pairs in attribute values are read as single spaces, as
XML 1.0 requires; use `&#9;`, `&#10;` or `&#13;` to keep those characters. Serialization writes
them as such references, so attribute values survive a round trip.

### Parsing One XML Document from a String

Use `XMLDocument.from_string_with_consumed` to get both the document and the byte offset
immediately after its root element. Check the remaining input when it must contain only XML
whitespace.

Pass `preserve_text: true` to retain literal leading and trailing whitespace and line endings in
character data. `strict_markup: true` requires exact opening-tag and empty-element delimiters and
rejects a CDATA terminator in ordinary text in this mode.

With preserved text, an optional `inline_markup` callback can handle `<!` and `<?` inside the root
element. It receives the source and the byte offset of the opening `<` and returns a child node and
the offset immediately after that markup.

With `borrow_text: true`, plain ASCII attribute values and preserved entity-free character
data can reference the original string.
Keep the string alive until the tree is no longer used or its text has been copied.


### External DOCTYPE Identifiers

`SYSTEM` and `PUBLIC` DOCTYPE identifiers are accepted with or without an XML declaration.
`DocumentType.external_id` retains the quoted identifier for serialization. An optional internal
subset is retained in `DocumentType.dtd`. External DTD resources are not loaded or fetched.
Malformed or unterminated identifiers produce a descriptive parse error.

### Validating XML Documents

Simply call `validate` on the parsed XML document.

### Querying

Check the `get_element...` methods defined on the XMLDocument struct.

### Escaping and Un-escaping XML Entities

Parsing decodes predefined entities, decimal and hexadecimal character references, and
entities declared in the document's internal DTD in text and attribute values. Unknown entities
and references to invalid XML characters produce an error. Numeric references to whitespace
are preserved, including at the edges of text nodes. CDATA is left unchanged.
Literal formatting whitespace is trimmed at element boundaries. Comments and CDATA split
text fragments without removing separator whitespace inside the same text run.

`validate` checks the parsed tree without decoding its text again.

When the XML document is serialized (using `str` or `pretty_str`), text and attributes are escaped.
Significant whitespace at text edges and carriage returns are written as character references
so parsing the serialized document preserves them. Adjacent text, comments, and CDATA are kept
together to avoid adding formatting whitespace inside text runs.

The escaping and un-escaping can also be done manually using the `escape_text` and
`unescape_text` methods. `unescape_text` accepts `max_expanded_size` to cap the decoded
output in bytes; 0 means unbounded and negative values are rejected.

XML attributes require a name and a quoted value. Missing values, unterminated quotes and
attributes without a name produce parse errors. Values may contain the other kind of quote.
Text, comments and CDATA retain their document order and the separator whitespace between
fragments. Truncated nodes and markup produce errors naming the construct that was left open.
The default parser reports processing instructions as unsupported.
