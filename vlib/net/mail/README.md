`net.mail` builds and parses MIME messages for use with transports such as `net.smtp`. Create a
message with `new_message()`, set `from`, recipients, `subject`, and text/HTML bodies, then
attach files with `add_attachment(filename, data, mime_type)` and call `encode()`. Encoding uses
CRLF endings, multipart/alternative for text plus HTML, and multipart/mixed when attachments are
present, nesting the text/HTML alternatives inside it. Every attachment uses base64, including
text attachments. Filenames are quoted and escaped. Header CR/LF/NUL characters, invalid
boundaries, and boundary lines present in text bodies return errors. Use `set_boundary()` to
choose another delimiter.

`parse(raw)` supports empty or folded headers, nested multiparts, text and HTML bodies, and
attachments. It decodes base64 and quoted-printable alongside 7bit, 8bit and binary parts.
Delimiters match complete lines. The parser ignores the preamble and epilogue and preserves
decoded attachment bytes. For quoted-printable parts, it joins soft line breaks, discards
literal trailing spaces and tabs, and preserves whitespace encoded as `=20` or `=09`.

Body text is normalized to LF. A single final line ending on a plain single-part body is
omitted. Multipart text and decoded base64 and quoted-printable text retain their payload
line endings after normalization. The first nonempty inline part of each type fills
`text_body` or `html_body`. Later parts of that type are kept in `attachments` with their
decoded bytes and MIME type.

Missing closing delimiters, malformed base64 or quoted-printable escapes, unsupported
transfer encodings, and nesting beyond 32 levels return errors. Header values pass through
unchanged, including RFC 2047 encoded words. Recipient lists use comma-separated addresses
and do not implement quoted display-name address parsing.
