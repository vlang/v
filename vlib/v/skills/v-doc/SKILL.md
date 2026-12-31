---
name: v-doc
description: Read, generate and audit V API docs with v doc, v missdoc and v check-md.
license: MIT
---

# V documentation

## Read a module or declaration

Use a module name or a local directory. Add a declaration name to narrow the output.
For example, use `v doc os File` to see the type and its methods.
Use `v doc builtin array.filter` to read a method declared without a body.

```sh
v doc os
v doc -no-color os File
v doc -all mymod/              # include private declarations
v doc -os cross mymod/         # include platform-specific declarations
```

## Export documentation

Use `-o -` to send Markdown or JSON to standard output. Give HTML a directory
to keep the module pages and search index together. Use `-m` on a parent directory
to document its modules together.
With `-m -f json -o -`, stdout contains an array of modules. For a single module,
`-o api.html` writes that file and places assets beside it. Keep `.vdoc-assets`
to refresh generated CSS and JavaScript while preserving local edits.

```sh
v doc -f md -o - math
v doc -f json -o - math
v doc -f html -o docs/ math
v doc -m -os cross -f html -o docs/ src/
```

Markdown headings qualify methods by receiver, such as `Process.read`. The contents list
links to lowercase anchors such as `#processread`. Repeated anchors get numeric suffixes.

Open the module's HTML page to browse its declarations. The links in
`search_index.js` point to sections of those pages.

In HTML output, use a block in a doc comment to highlight a note, tip, warning, info or danger.
Start a line with `::: tip` and an optional title. Put `:::` on its own line after the body.

## Write and check comments

Put the comment immediately above the declaration and start it with the function name.
Keep examples small enough to check independently.

```v ignore
// twice doubles a number.
// Example: assert 1 + 1 == 2
pub fn twice(n int) int {
	return n * 2
}
```

```sh
v missdoc src/                # find undocumented public functions
v missdoc -p src/             # include private functions
v check-md README.md          # check V examples in Markdown
v doc -check-examples mymod/  # compile example comments without running them
```

`v check-md` checks examples when the fence language is exactly `v`.
A closing fence needs at least as many backticks as the opening fence and no trailing text.
The `badsyntax`, `play`, `play-test` and `mod` keywords alone do not request formatting checks.

Unreadable input files make the check fail. Line limits count Unicode code points.
`-fix` preserves the opening fence's line ending in the example and keeps the final newline
if present.

For heading anchors, `v check-md` uses the visible text of inline links.
Repeated headings get numeric suffixes, as in `#usage`, `#usage-1` and `#usage-2`.

`v missdoc --verify` fails if a path is missing. Use `v missdoc --diff old new`
to catch newly undocumented functions even when the total stays the same or drops.

The CLI checks for this guide live in `vlib/v/skills/doc_workflow_test.v`.

## Related skills

- [V tools](../v-tools/SKILL.md)
- [Build and test workflow](../v-workflow/SKILL.md)
- [V language](../v-lang/SKILL.md)
