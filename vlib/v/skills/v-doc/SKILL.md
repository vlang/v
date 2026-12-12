---
name: v-doc
description: Generating, reading and auditing V documentation - `v doc` for a module, directory, file or declaration in text, ANSI, Markdown, JSON and HTML (including `-os cross` for platform-specific symbols), the doc comment conventions vdoc renders, and the `v missdoc` / `v check-md` audits. Use when asked about a V API, when documentation for a module or project is needed, when generating an HTML doc site, or when doc comments are missing, stale or unchecked. Does not cover the language rules (see v-lang), the build and test loop (see v-workflow), or the rest of the command surface (see v-tools).
license: MIT
---

# V documentation

`v doc` reads declarations, not prose: it documents exactly what the compiler
sees for the selected platform, and it renders the doc comments above each
declaration.

## Read the API of a module

```sh
v doc os                # a whole module
v doc os File           # one type, with its methods
v doc net.http          # a nested module
v doc mymod/            # a directory or file
v doc -all os           # include private symbols
```

The default output is ANSI text; `-no-color` gives plain text.

## Choose an output format

```sh
v doc -f md math                # markdown
v doc -f json math              # machine-readable
v doc -f html -o docs/ math     # one HTML page per symbol
v doc -o - math                 # print instead of writing a file
```

HTML output includes a search index, so `-f html -o docs/` is the way to build
a browsable documentation site.

## Document every platform

By default only the symbols available on the current platform are documented.
`-os` selects another one; `-os cross` documents all of them and notes which
platforms each symbol is limited to:

```sh
v doc -os cross os
v doc -m -os cross vlib/       # every module of a folder
```

`-m` discovers the modules of a folder, and is required for multi-module
output. A symbol filter is not available with `-m`.

## Check what you wrote

```sh
v missdoc src/              # public functions without a doc comment
v missdoc -p src/           # also private ones
v check-md README.md        # compile the V code blocks of a markdown file
v doc -check-examples os    # every example comment in a module compiles
```

`v check-md` is what catches a README snippet that stopped compiling.

## Doc comment conventions

A module overview goes in the first comment right after the module name.
Every declaration's comment sits directly above it, in present tense.
vdoc keeps the structure of the comment: blank lines, headings (`#`), lists
(`- `), tables (`|`) and fenced code blocks all survive into the output.

```v ignore
// copy_all recursively copies all elements of the array by their value,
// if `dupes` is false all duplicate values are eliminated in the process.
fn copy_all(dupes bool) {
	// ...
}
```

Examples written as `// Example: assert 1 + 1 == 2` are extracted by vdoc;
`-check-examples` compiles them, and `-unsafe-run-examples` runs them.

## Related Skills

- **The command surface**: see [v-tools](../v-tools/SKILL.md).
- **The build and test loop**: see [v-workflow](../v-workflow/SKILL.md).
- **The language rules**: see [v-lang](../v-lang/SKILL.md).
