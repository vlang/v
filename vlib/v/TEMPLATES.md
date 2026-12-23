V allows for easily using text templates, expanded at compile time to
V functions, that efficiently produce text output. This is especially
useful for templated HTML views, but the mechanism is general enough
to be used for other kinds of text output also.

# Template directives

Each template directive begins with an `@` sign.
Block directives are line-based: start with `@if`, `@for`, or `@else` on their own line,
then close the block with `@end`, `@endif`, or `@endfor`.
HTML templates also support brace-delimited control blocks, so `@if cond { ... }`,
`@else { ... }`, and `@for item in items { ... }` can be closed with `}` instead.
Inline one-line bodies like `@if cond { <span>shown</span> }` are supported too.
Other directives only have `''` (string) parameters.

For example:

```html
@if bool_val
    <span>This is shown if bool_val is true</span>
@end
```

... renders as:

```html

    <span>This is shown if bool_val is true</span>

```

... which is less readable.

## if

The if directive consists of the `@if` tag, the condition
(using the same syntax as in V), and a block of template content.
Close the block with `@end` or `@endif`.
In HTML templates, you can also use a brace-delimited block and close it with `}`.

```
@if <condition>
    ...
@end
```

### Example

```html
@if bool_val
    <span>This is shown if bool_val is true</span>
@end
```

```html
@if bool_val {
    <span>This is shown if bool_val is true</span>
}
```

You can also use `@else`:

```html
@if bool_val
    <span>This is shown if bool_val is true</span>
@else
    <span>This is shown if bool_val is false</span>
@endif
```

The first example would result in:

```html
    <span>This is shown if bool_val is true</span>
```

## for

The for directive consists of three parts, the `@for` tag,
the condition (same syntax like in V) and the template block,
where you can write text, rendered for each iteration of the loop:

```
@for <condition>
    ...
@end
```

In HTML templates, you can also use `@for <condition> { ... }` and close it with `}`.

### Example for @for

```html
@for i, val in my_vals
    <span>@{i} - @{val}</span>
@end
```

The first example would result in:

```html
    <span>0 - "First"</span>
    <span>1 - "Second"</span>
    <span>2 - "Third"</span>
    ...
```

You can also write (and all other for condition syntaxes that are allowed in V):

```html
@for i = 0; i < 5; i++
    <span>@{i}</span>
@end
```

## include

The include directive is for including other text template files (which will be processed as well)
and consists of two parts, the `@include` tag and a following `'<path>'` string.
`@include` is a textual paste into the caller's scope; that form is available in
`$tmpl`/`$veb.html` only. In `$html`, use the typed call form `@include('path', args)`
instead (see below).
The path parameter is relative to the template file being called.

### Example for the folder structure of a project using templates:

```
Project root
/templates
    - index.html
    /headers
        - base.html
```

`index.html`

```html

<div>@include 'header/base'</div>
```

> If the suffix is omitted, `.html` is appended. Any text template extension can be
> included. The path is resolved relative to the including template, with a fallback
> to the nearest `templates/` root.


## js

The js directive consists of two parts, the `@js` tag and `'<path>'` string,
where you can insert your src

```
@js '<url>'
```

### Example for the @js directive:

```html
@js 'myscripts.js'
```

`@js` and `@css` are `$tmpl`/veb conveniences. `$html` does not support them: write
`<script src="...">` and `<link rel="stylesheet" href="...">` explicitly. In `$html`,
`@import` in the template header is a V module import (see below); inside `<style>` or
after the first content line it is a literal CSS at-rule, not a template include. Use
`@include(...)` for composition in `$html`, or `@include 'path'` in `$tmpl`/`$veb.html`.

# Variables

All variables, which are declared before the $tmpl can be used through the `@{my_var}` syntax.
It's also possible to use properties of structs here like `@{my_struct.prop}`.

`$html` uses `@{my_var}` only. In `.html` templates, `@(...)` and bare `@my_var` are
veb syntax and are reported as errors there. In `$html`, a literal `@` is `@@`; `$` is
always literal text, so `${my_var}` is rendered as written; `//` is not a comment and is
also literal text. HTML comments in `.html`
templates, including multi-line comments, are literal: `@{...}` inside `<!-- ... -->`
is not interpolated. `@endif` and `@endfor` are accepted as aliases of `@end`.

`.html` and `.htm` files passed to `$html` use HTML mode. Every other extension (`.txt`,
`.svg`, etc.) uses simple text mode: `@{...}`, control directives, and `@include(...)`
still work, but HTML tags, comments, and raw-text elements are not parsed and the `@`
diagnostics above do not run. Write `@@include(...)` for a literal `@include(...)` in
simple text mode. In `.svg`, `<script>`, `<style>`, and CDATA are not treated as raw
text: directives and `@{...}` interpolation apply inside them as in the rest of the
template.

`$html` keeps HTML literal: veb's tag sugar (`.class {`, `#id {`, `span.class {`) is
not active there; those lines render as text. Use real tags in `$html`.

Inside the HTML raw-text elements `<script>`, `<style>` and `<textarea>`,
template directives (`@if`, `@for`, `@include`, `@import`, `@params`, ...) are literal
text, not directives; `@{...}` interpolation still works. Tags inside `@{...}`
interpolations, HTML comments and quoted tag attributes do not open or close raw-text
elements.

`$html` and `@include` name the template file exactly, extension included
(`$html('page.html')`, `@include('card.html', item)`); nothing is appended, and a path
without one is reported with the intended name as a hint. Both resolve the path
relative to the calling file (`$html`) or the including template (`@include`), then try
that directory's `templates/` subdirectory, the nearest `templates/` root, and the
nearest `v.mod` root. Every `$html` template becomes a function: without `@params` it
takes no arguments and cannot see the caller's locals. Template bodies and `@params`
are compiled in their own template context: they see `builtin`, the template's own
header `@import`s, and an implicit `import x.templating.html as html`, but not the
caller's imports, globals, or locals. Put template-local module imports in the header,
before the first content line; `@import` and `@params` may appear in any order:
`@import math`, `@import views as v`, `@import web.models { Page }`. Imports resolve
relative to the template file's real path, never the caller's directory. The implicit
`html` alias may be shadowed by declaring another `html` import; compiler-generated
escaping and trust calls use a private internal alias, so callers may alias
`x.templating.html` however they like. For shared templates, pass trusted values as
params and import the parameter types in the template header. A nested `$html`/`$tmpl`
call inside a template body (including `@{...}`) is not supported; use `@include` for a
typed partial (it is expanded before the generated V function is parsed). An optional
`?html.Html` is trusted when present and renders as an empty string when `none`;
`?string` is escaped and a `none` of any type renders as
an empty string. `html.Html` is a nominal struct, not a `string` alias: a plain
`string` is rejected where `html.Html` is expected, `h.str()` returns the underlying
string, and `html.raw(s)` constructs a trusted value. Sum types containing `Html` are
escaped through `.str()` unless matched explicitly. `html.Html` and `veb.RawHtml` are
distinct trust types: `$veb.html` trusts only `veb.RawHtml`, so an `html.raw(...)`
value passed to `$veb.html` is escaped; convert explicitly when mixing the two
primitives.

In `$tmpl`/`$veb.html`, expressions in `@{...}` and `${...}` can contain single-quoted
or double-quoted strings, including escaped quotes and nested braces; `$html` uses
`@{...}` only. Each interpolation on a line is handled separately:

```html
<div>@{name} @{greet('world')}</div>
<div>@{if selected { 'yes' } else { 'no' }}</div>
```

# Escaping

The `@` symbol starts a template directive. If you need to use `@` as a regular 
character within a template, escape it by using a double `@` like this: `@@`.

In `$html`, `$` is always literal: `${name}`, `$$`, and `$5` are all rendered as
written. In `$tmpl`/`$veb.html`, `$$` is a literal dollar: `$${name}` renders
`${name}` instead of interpolating `name`, and `$$5` renders `$5`.
