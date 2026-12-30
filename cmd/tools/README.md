# Command line tools

V runs bundled tools with `v <tool> [arguments]`. The compiled `cover` and `gret`
executables also accept their arguments directly, including the first option or path:

```sh
v cover --version
v -o cover cmd/tools/vcover
./cover --version
```

Release archives can include a prebuilt formatter. `v fmt` uses it when the manifest matches
the installed V and native sources and no custom tool build flags are needed. A missing or
incomplete manifest disables bundled reuse. The formatter looks for implied imports in the
installed `vlib` after relocation. Set `VTOOLS_NO_CACHE=1` to bypass both
the bundled formatter and the tool cache. Most cached tools and `v ls --source` try a production
build first and retry a plain build if production compilation fails. The `v self` helper skips
this extra attempt because replacing the compiler invalidates its cache key. An explicit
`v -prod self` still builds a production compiler.

In the REPL, braces inside quoted strings and rune literals leave block indentation unchanged.

On Unix, `v symlink` leaves the destination in place when it already names the running compiler.

When a search returns no results, `v quest confirm`, `fix`, and `implement` report which
issues they searched for (still unconfirmed, open, or feature requests, respectively).

`v quest solve` saves one report to `bug-<issue_id>.md` or the path given by `--output`.
It leaves other reports and notes in the current directory untouched.

`v doctor` refreshes its comparison with `V_REPO/master` using a bounded Git fetch.
Use `v doctor -skip-github` to skip that fetch.

Shell completion suggests commands after `v`, global flags, or `help`, for example
`v -prod ru<Tab>` and `v help ru<Tab>`. It suggests paths after a command such as `v run`.
For example, `v run e<Tab>` completes an `examples/` directory when it exists.

`v doc` includes V functions and methods declared without a body.
For example, run `v doc builtin array.filter` to see the signature of `array.filter`.

The doc-comment punctuation checker accepts sentences wrapped across comment lines.
The summary must contain a period before any example or code block.

`gret` runs on Linux. Both `v gret --version` and a compiled `gret --version` report
the version. Running either form without arguments prints its usage and exits with status 1.
Each app gets its own capture environment and the union of default and app regions.
Shader and region extraction failures stop capture and show the failing command's output.
Comparison accepts trailing slashes, skips shader builds and matches each app's own frames.

`v test` forwards `VFLAGS` once to each test compilation in strict compiler mode.
Option/value pairs retain their order, and quoted arguments such as a `-cflags` value
containing spaces remain one argument. A standalone `vtest` executable also accepts
compiler flags from `VFLAGS`; strict mode clears the variable before running test binaries.

`regress` passes the entire `--command` value to `oldv` as one argument. It stops on Git errors,
resets its bisect to restore your starting branch or detached HEAD, and leaves an existing
bisect session alone.

On Windows, `v doctor` uses PowerShell's `Get-CimInstance` when WMIC cannot report the CPU
or operating system.

Old compiler tools validate revisions against the local source repository when available.
A cached compiler reports the commit of its own checkout.
