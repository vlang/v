---
name: v-tools
description: Use V tools to inspect code, maintain projects, and diagnose compiler problems.
license: MIT
---

# V tools

Most of V's command surface is reached by habit. This is the part that is not:
commands that answer a question, shrink a failure, or keep a project honest.
`v help topics` lists everything; the ones below are the ones worth knowing.

## Look at code before changing it

```sh
v ast -w a.v b.v        # watch both files and refresh their JSON on changes
v ast -p file.v         # print the AST as JSON; without -p it writes file.json
v where fn NAME         # where a symbol is declared; also struct, method, enum, const
v mod why MODULE        # which import chain pulls a module into the build
```

`v where` finds declarations only, and searches vlib as well as the project;
`-mod main` keeps it to the project. Where a symbol is used is answered by the
`v_references` tool of the MCP server.
Search for complete names, omitting type parameters for generic functions and methods.
The `-vis` and `-mut` filters preserve source line numbers.

Use `-mod net.http` for a nested module. `-dir` searches recursively on its own.
With both `-dir` and `-mod`, only files directly in the selected folders are searched.
The default search skips missing installed module directories.

`v mod why` is the one that answers a question people otherwise guess at: nothing
in `v.mod` records what a build actually reaches, so a dependency can outlive the
code that needed it.

Through the MCP server the same ground is covered with less shell work; see
v-mcp.

## Audit the unsafe surface

```sh
v unsafe-report vlib/v       # per-file counts, worst files first
v unsafe-report -j vlib/v    # the same report as JSON
v unsafe-report -f vlib/v    # exit 1 when anything is reported
v unsafe-report -d ffi,asm vlib/v  # exit 1 when a chosen category is non-zero
v unsafe-report -m 100 vlib/v     # exit 1 above a total budget
```

It counts tokens, not types: `unsafe`, `C.` calls, `asm`,
`@[direct_array_access]`, and `#include`/`#flag`/`#pkgconfig`. That means it
also runs on code that does not compile, and the counts point at the files to
review; they are not a safety proof.

## Shrink a compiler error

```sh
v reduce -m 'text of the error' file.v   # the smallest source that still errors
```

Without `-m`, `v reduce` only looks for a C compilation error, so a checker error
such as `unknown function: nope` needs its text passed in. The reduction lands in
`rpdc_<file>.v` (`rpdc_bad.v` for `bad.v`) in the current directory. Pair it with
`v bug`, which opens a prefilled issue, and the report carries a minimal
reproducer instead of the file you happened to be editing.
The report uses longer Markdown fences around source or output containing triple backticks.

## Prove it, don't only test it

```sh
v verify file.v                               # contracts, assertions, arithmetic
v verify --allow-skips path/to/module          # accept partial coverage
v verify --solver-kind cvc5 --solver cvc5 file.v
v verify --jobs 4 file.v                      # four solver processes at once
```

`v verify` proves `requires`/`ensures` contracts, assertions and scalar
arithmetic safety with an SMT solver; it needs Z3 or cvc5 installed. It answers a
different question from `v test`: the tests check the inputs they name, and the
verifier checks every input the preconditions allow. Exit 3 means partial
coverage, so read the skip list. See [v-verify](../v-verify/SKILL.md).

## Measure test coverage

```sh
v -no-skip-unused -coverage vcov/ test ./   # record what the run entered
v cover vcov/                               # one percentage per file
v cover vcov/ -H                            # the hottest lines
v cover vcov/ --lcov out.info               # the format CI tools read
v cover vcov/ --uncovered                   # `path:line function` per untested function
v cover vcov/ --functions                   # every function, covered or not
v cover vcov/ --json report.json            # machine-readable, both levels
v cover vcov/ --fail-under 80              # exit non-zero below 80% total coverage
v cover vcov/ --write-tests --filter dir/   # the test bodies it is missing
```

Two steps: the run records, `v cover` reads. Delete the directory between runs —
the counters are appended, so a stale one reports coverage that no longer
exists.

`--write-tests` generates a `test_` function per untested function, beside its
source, as a starting point and not a test: a call with zero values and a
`// TODO:` line. It appends to an existing `_test.v`, leaves a test function
that is already there alone, and refuses without `--filter`, because a coverage
directory holds every file a run reached.

See [v-testing](../v-testing/SKILL.md) for the details.

## Project hygiene

```sh
v missdoc src/          # public functions with no documentation comment
v check-md README.md    # are the ```v blocks in this markdown correct?
v bump --patch          # or --minor / --major; bumps the version in v.mod
v git-fmt-hook install  # format on commit
```

`v bump` preserves LF and CRLF line endings and does not add a missing final newline.

`v check-md` is worth knowing about specifically: it compiles the V examples in a
markdown file, which catches a snippet that stopped compiling long after anyone
looked at the prose. It also runs an example that contains an `assert`, so write
the result an example shows as an `assert`, and the check keeps it true; mark an
example that cannot run there with `v norun`. `v missdoc` takes `-p` to include
private functions and `-t` to include function tags. The private check skips `main`
but includes names such as `main_loop`.

## Embed binary files

```sh
v bin2v -m main -w assets.v assets/logo.png assets/font.ttf
```

Writes each file into `assets.v` as a byte-array constant (`logo_png`, with its
length in `logo_png_len`), so a program carries its images and fonts instead of
reading them from disk at runtime. Without `-w` the source goes to stdout. The
constants are private, so generate them into the module that uses them. For a
single file, `$embed_file('assets/logo.png')` does the same at compile time.

For example, `1 logo@2.bin` becomes `asset_1_logo_2_bin`. Choose distinct resource names,
including the generated `_len` constants, or the tool reports a collision.

```v
import os

fn main() {
	dir := os.join_path(os.vtmp_dir(), 'bin2v_example_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	input := os.join_path(dir, '1 logo@2.bin')
	os.write_file(input, 'ab')!
	cmd := [@VEXE, '-no-prod-options', 'bin2v', input]
	result := os.exec(cmd)
	assert result.exit_code == 0
	assert result.output.contains('const asset_1_logo_2_bin = ')
	os.write_file(input + '_len', 'cd')!
	assert os.exec([...cmd, input + '_len']).exit_code != 0
}
```

For an empty `empty.bin`, `v bin2v` generates these two constants.

```v
const empty_bin_len = 0
const empty_bin = []u8{}

fn main() {
	assert empty_bin.len == empty_bin_len
}
```

## Shell integration

```sh
v complete setup bash   # print the completion setup script; bash, fish, zsh, powershell
```

Completion suggests tool names such as `time`, `timeout`, `diff` and `skills`.
The generated scripts quote the V executable path so it can contain spaces.
To load it from Bash's startup file, add
`source /dev/stdin <<<"$(v complete setup bash)"` to `~/.bashrc`.

## Time, repeat, retry

`v repeat -O` shows the current run's output. In a template, `-p arg=a=1,b=2`
expands `{arg}` to `a=1` and `b=2` and leaves unrelated braces intact.

```sh
v time CMD              # how long CMD took, and what it exited with
v repeat CMD...         # repeat commands and collect statistics
v retry CMD             # rerun until it succeeds, for up to 10 retries or 15 minutes
```

`v retry` is the one to reach for when a flaky network call or a busy port is the
thing in the way. The attempt limit (`-r` or `--retries`) must be at least 1.
Use `-t` to set the timeout. With redirected input, a timeout also stops the
running command. Use `v time` to compare the cost of two approaches.

## Compiler upkeep

```sh
v up                    # update V itself
v clean                 # remove what a default build leaves behind
v env                   # the environment variables that steer the compiler
```

On Windows, `v up`, `v wipe-cache`, `v clean`, `v ls` and `v build-tools` can ask before
stopping a running tool or program that blocks replacement. Use `--no-mcp` to skip the check.
Use `--kill-mcp` only when you intend to stop matching processes without a prompt.

`v env` is the first thing to read when the compiler or one of its tools behaves
differently on another machine, because most of that behaviour is an environment
variable. `v help build-c` documents the C-backend flags — `-cc`, `-glibc`,
`-musl` — when the C toolchain itself is the thing in question.

To inspect a program rather than the compiler stages, run
`v -profile run.txt run file.v`, then `v profile --filter main__ run.txt`.
Compare matched runs with `v profile --base before.txt after.txt`.

For compiler stage profiling, pass an option directly to the existing compiler:

```sh
v -v file.v
v -show-timings file.v
v -show-instructions file.v
```

`-v` includes a verbose parsed-source inventory. `-show-timings` prints the stage summary;
`-show-instructions` also reports retired CPU instructions on macOS, and timings elsewhere.
`-show-timings` also prints two indented sub-phase rows when the work runs: `template instances`
under `monomorphize`, and `inline pass` (V's SSA inliner) under `optimize` in native/wasm `-prod`
builds. Clang's own inliner spans come from `-cflags -ftime-trace`.
`-show-regalloc-stats` reports register allocation totals for native backends.

```v norun
import os

fn main() {
	// A build that specializes generics reports the `template instances` row.
	args := [@VEXE, '-show-timings', '-nocache', '-o', 'generic_prog', 'generic.v']
	res := os.exec(args)
	assert res.exit_code == 0
}
```
With `-b arm64`, add `-v` to see per-function statistics.
With `-b amd64`, use `-prod` to enable register allocation. AMD64 reports totals only.
The old `v tracev` command is retired and exits with an error directing you to these options.
They report aggregate stages, not the old detailed parser, checker, or generated-C traces.

## Other commands worth knowing

`v watch` rebuilds on source deletions and rapid saves within one second.
After a change it also watches newly imported modules.

```sh
v ls                    # install and run the V language server
v repl                  # the V REPL
v watch file.v          # rebuild when the sources it needs change
v crun file.v           # build and run, keeping the executable
v tool NAME             # run a tool module by name
v share file.v          # send a .v file to the V Playground
v download URL          # fetch a file over http or https
v symlink               # put v on PATH
```

`v download` infers the filename from the URL path, ignoring the query and fragment.
Use `-r 0` for a single attempt or `-r 1` to retry once. A relative `-t out` selects
the `out` folder for download, execution and removal. Requested hashes print before execution.

`v download -RD URL` also runs the downloaded file with `v run` and deletes it
afterwards. That executes remote code, so read the file first.

Package management is `v search`, `v show`, `v list`, `v outdated`, `v update`,
`v upgrade` and `v remove`, over the VPM registry.

## The command that installs this skill

```sh
v skills list           # what is bundled, and what is installed
v skills add v-tools    # install one
v skills update         # refresh what a new V revision changed
```

## Related Skills

- **Scripts**: see [v-scripts](../v-scripts/SKILL.md) for `.vsh` script mode and
  its executable cache.
- **The build and test loop**: see [v-workflow](../v-workflow/SKILL.md).
- **The language rules**: see [v-lang](../v-lang/SKILL.md).
- **Reading a project through the compiler**: see [v-mcp](../v-mcp/SKILL.md) for
  declarations, references and diagnostics without shell commands.
