imp is a mischievous implicit build system meant to be used in V scripts

## features
- dependencies derived from what flows take and give
- skips unchanged flows, by mtime or content hash
- pre/post hooks
- script and flow flags
- generated clean and run flows
- checks for binaries, V modules and C libraries

## example usage
```v
#!/usr/bin/env -S v run

import x.imp

const target = $if windows { 'hello.exe' } $else { 'hello' }

mut ctx := imp.new()
ctx.add_target(target)
ctx.add_flow(
	id:    'build'
	help:  'build the binary'
	takes: ['src']
	gives: [target]
	flags: [imp.Flag{ id: 'prod', help: 'optimised build' }]
	flow:  fn (self imp.Flow) ! {
		mut args := ['v', '-o', target]
		if self.flag('prod') {
			args << '-prod'
		}
		args << 'src'
		imp.system_args(args)!
	}
)
ctx.add_auto_flow(.clean)
ctx.add_auto_flow(.run)
ctx.default(['build'])
ctx.flow()
```

## flow fields
| id      | what is it |
|---------|------------|
| `name`  | display name |
| `help`  | help text |
| `cmd`   | command identity; bump it when the body changes |
| `takes` | input paths |
| `deps`  | []imp.Dep explicit dependencies |
| `gives` | output paths |
| `depfile` | file where the body writes discovered inputs |
| `restat` | restore output mtimes when content is unchanged |
| `check` | .mtime (default), .hash or .none |
| `pre`   | []imp.FlowDep run before |
| `post`  | []imp.FlowDep run after |
| `flags` | []imp.Flag read with self.flag |
| `flow`  | fn (self imp.Flow) ! |

A body can discover inputs the build script did not know about, such as C
headers from a compiler `-MD` file. Set `depfile` to the path where the body
writes a Makefile-style dependency file; imp stores the paths on success and
treats them as inputs from then on, both for skip checks and for linking the
flows that produce them. Only the part after the target separator of each line
is used (a `C:\` drive prefix stays part of the target), with line
continuations folded away - a doubled trailing backslash is an escaped one -
and Makefile escapes such as `\ ` and `$$` undone. A line without a separator
is an error, as is a file ending in an unfolded continuation. If the stored
dependencies are missing or unreadable, the flow runs rather than trusting a
skip check that cannot see them.

Set `restat: true` on a flow whose body may rewrite an output with identical
content. After the body succeeds, imp compares the content of the file outputs
with their previous values and restores the original mtimes for the ones that
did not change, so downstream mtime flows can still skip. Changed content is
left alone. Directories and symlinks are not restatted. For an mtime flow, imp
also records the successful run's input identity: paths and content hashes, not
their mtimes. Restoring the output timestamp therefore does not make the producer
itself run again until an input's content or an output actually changes.

A flow is rebuilt not only when its inputs or set flags change, but also when
the build program changes: recompiling the script, changing the flow's `cmd`
identity, or upgrading the compiler all defeat the skip check. mtime flows keep
this identity under `identity` in the state directory. Hash flows include it in their digest.

## command line
`-n` / `--dry-run` prints the flows that would run without writing outputs or
state. A planned producer update is carried through the plan, so a consumer
that would see a changed input is not reported as skipped. `-v` / `--verbose`
shows each flow's `takes` and `gives` on stderr. Both add a
`summary: N run, N skipped, N failed` line, including flows in a failed pass.
Options may appear anywhere, like flow flags. A script or flow that declares
`verbose` or `dry-run` keeps its long flag. Use `-v` or `-n` for the built-in mode in that case.

## state directory
Flow state lives under `.imp` by default. Set `ctx.cache_dir` to keep it
elsewhere, or pass `--cache-dir=<path>` on the command line. Empty paths are rejected.
Choose a dedicated directory. The input scan skips its entire contents, so using the
project root would exclude source files from the scan. A fresh state directory has
no cached digests or dirty markers.

## dependencies
`imp.Dep{path: 'gen.txt'}` links the flow producing that path and makes the
change to it invalidate the skip check. `imp.Dep{id: 'lint'}` links a flow by
name, with no shared path. `imp.Dep{after: 'gen'}` is order-only: the named flow
runs first, but changes in it do not defeat the skip check. These complement
the implicit dependencies inferred from `takes` and `gives`.

## hooks
| declaration                                | result |
|--------------------------------------------|--------|
| `imp.FlowDep{id: 'clean'}`                 | skipped along with its flow |
| `imp.FlowDep{id: 'clean', required: true}` | always runs, pre before the skip check |

A later post hook waits for the remaining post work of earlier hooks. A hook
that needs an active flow waits for that flow to produce its outputs. Cycles of
post hooks run each flow once; their pending work finishes before continuations
waiting outside the cycle resume.

## flags
| declaration                                | result |
|--------------------------------------------|--------|
| `flags: [imp.Flag{id: 'prod'}]` | `self.flag('prod')`, forces the flow to run |
| `ctx.flag(id: 'android')`       | returns a bool, also readable with `self.flag` |

## checks
`imp.check_binary(['tar'])`
`imp.check_v_modules(['ui2'])`
`imp.check_system_c_links(['mpv/client.h'], flags: ['-lmpv'])`

all return a `bool`

`panic: true` ends the build instead
