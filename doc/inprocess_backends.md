# In-process backends

An in-process backend is a V module that generates code inside the compiler
process. It is selected with an explicit flag, compiled into an on-demand
compiler, and cached like the other optional backends.

This is the first, experimental step of the backend contract in
[the pluggable targets and backends RFC](https://github.com/vlang/rfcs/pull/44)
and [vlang/v#35055](https://github.com/vlang/v/issues/35055).

```sh
v -backend-source examples/backend/inprocess_demo -b demo hello.v
```

`-backend-source <dir>` names the directory holding the backend sources and
`-b <name>` selects it by the name the backend reports. A backend is code, so
it is only ever compiled in when the flag is given.

## The interface

The contract lives in `vlib/v/backend` (module `v.backend`):

```v ignore
pub enum ArtifactKind {
	object
	executable
	assembly
	c_source
}

pub struct Artifact {
pub:
	kind ArtifactKind
	path string
}

pub struct Context {
pub:
	target      pref.Target
	prefs       &pref.Preferences
	output_path string
	ast         &flat.FlatAst
	user_files  []string
}

pub interface Backend {
	api_version() int
	name() string
	supports(target pref.Target) bool
	generate(ctx &Context) !Artifact
}
```

- `api_version` is the version of this contract the backend was written for.
  The driver refuses a backend whose version differs from the compiler's,
  naming both.
- `name` is the value `-b` uses to select the backend.
- `supports` decides whether the backend can generate code for the resolved
  target. The driver refuses a target the backend does not support.
- `generate` produces exactly one artifact. Returning an error is reported as
  `backend `<name>` failed: <message>`.

The `Context` fields are read-only:

- `target` is the fully resolved target (`os`, `arch`, ABI, data model, ...).
- `prefs` is the resolved compiler configuration, including `-d` defines, the
  selected C compiler and the requested output path.
- `output_path` is the final output file: the `-o` value when given, otherwise
  a name derived from the input in the working directory.
- `ast` is the program's flat AST after parsing, import resolution, type
  checking, reachability analysis, transformation and monomorphization: the
  same tree the built-in C generator receives. The driver owns it and keeps it
  alive for the whole call; the backend must only read it.
- `user_files` are the V sources the request compiles: the entry file, extra
  test inputs and the files a directory input lists. They tell the program's
  own code apart from builtin, prelude and imported code in `ast`.

`v.backend.api_version` versions the interface. It is `1` for this contract.

## Writing a backend

The source directory holds a V module named `backend` with a
`pub fn new_backend() v.backend.Backend` factory. The launcher's generated
alias makes `import backend` resolve to it wherever the sources live, so the
directory itself does not have to be named `backend`:

```v ignore
module backend

import v.pref
import v.backend as vbackend

pub struct MyBackend {}

pub fn new_backend() vbackend.Backend {
	return MyBackend{}
}

pub fn (b MyBackend) api_version() int {
	return vbackend.api_version
}

pub fn (b MyBackend) name() string {
	return 'mybackend'
}

pub fn (b MyBackend) supports(target pref.Target) bool {
	return true
}

pub fn (b MyBackend) generate(ctx &vbackend.Context) !vbackend.Artifact {
	// Write ctx.output_path or a file of your own, then describe it.
	return vbackend.Artifact{
		kind: .c_source
		path: 'out.c'
	}
}
```

The module is named `backend`, like the interface it implements, so import
the interface with an alias (`import v.backend as vbackend`); V rejects an
import whose name equals the importing module's own name.

## The registry

Registration is a generated list, not runtime reflection. For

```sh
v -backend-source <dir> -b <name> ...
```

the launcher (`cmd/v`):

1. hashes every file below `<dir>` (SHA-256 over the sorted relative names and
   contents),
2. writes a generated registry below the temporary directory, never into the
   source tree:
   - `<build>/backend/alias.v` makes `import backend` resolve to `<dir>`,
     wherever the sources live,
   - `<build>/inprocess_backend_registry/registry.v` imports the module and
     exposes `registered_backends()` (a list selected by name), with the
     source hash as `source_id`,
3. builds, or reuses, a cached compiler with `-d inprocess_backend` and a
   module search path containing the generated registry,
4. runs that compiler with the original arguments.

Inside that compiler, `vlib/v/driver/inprocess_backend.v` imports the registry
under `$if inprocess_backend ?`, selects the backend whose name matches `-b`,
and runs it after the front end, on the checked flat AST.

## Cache key

The on-demand compiler is stored in the existing tool cache. Its key covers
the V executable, the `cmd/v` sources and the build arguments, which include
the generated registry path and the backend's content hash. The registry also
records that hash as `source_id`, and the cache manifest records the complete
source closure of the build: every backend file, the generated registry, and
the directories holding them, each with its stamp. Editing, adding or removing
a backend source file therefore invalidates the cached compiler; a stale
compiler is never reused.

## Security

- A backend runs in the compiler process with the user's privileges. Treat
  `<dir>` like any other code you build: read it before running it.
- It is enabled only by the explicit `-backend-source` flag. Nothing in a
  `v.mod`, a target file or a downloaded module enables it implicitly.
- There is no download step and no automatic discovery of backend sources.
- `-v` prints the backend name and the artifact it produced, and the C
  toolchain command when one runs.

## Versioning

The interface carries `v.backend.api_version`. Every backend declares the
version it implements through `api_version()`, and the driver refuses one that
differs from the compiler's, naming both versions. The contract is experimental:
it can change until it is documented as stable. This version also exposes
`Context.ast` and `Context.user_files`.

## Limits

This first implementation is deliberately small:

- The backend receives the resolved target, preferences and the checked flat
  AST, not SSA. SSA is built only on the native backend path; handing it to a
  backend on the C path would need the driver to build and own it first, which
  is the remaining limit of this contract.
- The backend runs after the front end, so the input must be a program the C
  front end accepts. A backend cannot rescue source that fails parsing or
  checking.
- Artifact handling is minimal: an `executable` is installed at the output
  path, and `object`/`assembly`/`c_source` are either installed (when `-o`
  names the matching raw extension, e.g. `.o` or `.c`) or handed to the
  selected C compiler. The generated artifact must be self-contained; V's own
  runtime libraries and C flags are not applied to it. The C toolchain step
  supports gcc, clang and tcc; MSVC is refused because its command line
  differs. Compilation and linking require the host OS, architecture and ABI. For other
  targets request a matching raw artifact. C and assembly inputs can also be compiled
  to host objects with `-o file.o` or `-o file.obj`.
- There is no sandboxing beyond the explicit flag: the backend is compiler
  code.
- A compiler built for one backend directory cannot switch to another at
  runtime; the launcher builds a compiler per backend location.
