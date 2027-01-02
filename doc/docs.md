# V Documentation

(See https://modules.vlang.io/ for documentation of V's standard library)
(See also https://docs.vlang.io/introduction.html, which has the same information as this document,
but split in separate pages for each section, for easier reading on mobile devices)

## Introduction

V is a statically typed compiled programming language designed for building maintainable software.

It's similar to Go and its design has also been influenced by Oberon, Rust, Swift,
Kotlin, and Python.

V is a very simple language. Going through this documentation will take you about a weekend,
and by the end of it you will have pretty much learned the entire language.

The language promotes writing simple and clear code with minimal abstraction.

Despite being simple, V gives the developer a lot of power.
Anything you can do in other languages, you can do in V.

## Language specification

V does not yet have a separate formal language specification document like the Go spec.

Until V 1.0, the language reference is defined by:
* This document (`doc/docs.md`) for syntax and semantics.
* The compiler implementation in `vlib/v/`.
* The executable language tests in `vlib/v/tests/`, `vlib/v/parser/tests/`,
  `vlib/v/checker/tests/`, and `vlib/v/slow_tests/inout/`.

When documentation and implementation diverge, compiler behavior and tests are the source of truth.

## Installing V from source

The best way to get the latest and greatest V, is to install it from source.
It is easy, and it takes only a few seconds:
```bash
git clone --depth=1 https://github.com/vlang/v
cd v
make
```

Note: If you are on windows, outside of WSL, run `makev.bat` instead of `make`, in a CMD shell.
Note: On Ubuntu/Debian, you may need to run `sudo apt install git build-essential make` first.

For more details, see the
[Installing V](https://github.com/vlang/v/blob/master/README.md#installing-v-from-source)
section in the README.md.

## Upgrading V to latest version

If V is already installed on a machine, it can be upgraded to its latest version
by using the V's built-in self-updater.
To do so, run the command `v up`.
This also refreshes the bundled TCC binaries used for fast C compilation.
It asks the TCC repository which revision the bundle's branch is at; when that has
not changed, the TCC checkout is not fetched or rewritten, and `v up` reports that
TCC is already up to date.
On Linux, an older compatible TCC bundle stays in place while its upstream revision
is unchanged and it still passes the host compatibility check. Repeated updates
preserve its file metadata. When no commit of an unchanged branch suits the host,
V keeps using the system compiler without checking the branch again; run
`make fresh_tcc` to check it again, for example after upgrading the system.
On macOS, TCC builds use its runtime thread fence directly, including when
preprocessed C identifies ARM64 with `__arm64__` alone.

After a successful update that changes the V checkout or TCC, or rebuilds the compiler,
`v up` runs `v wipe-cache` to clear module, object, temporary, and compiled tool caches.
When nothing changes, the caches are preserved. If the TCC revision cannot be determined,
the caches are cleared conservatively.
Subsequent builds recreate the caches they need. Previously recorded build
configurations and test selectors are not replayed. A failed cache cleanup
makes `v up` fail.
On Windows, the cached updater exits before its launcher wipes the caches,
so the running executable does not block cleanup. Cleanup failures are returned
by the launcher.

`v wipe-cache` wipes a tool cache folder entry by entry, so that a tool being built alongside the
wipe, or alongside `v up`, keeps its entry and its lock file, and does not make the cleanup fail.
Everything else in `VTMP` is removed as before, the object files that a build in progress writes
to `<VTMP>/v3_thirdparty_objs` included, so a build that still needs them can fail. What the wipe
keeps for a build in progress, or because another account owns it (see below), does not fail the
wipe; anything else that should go and stays does, and the wipe names it. A dry
run fails too where a tool cache folder cannot be opened or looked into, or where the lock file of
a tool cannot be used; whether something could be removed it cannot tell without removing it:

* The entries of a tool that another process has locked at that moment (a build in progress)
  stay, and the output names the tool. The wipe holds the build locks it takes until it is done
  with the folder, so a build that starts meanwhile waits. When the system refuses the lock for
  another reason, as where a file system has no locks, the entries stay too, for no build that is
  known of, and fail the wipe, which names the lock file and the reason.
* Lock files (`.<tool>.<user id>.toolcache.lock`) stay, whoever owns them, so a tool cache
  folder stays after a wipe. A tool without a lock file gets one before its entries are removed.
  A link or a folder with such a name is ordinary content.
* A lock file that cannot be opened is set to mode 0600 (on Windows its read-only flag is
  cleared), so that it can be locked again; when one still cannot be opened then, such as one
  that another program holds open on Windows, the entries of its tool are kept and fail the wipe,
  which names the file. Outside Windows this is done only where nobody else could swap the file
  for a link: its folder is yours or root's, others cannot write to that folder or only with the
  sticky bit, and the file is yours and has no other hard link. Run as root, the wipe repairs
  another user's lock file only in a folder that no other account can write to, sticky bit or
  not. Otherwise the file is left as it is, and the entries of its tool are kept and fail the
  wipe, which names the file: those entries stay for no build. So do the entries of a tool whose
  lock file cannot be made, or whose lock file's name is taken by something that is no regular
  file and is not the wipe's to remove. A dry run assumes that a lock file can be made, and takes
  one that cannot be opened as usable after setting its mode only when its mode (on Windows its
  read-only flag) is what keeps it shut; a file system mounted read-only, or a file marked
  immutable, it cannot tell from that.
* Where no entry of a tool is there, a lock file of it that cannot be opened or locked keeps
  nothing that should go, so it does not fail the wipe: the summary names the tool. It does fail
  it where setting the lock file's mode fails, since builds could not lock it either, and where
  the lock file alone keeps a folder V moved aside (see below) from being removed.
* In a folder that is yours alone (you own it, and neither its group nor others can write to
  it), everything else is removed, whoever owns it. In any other folder the wipe goes through,
  only what you own is removed: what another account owns there stays, whatever its name, with
  all that is in it, and does not fail the wipe; the output counts it, or names it. That holds in
  a tool cache folder, where such items are guarded by build locks the wipe cannot take; at the
  tool cache folders the wipe knows and the `.untrusted-*` names next to them (see below); and in
  `VTMP`, `VCACHE` and `V3CACHE` and the folders in them that lead to a tool cache folder. It
  does not hold inside a folder that the wipe removes whole, as it removes what a cache folder
  holds besides tool cache folders: there it fails on what it cannot remove. Run as root, the
  wipe removes what any user owns, and takes each entry under the build lock of the user who
  built it. On Windows, where the ACL of a folder decides who can write to it, every folder counts
  as yours alone. In a folder that others can write to without the sticky bit, which V never
  builds in, another account can still swap a name for one of its own between the wipe's look at
  the owner and the removal.
* A folder V moved aside, `<folder>.untrusted-<seconds>-<pid>`, is wiped the same way. Nothing is
  built in it any more, so once nothing in it is kept, the lock files the wipe holds are removed
  too, and then the folder itself; when they cannot be removed, the wipe fails. A lock file of
  another user stays there, and the folder with it, unless the wipe runs as root, which holds the
  build locks of every user. Any other `<folder>.untrusted-*` folder is wiped like a tool cache
  folder.
* A folder V builds tools in (the one `VTOOLS_CACHE_DIR` names, or a default one) stays, even
  when the wipe leaves it empty, and so do the folders on the way to one: a build makes them some
  steps before it makes its lock file, and would fail on a folder removed in between. Any other
  tool cache folder that the wipe leaves empty is removed.
* A name the wipe cannot look at (when it runs out of file descriptors, for example) stays, and
  the wipe fails: it could be a lock file that a build holds. On Windows so does a name that no
  Windows path reaches, which WSL can make: Windows drops the dots and spaces at the end of a
  name, so `tools.` reaches `tools`, and takes some names as devices, such as `nul`, which names
  depending on its version. The wipe asks Windows which names those are. The tools pass fails on
  such a name next to a tool cache folder, and a dry run fails on one where the real run would.
  A folder whose listing the system ends with an error fails the wipe too. On Windows the listing
  stops at such an error as if the folder ended there: what it did not list stays, and the wipe
  fails only where the folder itself has to go.
  A setting is taken as Windows takes it: `C:\cache\tools.` names `C:\cache\tools`.
* A `VTOOLS_CACHE_DIR` that is a symbolic link is left as it is, and the wipe does not follow
  it, also when it is written with a separator or `/.` at its end; the output says so. The wipe
  follows no link at a place it wipes, since it cannot tell your own link from one that another
  account put in a folder you share. On Windows it looks at each folder by its path and then
  removes what is in it by path, so a link that someone swaps in for a folder in between is
  followed; keep the cache folders where only you can write there. Set `VTOOLS_CACHE_DIR` to the
  folder itself to have it wiped. Links in the folders above those places are followed, as
  builds follow them: when the `VTMP` path is a link, `--tools` wipes the `tools` folder behind
  it, where builds go too.
* With `--dry-run` or `--verbose`, the list of tool cache candidates tells what a build would do
  with each folder. Like a build, it looks through a link, and it finds out whether a folder can
  be written to by making a file in it and removing it again.

A tool cache folder inside another folder being wiped (`<VTMP>/tools`, or `VTOOLS_CACHE_DIR`
when it points into `VTMP`, `VCACHE` or `V3CACHE`) gets the same treatment whether or not
`--tools` is given, so `v wipe-cache --vtmp` also keeps the entries and lock files of running
builds. This covers the tool cache folders the wipe knows: the one that its own
`VTOOLS_CACHE_DIR` names, the default ones, and the `.untrusted-*` folders next to them. Outside
Windows such a folder, or anything else at such a name, that belongs to another account and lies
in a folder others can write to (`VTOOLS_CACHE_DIR=/tmp/vtools`, for example) is not one of
them: V never moves another account's folder aside there, and anyone who can write there can
put one. Every pass leaves it as it is, whatever its name, and the tools pass says so; run as
root, the wipe takes it. A tool cache folder that only the `VTOOLS_CACHE_DIR` of another process
names is removed with the folder it lies in. The folder a `VTOOLS_CACHE_DIR` link leads to is
known too, since builds use it, also when a build moves the link aside during the wipe: when it
lies inside `VTMP`, `VCACHE` or `V3CACHE`, the wipe of that folder comes to it without the link,
and wipes it entry by entry like any tool cache folder. A folder is the same folder however a
setting spells it: with `..` after a link (taken as the system takes it when the wipe starts),
with a separator at its end, in another case on a file system that ignores case (as Windows and
macOS do by default), and on Windows by its short name, or with dots or spaces at its end. On
Windows a setting whose last name holds `*`, `?`, `<`, `>` or `"` names no
folder, also none that a folder search would take it to match. A setting given as a
relative path is taken from the folder the wipe is started from; on Windows, as Windows takes it,
`C:cache` from the folder that is current on drive `C:`, and `\cache` from the root of the current
drive. When that folder has no name (it
was removed, or a folder above it may not be read), the wipe fails and says so. `v up` takes such
a setting the same way before it enters the V folder, for its own builds and for the wipe it
runs, and stops when the folder it was started from has no name. A wipe that is not asked to wipe
the tool caches makes none of their folders, and needs none of them.

Outside Windows, a build moves a default tool cache folder aside when it does not trust it (a
symbolic link there included), and builds in a new folder at the same path. The wipe knows a tool
cache folder by where it lies, works out where that is each time a pass comes to it, and decides
what to do there from what it finds when it opens it. A place where such a folder lay earlier in
the wipe stays known: when a link on the way to it goes, moved aside by a build or removed by
the wipe itself, builds that went through the link still work in the folder it led to. So the
build in such a new folder is kept whenever the folder appears, and so is a build in a tool
cache folder the wipe knows inside it.
A wipe that has opened the folder by then stays in the folder it opened, does not touch the new
one, and says so. A new folder that appears after the wipe found a link there or nothing is left
as it is for the rest of the wipe, with all that is in it, also at the place of a cache folder
that holds a tool cache folder the wipe knows. So is anything
else that appears at such a place inside a folder being wiped once the wipe removed what it found
there; at the place of a cache folder itself, that fails the wipe. What is no folder and appears
there before that removal goes with it. A folder that is to
go stays, empty, when something appears in it and goes again while the wipe removes it, though
the wipe says it was wiped; a later wipe removes it. A build that moves a folder aside in the
moment between the wipe working out which tool cache folders lie in a folder and its removal of
what else is there can still lose its entry and its lock file in a tool cache folder inside the
one moved aside.

Two wipes can run at the same time. Each reports what it did itself: a tool that one of them
names as locked may be held by the other wipe, which then removes the entries the first one
kept. Both succeed, except that on Windows one of them can now and then fail on a folder that the
other is emptying at that moment, or has open; running the wipe again succeeds.

`make` also warms the default test configuration's builtin module bundle, including
`strings`, `strconv`, `hash` and `bits`. Compatible test builds reuse these objects
when the program introduces new error types, retaining builtin error dispatch ID dependencies.
Dispatch hash collisions retain the full error-type dependency. Without a bundled collector,
the warmup uses `-gc none`; an explicit `-gc` setting takes precedence.
A missing object for another module rebuilds that module while retaining compatible cached
modules. Ignored local names remain stable when cached headers replace source files, so
reparsed modules can reuse identical C objects. Compiler flags, source changes and dependency
changes still invalidate the affected objects.

`-prod` compiles imported V modules together with the program, bypassing the V module-object
cache so the C optimizer can inline calls across modules, including builtin array access.
This can increase compilation time compared with development builds. Native C support sources
still use their separate object cache.

`-prod` also links with link-time optimization (`-flto`), except with TinyCC and for shared
libraries. A `clang` that builds for MinGW on Windows can pass the program to the linker for that
only through `lld`: when it would link with MinGW's GNU `ld`, V adds `-fuse-ld=lld`, and when
`clang` finds no `lld`, it links without `-flto`.

`-no-lto` keeps the rest of `-prod` but leaves out the automatic `-flto` (and the automatic
`-flto=thin` of a parallel self-host build on Apple Silicon). An explicit `-flto` from `-cflags`,
`-ldflags` or `#flag` still applies, and the production optimization level stays. The default is
unchanged. Plain `-prod` still uses link-time optimization.

For MinGW Clang, the last LTO option on the C command line determines whether V
checks for an LTO-capable linker. This includes explicit requests on builds where
V omits automatic LTO. For example, `-cflags -flto -ldflags -fno-lto` disables LTO
for the link, while `-no-lto -ldflags -flto` requests it.

The stateless native helper used by `os` for file-descriptor polling supports module caching
and parallel C compilation. Its dependencies are tracked through C compiler manifests;
V does not inspect C headers to infer their ownership.

Relative cache paths are resolved against the directory where `v up` was invoked.
When `VCACHE` is unset, this includes the `.cache` directory under the first
`VMODULES` entry, or `~/.vmodules/.cache` by default. Cleanup stops and returns a
nonzero status if a cache folder cannot be removed or recreated.
The separate [module cache refresh utility](../vlib/v/util/cache_refresh/README.md)
documents its inventory and replay APIs.

`v up` reports the agent skills that the new revision left behind, since a new
revision may ship updated copies of them. It writes nothing: the skills belong to
the user, and updating the compiler is not consent to overwrite them. Pass
`-skills` to refresh the ones that were not edited locally, or run
`v skills update --global` to choose which ones.

The report is about the skills installed for the whole machine, so
`v skills update` needs `--global` to act on them; on its own it defaults to the
project directory, which is a different installation. Skills with local changes,
and skills installed before V recorded what it installed, are reported either way
and left alone; see `v skills update` below.

## Project-local compiler versions with `.vvmrc`

If a project contains a `.vvmrc` file, V delegates the complete command to the
requested compiler before dispatching tools. Builds, `run`, `test`, `fmt`, `vet`,
`doc`, and other tools therefore use the project's compiler version.
Commands that report on or maintain the running compiler and its modules ignore
the pin and always use the running compiler: `version`, `doctor`, `up`, `self`,
`symlink`, `wipe-cache`, and the module commands such as `install`, `update`,
`list`, and `remove`.

The file should contain one version per project, for example:

```text
0.4.12
```

Both `0.4.12` and `v0.4.12` are accepted. The special aliases `latest` and
`current` keep using the currently running compiler.

V searches for `.vvmrc` from the target path upward and stops at repository and
project boundaries such as `.git`, `.hg`, `.svn`, and `.v.mod.stop`.
With no target path, the search starts in the working directory. The nearest
`.vvmrc` wins, including in nested projects. A pin matching the running compiler
uses it directly. A missing pinned compiler stops the command with an error.
Install the requested compiler before retrying, or set `V_SKIP_VVMRC=1` to
explicitly use the running compiler.

### Pinning a project

To pin a project, write just the version to `.vvmrc`.

```sh
printf '0.4.12\n' > .vvmrc
```

Use the version number from the `v --version` banner. Redirecting the entire banner
to the file would make V search for an executable named after the banner.
The scope, search, and error rules are described above.

### Installing and switching versions

`v --version` prints the current compiler banner. To switch compilers, install
the requested version and update the pin file. For a pin of `0.4.12`, V checks
these locations in order.

1. Executables named `0.4.12` or `v0.4.12` on `PATH`.
2. `/usr/lib/v/0.4.12/bin/v` and `/usr/local/bin/v0.4.12`.
3. `0.4.12/bin/v` and `versions/0.4.12/bin/v` under each of `VVM_HOME` and
   `VVM_DIR`, when set.

On Windows, V skips the `/usr/lib/v` and `/usr/local/bin` locations.

### GitHub Actions

Keep the file to a single version line so that `vlang/setup-v` can read the
same pin.

```yaml
- uses: vlang/setup-v@v1.7
  with:
    version-file: .vvmrc
```

### Docker

Copy `.vvmrc` into the image before installing V. Install the pinned release
during the image build and run a small V program in the image to verify the
compiler and its dependencies.

### Prebuilt binaries by platform

Check the [V release assets](https://github.com/vlang/v/releases) for the
pinned version and select an archive matching the operating system and CPU
architecture. Run the unpacked compiler with `--version` on the target system
to check that it starts. If there is no compatible archive, follow the source
build instructions for that release.

### Migrating from `oldv`

Use `.vvmrc` to select a compiler that is already installed. For historical
checkouts, the `oldv` tool in `cmd/tools/oldv.v` can run commands at a chosen revision.

## The default compiler

On every native platform, the top-level `v` executable contains the default
compiler whose source lives in `vlib/v`. Every direct C build, including compiler
self-builds, is compiled in-process. The CLI remains in `cmd/v`; `test` is
handled by the default compiler, and external tools are compiled with it first.

External tools are cached under the user's V cache directory. Rebuilding a tool
prunes stale builds while retaining fresh builds for other flags and checkouts.
Cached tools use the compiler checkout they were built from, even when the cache
directory is inside another V checkout. Moving the cache does not select a different `vlib`.
Pruning accepts only regular metadata files opened without following symbolic
links. On Unix, it also checks ownership before reading another cache entry.

### Selecting the C standard

Use `-std VALUE` or `-std=VALUE` to select the C dialect for generated code and C helper objects.
Accepted values are `c89`, `c90`, `c99`, `c11`, `c17`, `c23` and their `gnu` equivalents
(including `gnu90`). The default remains `gnu11`. Unknown values are errors.

`-c-extensions=iso|gnu` overrides the extension mode independently. For example,
`-std=c99 -c-extensions=gnu` selects `gnu99` for both the generated unit and native helpers;
it does not upgrade the runtime to `gnu11`. With no `-std`, `-c-extensions=iso` selects `c11`.

`-strict-c` combines `-c-extensions=iso` and `-error-c-std-downgrade`. It selects the ISO
dialect and rejects a compiler downgrade. It does not imply `-pedantic-errors` or guarantee
that every runtime, platform header or third-party library conforms to ISO C.

For C89/C90, V moves for-loop declarations into blocks and converts line comments.
ISO C89/C90 also use the existing statement-expression lowering pass. Remaining `typeof` or
statement expressions in ordinary generated source produce a diagnostic; macro definitions
are not checked. These builds use a complete generated
translation unit rather than split cached modules. Full pedantic C89 support remains incomplete:
V's 64-bit integers, mixed declarations and several other constructs require later standards
or compiler extensions. See [GNU extension limits](gnu-extensions.md).

Compiler versions differ in the standards they implement. GCC/Clang receive the selected spelling.
MSVC uses its C11/C17 switches and warns when C23 is mapped to C17. TinyCC maps requested
C11/C17/C23 to C99 under V's conservative compatibility policy, with a warning; this does not
imply that newer TinyCC releases reject C11 flags. `-error-c-std-downgrade` makes the policy
fallbacks errors.
MSVC cannot select C89/C90/C99, and TinyCC cannot enforce C89/C90; those requests use their
default language mode with a warning, or fail when downgrade errors are enabled.
Selecting an ISO spelling does not make those compilers enforce every ISO rule.

`-c99` is deprecated and maps to `-std=c99 -c-extensions=gnu`, with a warning.
The internal macOS compatibility switch retains its existing C99 behavior.

`-cxx-std` selects `c++11`, `c++14`, `c++17`, `c++20`, `c++23` or the corresponding
`gnu++` spelling for C++ helper objects. Its default remains `gnu++17`.
MSVC preserves its existing default C++ mode when no selection is supplied. Explicit selections
currently support C++14, C++17 and C++20; unsupported selections are errors instead of ignored
flags.
The selected C and C++ standards and extension mode participate in build cache identities.

The compile-time string query `$if c_std == 'c11' { ... }` reports the requested effective
C dialect, after the extension override. A compiler-specific fallback is reported separately.
FastC retains its existing dialect defaults and rejects these standard-selection flags.

Raw `-cflags` remain C-toolchain options and may override a dialect switch; `-no-std` omits
V's standard switch so a custom toolchain can use its own flags.

Cached C builds preserve dependencies of reused modules and regenerate declarations
and literals needed by changed program code, including fixed-array map keys.
Warm `v run` builds retain shared and newly introduced string literals without
duplicate C definitions.
Programs using runtime `v.reflection` reparse original declarations to preserve
source-file metadata while reusing eligible cached objects.
Retries that reparse cached module sources preserve caller values for `V3_CACHE_FORCE_SOURCE`
at compile time and when running the program.

Set `V3_ENABLE_UNCHANGED_BUILD_CACHE=1` to enable the experimental build receipt.
An eligible build with an explicit output can restore an executable when its recorded
inputs are unchanged. The C compiler must report a single translation unit without headers;
builds with headers or incomplete native input evidence use the normal build path.
`-nocache` and `V3_DISABLE_UNCHANGED_BUILD_CACHE=1` disable the receipt.
Parallel monomorphization also remains opt-in through `V3_PARALLEL_MONOMORPHIZE=1`
while nested generic-interface dispatch is being validated.

### Build dependencies and generic instantiation limits

`-M <file>` writes a make-compatible dependency rule whose target is derived from the primary
input file name (for example `main.o` for `main.v`) and whose prerequisites are the watched
source closure of the build: V sources, embedded resources and native inputs. Paths containing
spaces are escaped for make. This is the same closure used by `-dump-files`, so build systems
can track V inputs without parsing V source. C compiler dependency flags remain available through
`-cflags`.

`-max-generic-instances <n>` caps the distinct generic function, struct and sum specializations
of one compilation at `<n>` (default `16384`). When a program exceeds the cap, V reports a
diagnostic naming the limit and stops instead of exhausting time and memory on runaway
monomorphization; raise the cap for programs that legitimately need more instances.

`oldv --command` runs a shell command in the checked-out repository, using `sh -c`
on Unix and `cmd /c` on Windows. Commands can use shell operators such as `&&`,
pipes, and redirection; `oldv` returns the command's exit status.

## Packaging V for distribution
See the [notes on how to prepare a package for V](packaging_v_for_distributions.md) .

## Getting started

You can let V automatically set up the bare-bones structure of a project for you
by using any of the following commands in a terminal:

* `v init` → adds necessary files to the current folder to make it a V project
* `v new abc` → creates a new project in the new folder `abc`, by default a "hello world" project.
* `v new --web abcd` → creates a new project in the new folder `abcd`, using the veb template.

The `v new --web` template uses `veb`, V's web framework.

When run in a terminal, `v new` and `v init` interactively prompt for the project's
description, version and license. When stdin is *not* a terminal (for example when the
input is piped or redirected, as in CI), the prompts are skipped and the defaults are
used instead of blocking on input; in that case the project name must be passed as an
argument, e.g. `v new abc`.

## Table of Contents

<table>
<tr><td width=33% valign=top>

* [Language specification](#language-specification)
* [Hello world](#hello-world)
* [Running a project folder](#running-a-project-folder-with-several-files)
* [Comments](#comments)
* [Functions](#functions)
    * [Hoisting](#hoisting)
    * [Returning multiple values](#returning-multiple-values)
* [Symbol visibility](#symbol-visibility)
* [Variables](#variables)
    * [Mutable variables](#mutable-variables)
    * [Initialization vs assignment](#initialization-vs-assignment)
    * [Warnings and declaration errors](#warnings-and-declaration-errors)
* [V types](#v-types)
    * [Primitive types](#primitive-types)
    * [Strings](#strings)
    * [Runes](#runes)
    * [Numbers](#numbers)
    * [Arrays](#arrays)
        * [Array update syntax](#array-update-syntax)
        * [Multidimensional arrays](#multidimensional-arrays)
        * [Array methods](#array-methods)
        * [Array slices](#array-slices)
    * [Fixed size arrays](#fixed-size-arrays)
    * [Maps](#maps)
        * [Map update syntax](#map-update-syntax)

</td><td width=33% valign=top>

* [Module imports](#module-imports)
    * [Selective imports](#selective-imports)
    * [Module hierarchy](#module-hierarchy)
    * [Module import aliasing](#module-import-aliasing)
* [Statements & expressions](#statements--expressions)
    * [If](#if)
        * [`If` expressions](#if-expressions)
        * [`If` unwrapping](#if-unwrapping)
    * [Match](#match)
    * [In operator](#in-operator)
    * [For loop](#for-loop)
    * [Defer](#defer)
    * [Goto](#goto)
* [Structs](#structs)
    * [Heap structs](#heap-structs)
    * [Default field values](#default-field-values)
    * [Required fields](#required-fields)
    * [Short struct literal syntax](#short-struct-literal-syntax)
    * [Struct update syntax](#struct-update-syntax)
    * [Trailing struct literal arguments](#trailing-struct-literal-arguments)
    * [Access modifiers](#access-modifiers)
    * [Anonymous structs](#anonymous-structs)
    * [Static type methods](#static-type-methods)
    * [Type constants](#type-constants)
    * [[noinit] structs](#noinit-structs)
    * [Methods](#methods)
    * [Embedded structs](#embedded-structs)
* [Unions](#unions)
    * [Why use unions?](#why-use-unions)
    * [Embedding](#embedding)

</td><td valign=top>

* [Functions 2](#functions-2)
    * [Immutable function args by default](#immutable-function-args-by-default)
    * [Mutable arguments](#mutable-arguments)
    * [Variable number of arguments](#variable-number-of-arguments)
    * [Anonymous & higher-order functions](#anonymous--higher-order-functions)
    * [Lambda expressions](#lambda-expressions)
    * [Closures](#closures)
    * [Parameter evaluation order](#parameter-evaluation-order)
* [References](#references)
* [Constants](#constants)
    * [Required module prefix](#required-module-prefix)
* [Builtin functions](#builtin-functions)
    * [println](#println)
    * [Printing custom types](#printing-custom-types)
    * [Dumping expressions at runtime](#dumping-expressions-at-runtime)
* [Modules](#modules)
    * [Create modules](#create-modules)
    * [Special considerations for project folders](#special-considerations-for-project-folders)
    * [init functions](#init-functions)
    * [cleanup functions](#cleanup-functions)

</td></tr>
<tr><td width=33% valign=top>

* [Type Declarations](#type-declarations)
    * [Type aliases](#type-aliases)
    * [Enums](#enums)
    * [Function Types](#function-types)
    * [Interfaces](#interfaces)
    * [Sum types](#sum-types)
    * [Option/Result types & error handling](#optionresult-types-and-error-handling)
        * [Handling options/results](#handling-optionsresults)
    * [Custom error types](#custom-error-types)
    * [Generics](#generics)
* [Concurrency](#concurrency)
    * [Spawning Concurrent Tasks](#spawning-concurrent-tasks)
    * [Channels](#channels)
    * [Shared Objects](#shared-objects)
    * [Race Detector](#race-detector)
* [JSON](#json)
    * [Decoding JSON](#decoding-json)
    * [Encoding JSON](#encoding-json)
* [Testing](#testing)
    * [Asserts](#asserts)
    * [Asserts with an extra message](#asserts-with-an-extra-message)
    * [Asserts that do not abort your program](#asserts-that-do-not-abort-your-program)
    * [Test files](#test-files)
    * [Running tests](#running-tests)
* [Memory management](#memory-management)
    * [Control](#control)
    * [Stack and Heap](#stack-and-heap)
    * [Ownership](ownership.md)
* [ORM](#orm)
* [Dependency Injection](#dependency-injection)
* [Writing documentation](#writing-documentation)
    * [Newlines in Documentation Comments](#newlines-in-documentation-comments)

</td><td width=33% valign=top>

* [Tools](#tools)
    * [v fmt](#v-fmt)
    * [v mcp](#v-mcp)
    * [v skills](#v-skills)

    * [v clean](#v-clean)
    * [v env](#v-env)
    * [v shader](#v-shader)
    * [v tool](#v-tool)
    * [Profiling](#profiling)
        * [Profiling the compiler](#profiling-the-compiler)
* [Package Management](#package-management)
    * [v mod why](#v-mod-why)
    * [Package commands](#package-commands)
    * [Locking dependency revisions](#locking-dependency-revisions)
    * [Publish package](#publish-package)
* [Advanced Topics](#advanced-topics)
    * [Attributes](#attributes)
    * [Metaprogramming](#metaprogramming)
        * [Running the examples](#running-the-examples)
        * [Explicit compile-time expressions](#explicit-compile-time-expressions)
        * [Compile-time functions](#compile-time-functions)
        * [Conditional and short-circuit evaluation](#conditional-and-short-circuit-evaluation)
        * [Compile-time validation](#compile-time-validation)
        * [Computed array sizes and enum values](#computed-array-sizes-and-enum-values)
        * [Generating lookup tables](#generating-lookup-tables)
        * [Constructing arrays, maps and structs](#constructing-arrays-maps-and-structs)
        * [Compile-time receiver methods](#compile-time-receiver-methods)
        * [Compile-time closures](#compile-time-closures)
        * [Compile-time generic functions](#compile-time-generic-functions)
        * [Options and results during compilation](#options-and-results-during-compilation)
        * [Compile-time custom errors](#compile-time-custom-errors)
        * [Calling imported functions at compile time](#calling-imported-functions-at-compile-time)
        * [Target layouts and static type queries](#target-layouts-and-static-type-queries)
        * [Enum identity in compile-time type checks](#enum-identity-in-compile-time-type-checks)
        * [Compile-time numeric behavior](#compile-time-numeric-behavior)
        * [Compile-time strings and custom conversion](#compile-time-strings-and-custom-conversion)
        * [Compile-time diagnostics and limits](#compile-time-diagnostics-and-limits)
    * [Conditional compilation](#conditional-compilation)
        * [Compile time pseudo variables](#compile-time-pseudo-variables)
        * [Compile time reflection](#compile-time-reflection)
        * [Compile time code](#compile-time-code)
        * [Compile time types](#compile-time-types)
        * [Environment specific files](#environment-specific-files)
	* [Debugger](#debugger)
 		* [Call stack](#call-stack)
   		* [Trace](#trace)
    * [Memory-unsafe code](#memory-unsafe-code)
    * [Structs with reference fields](#structs-with-reference-fields)
    * [sizeof and __offsetof](#sizeof-and-__offsetof)
    * [Limited operator overloading](#limited-operator-overloading)
    * [Performance tuning](#performance-tuning)
    * [Atomics](#atomics)
    * [Global Variables](#global-variables)
    * [Static Variables](#static-variables)
    * [Cross compilation](#cross-compilation)
    * [Compiling for iOS](#compiling-for-ios)
    * [Debugging](#debugging)
        * [C Backend binaries Default](#c-backend-binaries-default)
        * [Panics and stack traces](#panics-and-stack-traces)
        * [Native Backend binaries](#native-backend-binaries)
        * [Javascript Backend](#javascript-backend)

</td><td valign=top>

* [V and C](#v-and-c)
    * [Calling C from V](#calling-c-from-v)
    * [Calling V from C](#calling-v-from-c)
    * [Passing C compilation flags](#passing-c-compilation-flags)
    * [#pkgconfig](#pkgconfig)
    * [Including C code](#including-c-code)
    * [C types](#c-types)
    * [C Declarations](#c-declarations)
    * [Export to shared library](#export-to-shared-library)
    * [Translating C to V](#translating-c-to-v)
    * [Working around C issues](#working-around-c-issues)
* [Other V Features](#other-v-features)
    * [Inline assembly](#inline-assembly)
    * [Hot code reloading](#hot-code-reloading)
    * [Cross-platform shell scripts in V](#cross-platform-shell-scripts-in-v)
    * [Vsh scripts with no extension](#vsh-scripts-with-no-extension)
    * [Source locations in generated code](#source-locations-in-generated-code)
* [Appendices](#appendices)
    * [Keywords](#appendix-i-keywords)
    * [Operators](#appendix-ii-operators)
    * [Other online resources](#other-online-resources)

</td></tr>
</table>

<!--
Note: There are several special keywords, which you can put after the code fences for v:
compile, cgen, live, ignore, failcompile, okfmt, oksyntax, badsyntax, wip, nofmt, norun
An example with an `assert` is run by the check, unless it is marked `norun`.
For more details, do: `v check-md`
-->

## Hello World

```v
fn main() {
	println('hello world')
}
```

Save this snippet into a file named `hello.v`. Now do: `v run hello.v`.

V source files use UTF-8. A UTF-8 byte order mark at the start of a file is ignored;
a byte order mark outside a string or comment elsewhere in the file is rejected.

> That is assuming you have symlinked your V with `v symlink`, as described
[here](https://github.com/vlang/v/blob/master/README.md#symlinking).
> If you haven't yet, you have to type the path to V manually.

Congratulations - you just wrote and executed your first V program!

You can compile a program without execution with `v hello.v`.
For a project directory, V normally names the executable after the directory.
If the default executable path is a directory, V adds `.out` before any Windows `.exe`
suffix until the path no longer names a directory. For example, on Linux, `v app/`
writes `app/app.out` when `app/app/` exists.
Use `-o` to choose a specific output path.
See `v help` for all supported commands.

From the example above, you can see that functions are declared with the `fn` keyword.
The return type is specified after the function name.
In this case `main` doesn't return anything, so there is no return type.

As in many other languages (such as C, Go, and Rust), `main` is the entry point of your program.

[`println`](#println) is one of the few [built-in functions](#builtin-functions).
It prints the value passed to it to standard output.

`fn main()` declaration can be skipped in single file programs.
This is useful when writing small programs, "scripts", or just learning the language.
Imports and script statements can share a line when separated by semicolons.
For brevity, `fn main()` will be skipped in this tutorial.

Scripts can print values returned by imported functions, including floating-point values,
and interpolate them with the same formatting available inside an explicit `main` function.
Variables declared in script statements are local to the implicit `main` function; named functions
cannot access them unless they receive them as arguments.

This means that a "hello world" program in V is as simple as

```v
println('hello world')
```

> [!NOTE]
> If you do not explicitly use `fn main() {}`, you need to make sure that all your
> declarations come before any variable assignment statements or top level function calls,
> since V will consider everything after the first assignment/function call as part of your
> implicit main function.

## Running a project folder with several files

Suppose you have a folder with several .v files in it, where one of them
contains your `main()` function, and the other files have other helper
functions. They may be organized by topic, but still *not yet* structured
enough to be their own separate reusable modules, and you want to compile
them all into one program.

As long as those files are in the same folder and declare the same module
(usually `module main` for an application), you can call the helper
functions directly from the other files. You do not need to `import`
sibling `.v` files.

In other languages, you would have to use includes or a build system
to enumerate all files, compile them separately to object files,
then link them into one final executable.

In V however, you can compile and run the whole folder of .v files together,
using just `v run .`. Passing parameters also works, so you can
do: `v run . --yourparam some_other_stuff`

The above will first compile your files into a single program (named
after your folder/project), and then it will execute the program with
`--yourparam some_other_stuff` passed to it as CLI parameters.

Your program can then use the CLI parameters like this:

```v
import os

println(os.args)
```

> [!NOTE]
> After a successful run, V will delete the generated executable.
> If you want to keep it, use `v -keepc run .` instead, or just compile
> manually with `v .` .

> [!NOTE]
> Any V compiler flags should be passed *before* the `run` command.
> Everything after the source file/folder, will be passed to the program
> as is - it will not be processed by V.

## Comments

```v
// This is a single line comment.
/*
This is a multiline comment.
   /* It can be nested. */
*/
```

## Functions

```v
fn main() {
	println(add(77, 33))
	println(sub(100, 50))
}

fn add(x int, y int) int {
	return x + y
}

fn sub(x int, y int) int {
	return x - y
}
```

Again, the type comes after the argument's name.

When a function signature spans multiple lines, commas between parameters are optional:

```v nofmt
fn greet(
	salutation string
	name string
) string {
	return 'Hey, ${salutation} ${name}!'
}
```

Just like in Go and C, functions cannot be overloaded.
This simplifies the code and improves maintainability and readability.

### Function contracts

Experimental `requires` and `ensures` clauses specify a function's preconditions and
postconditions. Conditions use ordinary V scalar expressions; `result` refers to the returned
value in a postcondition. Standard C-backend builds check contracts at runtime, and `-prod`
erases their checks after type checking. `v verify` can prove contracts, assertions, and
arithmetic safety for its supported subset. See
[contracts and formal verification](formal_verification.md) for syntax, examples, supported
types, and the distinction between runtime checks and proofs.

### Hoisting

Functions can be used before their declaration:
`add` and `sub` are declared after `main`, but can still be called from `main`.
This is true for all declarations in V and eliminates the need for header files
or thinking about the order of files and declarations.

### Returning multiple values

```v
fn foo() (int, int) {
	return 2, 3
}

a, b := foo()
println(a) // 2
println(b) // 3
c, _ := foo() // ignore values using `_`
```

A call returning multiple values can supply consecutive parameters of a non-variadic
function or method. It can appear before or after ordinary arguments, as long as the
expanded values match the receiving parameters. The returning function is evaluated once.

```v
fn pair() (int, int) {
	return 2, 3
}

fn digits(a int, b int, c int) int {
	return a * 100 + b * 10 + c
}

assert digits(pair(), 4) == 234
assert digits(1, pair()) == 123
```

## Symbol visibility

```v
pub fn public_function() {
}

fn private_function() {
}
```

Functions are private (not exported) by default.
To allow other [modules](#module-imports) to use them, prepend `pub`. The same applies
to [structs](#structs), [constants](#constants) and [types](#type-declarations).

> [!NOTE]
> `pub` can only be used from a named module.
> For information about creating a module, see [Modules](#modules).

## Variables

```v
name := 'Bob'
age := 20
large_number := i64(9999999999)
println(name)
println(age)
println(large_number)
```

Variables are declared and initialized with `:=`. This is the only
way to declare variables in V. This means that variables always have an initial
value.

The variable's type is inferred from the value on the right hand side.
To choose a different type, use type conversion:
the expression `T(v)` converts the value `v` to the
type `T`.

Unlike most other languages, V only allows defining variables in functions.
By default V does not allow **global variables**. See more [details](#global-variables).

For consistency across different code bases, all variable and function names
must use the `snake_case` style, as opposed to type names, which must use `PascalCase`.

### Mutable variables

```v
mut age := 20
println(age)
age = 21
println(age)
```

To change the value of the variable use `=`. In V, variables are
immutable by default.
To be able to change the value of the variable, you have to declare it with `mut`.

Try compiling the program above after removing `mut` from the first line.

### Initialization vs assignment

Note the (important) difference between `:=` and `=`.
`:=` is used for declaring and initializing, `=` is used for assigning.

```v failcompile
fn main() {
	age = 21
}
```

This code will not compile, because the variable `age` is not declared.
All variables need to be declared in V.

```v
fn main() {
	age := 21
}
```

The values of multiple variables can be changed in one line.
In this way, their values can be swapped without an intermediary variable.
The compiler warns if the same variable name appears more than once on the left of `=`.
You can repeat `_` to discard several values.

```v
mut a := 0
mut b := 1
println('${a}, ${b}') // 0, 1
a, b = b, a
println('${a}, ${b}') // 1, 0
```

### Warnings and declaration errors

In development mode the compiler will warn you that you haven't used the variable
(you'll get an "unused variable" warning).
This includes variables declared by `for` loops. Use `_` for an unneeded loop index,
key, or value.
In production mode (enabled by passing the `-prod` flag to v – `v -prod foo.v`)
it will not compile at all (like in Go).
The compiler also emits an informational notice for private top-level functions
and constants in the `main` module when they are never referenced.
```v
fn main() {
	a := 10
	// warning: unused variable `a`
}
```

The compiler also warns about obviously constant conditions, for example
self-comparisons like `if x == x { ... }` or `match` branches that can never be
reached. These warnings help catch redundant checks and dead branches early.

To ignore values returned by a function `_` can be used
```v
fn foo() (int, int) {
	return 2, 3
}

fn main() {
	c, _ := foo()
	println(c)
	// no warning about unused variable returned by foo.
}
```

Unlike most languages, variable shadowing is not allowed. Declaring a variable with a name
that is already used in a parent scope will cause a compilation error.
```v failcompile nofmt
fn main() {
	a := 10
	{
		a := 20 // error: redefinition of `a`
	}
}
```
While variable shadowing is not allowed, field shadowing is allowed.
```v
pub struct Dimension {
	width  int = -1
	height int = -1
}

pub struct Test {
	Dimension
	width int = 100
	// height int
}

fn main() {
	test := Test{}
	println('${test.width} ${test.height} ${test.Dimension.width}') // 100 -1 -1
}
```
## V Types

### Primitive types

```v ignore
bool

string

i8    i16  i32  i64  i128
u8    u16  u32  u64  u128

int, uint // platform-width signed and unsigned integers

rune // represents a Unicode code point

f32 f64

voidptr // this one is mostly used for [C interoperability](#v-and-c)
```

> [!NOTE]
> `int` is a platform-width signed integer: 64 bits on 64-bit targets and 32 bits on 32-bit
> targets. Use `i32` or `i64` when you need a fixed width.
> Integer literals inferred as `int` or cast to `int` must fit the target platform's width.
> For example, `n := 2147483648` is valid on a 64-bit target. On a 32-bit target, use
> `n := i64(2147483648)`.
> Native ARM64 builds use the same platform width for `int`, `min_int`, and `max_int`.
> `uint` has the same width and is unsigned.
> For fixed-width unsigned types, an integer literal used as a direct return value or field
> default must fit the declared type. For example, `300` exceeds the `u8` maximum of `255`.

`isize` and `usize` are deprecated. Replace `isize` with `int` and `usize` with `uint`.
Use `uint` for pointer addresses and C `size_t` values to preserve
the full unsigned range. Existing spellings still compile with deprecation warnings.
Pointer subtraction returns `int`, including in translated C code.
An unsafe `bool(value)` cast from a machine-sized integer yields `false` for zero
and `true` for every other value.

### Arbitrary-width integers

Write `uN` for an unsigned integer with exactly `N` bits of precision and `iN` for a signed
two's-complement integer. Replace `N` with a decimal width from 1 to 65535, without leading
zeroes. For example, `u24` holds 0 through 16777215, and `i7` holds -64 through 63.
`i1` holds -1 and 0. The standard integer types keep their existing representations.

```v
fn main() {
	mut color := u24(0xff_ffff)
	color++
	assert color == 0
	assert bitsof(u24) == 24
	assert sizeof(u24) == 3

	flag := u257(1) << 256
	assert flag >> 256 == 1
	assert i7(-1) >>> 1 == u7(63)
}
```

`bitsof` takes a fixed-width integer type name and returns the precision as a compile-time
constant. On the C backend an integer occupies the smallest whole number of bytes that can
hold it. For example, `u24` uses three bytes and `u129` uses seventeen. Arithmetic uses a
scalar or fixed 64-bit words and needs no heap allocation.

Ordinary arrays give each element its own bytes. Use `[N]T{packed: true}` to store
fixed-width integers back to back across byte boundaries. `[]T{len: N, packed: true}`
makes the same fixed-size array. Both forms require a positive decimal literal for `N`.
Use the bracketed length in field declarations and function signatures.

The first element begins at the low bit of the first byte. Padding occurs only after
the final element. You can read and write elements by index, but you cannot take the
address of a packed element or slice a packed array.

```v
fn main() {
	mut samples := [8]u7{packed: true}
	samples[1] = 100
	samples[2] = 17
	assert samples[1] == 100
	assert samples[2] == 17
	other := []u7{len: 8, packed: true}
	assert sizeof(samples) == 7
	assert sizeof(other) == 7
	assert sizeof([8]u7) == 8
}
```

Arithmetic wraps at the declared width. Signed division truncates toward zero.
`>>` preserves the sign of a signed value. `>>>` fills with zeros and returns the unsigned
type of the same width. An explicit cast can narrow a runtime value. Use `-check-casts` to
trap lossy conversions and `-check-overflow` to trap arithmetic overflow on the C backend.
The compiler rejects out-of-range integer literal casts such as `u7(128)`, `i8(200)`
and `i8(-129)`. To narrow a typed value explicitly, use a cast such as `i8(u8(200))`.
Direct casts between floating-point values and custom integers wider than 64 bits
are unsupported. The standard `i128` and `u128` types retain their numeric casts.

The C, native AMD64 and native ARM64 backends support the full range of integer widths.
On both native targets, `u65` uses nine bytes and `u257` uses 33 bytes. Arithmetic on
multiword integers uses temporary storage on the stack.

Bit-packed fixed arrays support indexing, updates and iteration on C, native AMD64,
native ARM64, WebAssembly, the evaluator, JavaScript and FastC. The byte layout is the
same on each backend, including for elements wider than 64 bits. WebAssembly's restrictions
on ordinary fixed arrays still apply. The JavaScript compatibility generator uses
`Uint8Array` storage and `BigInt` arithmetic. FastC generates byte arrays and uses
temporary words for arithmetic. Both support packed arrays within their existing subsets
of V.

### 128-bit integers

The native AMD64 and ARM64 backends compare `i128` and `u128` using both 64-bit limbs.
Signed ordering uses the high limb's sign; equality compares every bit.
Ordering follows the signedness of the leftmost 128-bit operand, as in the C backend.

`i128` and `u128` hold 128 bits. The usual operators work on them: arithmetic,
bitwise, shifts, comparisons, and casts to and from the other numeric types.

```v
fn main() {
	total := u128(1) << 100 // 2^100
	assert total / u128(4) == u128(1) << 98
	assert (u128(1) << 127) * u128(2) == u128(0) // wraps at 128 bits
	assert i128(-8) >> 1 == i128(-4) // keeps the sign
	assert i128(-8) >>> 1 == (u128(1) << 127) - u128(4)
}
```

A shift by 128 or more gives `0`. The count is read at its own width, so a count
that does not fit in 64 bits shifts everything out rather than being taken for a
small one. `>>` on a negative signed value is an arithmetic shift, so it gives
`-1` once the value is all ones, while `>>>` reads the same bits as unsigned and
its result is a `u128`, whatever the sign of the operand.
Division or modulo by zero panics, as it does for the other integer types, and
overflow wraps.

The compiler does not require a 128-bit C type. Every operation becomes a call
to a small helper, and the helper has two implementations: the C compiler's own
`__int128` where the C toolchain supports it, and one built from 64-bit limbs
elsewhere, where a 128-bit value is a struct. The MSVC ABI uses this struct
representation with both MSVC and `clang-cl`; its runtime does not supply Clang's
native 128-bit division helpers. GCC and Clang for other ABIs keep using the
native type where available. Both implementations answer identically, down to
the rounding of a cast to `f64`: the whole 128-bit magnitude is rounded once,
rather than each limb on its own. Pass
`-d v3_no_native_int128` to force the portable implementation on a compiler that
has the native type.

C functions exchanging these values with V must use declarations matching the
selected representation, including the struct representation with `clang-cl`.

Managed arrays of wide integers and structs containing them retain 16-byte
element alignment on both 32-bit and 64-bit targets, including after growth or cloning.

Printing works through `str()`, so println and string interpolation show the
decimal value, including the minimum `i128` that has no positive counterpart.

A literal that needs more than 64 bits can be written directly and keeps its
exact value:

```v
fn main() {
	assert u128(31732946804115296442105984367).str() == '31732946804115296442105984367'
}
```

The digits are split into two halves in the compiler, so the C compiler never
sees a constant it would quietly cut down to its low 64 bits. A value outside
the range of the target type is an error: `u128(2^128)` is rejected rather than
wrapped, and `i128(-2^127)` is allowed because that is the minimum.
Negative literals keep their full magnitude before negation, including values below
the `i64` minimum: `i128(-9223372036854775809)` is exactly -9223372036854775809.

A bare literal still follows the rule that applies to every other integer in V, so
it wants an explicit cast.

The promotion ladder has a row for both new types, so `wide + u64(1)` is a `u128`
and keeps all 128 bits, and asking the expression for its own type answers `u128`
too. A narrower operand widens by its own sign, so `i128(0) + u64(0xffffffffffffffff)`
is 2^64 - 1 rather than -1.

The usual conversions are there, so text, hex and binary work on a 128-bit value:

```v
fn main() {
	wide := u128(1) << 100
	assert '12345'.u128() == u128(12345)
	assert wide.hex() == '10000000000000000000000000'
	assert wide.bin().len == 101
}
```

Format specifiers work on a 128-bit value, and a map of them prints its values:

```v
fn main() {
	wide := (u128(1) << 100) + u128(255)
	assert '${wide:08x}' == '100000000000000000000000ff'
	m := {
		'a': wide
	}
	assert m.str() == "{'a': 1267650600228229401496703205631}"
}
```

`str_base` covers the bases a specifier cannot spell out: `wide.str_base(2)` writes
the value in binary, and `char_str` writes the code point in the low bits.

`typeof` and a method called on a mixed-width expression name the wider operand:
`typeof(x + u64(1))` is `u128`, and `(x + u64(1)).str()` keeps all of its digits.
Only `json` and `json2` still have no encoder for either type.

There is an exception to the rule that all operators
in V must have values of the same type on both sides. A small primitive type
on one side can be automatically promoted if it fits
completely into the data range of the type on the other side.
These are the allowed possibilities:

```v ignore
   i8 → i16 → int → i64
                  ↘     ↘
                    f32 → f64
                  ↗     ↗
   u8 → u16 → u32 → u64 ⬎
      ↘     ↘     ↘      ptr
   i8 → i16 → int → i64 ⬏
```

An `int` value for example can be automatically promoted to `f64`
or `i64` but not to `u32`. (`u32` would mean loss of the sign for
negative values).
Promotion from `int` to `f32`, however, is currently done automatically
(but can lead to precision loss for large values).

Literals like `123` or `4.56` are treated in a special way. They do
not lead to type promotions, however they default to `int` and `f64`
respectively, when their type has to be decided:

```v nofmt
u := u16(12)
v := 13 + u    // v is of type `u16` - no promotion
x := f32(45.6)
y := x + 3.14  // y is of type `f32` - no promotion
a := 75        // a is of type `int` - default for int literal
b := 14.7      // b is of type `f64` - default for float literal
c := u + a     // c is of type `int` - automatic promotion of `u`'s value
d := b + x     // d is of type `f64` - automatic promotion of `x`'s value
```

### Strings

In V, strings are encoded in UTF-8, and are immutable (read-only) by default:

```v
s := 'hello 🌎' // the `world` emoji takes 4 bytes, and string length is reported in bytes
assert s.len == 10

arr := s.bytes() // convert `string` to `[]u8`
assert arr.len == 10

s2 := arr.bytestr() // convert `[]u8` to `string`
assert s2 == s

name := 'Bob'
assert name.len == 3
// indexing gives a byte, u8(66) == `B`
assert name[0] == u8(66)
// slicing gives a string 'ob'
assert name[1..3] == 'ob'

// escape codes
// escape special characters like in C
windows_newline := '\r\n'
assert windows_newline.len == 2

// arbitrary bytes can be directly specified using `\x##` notation where `#` is
// a hex digit
aardvark_str := '\x61ardvark'
assert aardvark_str == 'aardvark'
assert '\xc0'[0] == u8(0xc0)

// or using octal escape `\###` notation where `#` is an octal digit
aardvark_str2 := '\141ardvark'
assert aardvark_str2 == 'aardvark'

// Unicode can be specified directly as `\u####` where # is a hex digit
// and will be converted internally to its UTF-8 representation
star_str := '\u2605' // ★
assert star_str == '★'
// UTF-8 can be specified this way too, as individual bytes.
assert star_str == '\xe2\x98\x85'
```

Since strings are immutable, you cannot directly change characters in a string:

```v failcompile
mut s := 'hello 🌎'
s[0] = `H` // not allowed
```

> error: cannot assign to `s[i]` since V strings are immutable

Note that indexing a string normally will produce a `u8` (byte), not a `rune` nor another `string`.
Indexes correspond to _bytes_ in the string, not Unicode code points.
If you want to convert the `u8` to a `string`, use the `.ascii_str()` method on the `u8`:

```v
country := 'Netherlands'
println(country[0]) // Output: 78
println(country[0].ascii_str()) // Output: N
```

However, you can easily get the runes for a string with the `runes()` method, which will return an
array of the UTF-8 characters from the string.  You can then index this array.  Just be aware that
there may be fewer indexes available on the `rune` array than on the bytes in the string, if there
_are_ any non-ASCII characters.

```v
mut s := 'hello 🌎'
// there are 10 bytes in the string (as shown earlier), but only 7 runes, since the `world` emoji
// only counts as one `rune` (one Unicode character)
assert s.runes().len == 7
println(s.runes()[6])
```

If you want the code point from a specific `string` index or other more advanced UTF-8 processing
and conversions, refer to the
[vlib/encoding/utf8](https://modules.vlang.io/encoding.utf8.html) module.

Both single and double quotes can be used to denote strings. For consistency, `vfmt` converts double
quotes to single quotes unless the string contains a single quote character.

Prepend `r` for raw strings. Escapes are not handled, so you will get exactly what you type:

```v
s := r'hello\nworld' // the `\n` will be preserved as two characters
println(s) // "hello\nworld"
```

Strings can be easily converted to integers:

```v
s := '42'
n := s.int() // 42

// all int literals are supported
assert '0xc3'.int() == 195
assert '0o10'.int() == 8
assert '0b1111_0000_1010'.int() == 3850
assert '-0b1111_0000_1010'.int() == -3850
```

For more advanced `string` processing and conversions, refer to the
[vlib/strconv](https://modules.vlang.io/strconv.html) module.

A loop such as `for part in s.split(',') { ... }` evaluates the source once and uses a snapshot
of its bytes taken before the loop body runs. Reassigning the source or changing aliased backing
storage in the body does not affect later parts. Each part is an independent, NUL-terminated copy,
even when the compiler generates the parts on demand instead of building an array first.

#### String interpolation

Array interpolation resolves each element in its declaring module, including when another
imported module declares an enum with the same type name.

Basic interpolation syntax is pretty simple - use `${` before a variable name and `}` after. The
variable will be converted to a string and embedded into the literal:

```v
name := 'Bob'
println('Hello, ${name}!') // Hello, Bob!
```

It also works with fields: `'age = ${user.age}'`. You may also use more complex expressions:
`'can register = ${user.age > 13}'`.

Format specifiers similar to those in C's `printf()` are also supported. `f`, `g`, `x`, `o`, `b`,
etc. are optional and specify the output format. The compiler takes care of the storage size, so
there is no `hd` or `llu`.

To use a format specifier, follow this pattern:

`${varname:[flags][width][.precision][type]}`

- flags: may be zero or more of the following: `-` to left-align output within the field, `0` to use
  `0` as the padding character instead of the default `space` character, and `+` to show
  the sign of decimal integers and floats with a width or precision.
  The `+` flag may be combined with `-` and `0` in any order; left alignment uses trailing
  spaces even when `0` is also present. Binary (`b`), octal (`o`), and hexadecimal (`x`, `X`)
  interpolation reject the `+` flag. Omit `+` to keep the specified base, as in `${value:06x}`.
  For signed decimal formatting, use `d` with `+`, as in `${value:+06d}`.
  > **Note**
  >
  > V does not currently support the use of `'` or `#` as format flags.
- width: may be an integer value describing the minimum width of total field to output. For
  runtime widths, wrap an `int` expression in parentheses, for example `${name:(width)}`.
- precision: an integer value preceded by a `.` will guarantee that many digits after the decimal
  point without any insignificant trailing zeros. If displaying insignificant zero's is desired,
  append an `f` specifier to the precision value (see examples below). Precision applies only to
  floats. An integer with an inferred conversion ignores the width and padding as well when a
  precision is given (`${5:5.2}` is `5`); only zero padding with a `.0` precision is kept, so
  `${5:02.0}` is `05`. Explicit integer conversions such as `d` reject precision.
  Runtime precisions use the same parenthesized form, for example `${value:(width).(precision)f}`.
  Negative zero keeps its sign when formatted, including when trailing zeros are omitted.
- type: `f` and `F` specify the input is a float and should be rendered as such, `e` and `E` specify
  scientific notation with a default of six digits after the decimal point. `g` and `G` specify
  the input is a float--the renderer will use floating point notation for small values and exponent
  notation for large values, `d` specifies the input is an integer and should be rendered in base-10
  digits, `x` and `X` require an integer and will render it as hexadecimal digits, `o` requires an
  integer and will render it as octal digits, `b` requires an integer and will render it as binary
  digits, `s` requires a string (almost never used).

  > **Note**
  >
  > When a numeric type can render alphabetic characters, such as hex strings or special values
  > like `infinity`, the lowercase version of the type forces lowercase alphabetics and the
  > uppercase version forces uppercase alphabetics.

  > **Note**
  >
  > In most cases, it's best to leave the format type empty. Floats will be rendered by
  > default as `g`, integers will be rendered by default as `d`, and `s` is almost always redundant.
  > There are only three cases where specifying a type is recommended:

- format strings are parsed at compile time, so specifying a type can help detect errors then
- format strings default to using lowercase letters for hex digits and the `e` in exponents. Use a
  uppercase type to force the use of uppercase hex digits and an uppercase `E` in exponents.
- format strings are the most convenient way to get hex, binary or octal strings from an integer.

See
[Format Placeholder Specification](https://en.wikipedia.org/wiki/Printf_format_string#Format_placeholder_specification)
for more information.

On the C backend, fixed float interpolation (`f`, `F`) pads the shortest decimal representation
with zeros when it already fits the requested precision. When rounding is necessary, it rounds
the exact binary value, with halfway values rounded away from zero.

Scientific float interpolation (`e`, `E`, `g`, or `G`) uses at least two exponent digits,
without additional leading zeroes, including when a precision is specified.
It prints NaN as `nan`, or `-nan` when its sign bit is set, and infinities as `inf` and
`-inf` (upper case for `E` and `G`), with every C library.
Finite values are the exact value of the float rounded half to even (`${1.25:.1e}` is
`1.2e+00`), including with the Windows C library of TinyCC, which V does not use for them.

```v
x := 123.4567
println('[${x:.2}]') // round to two decimal places => [123.46]
println('[${x:10}]') // right-align with spaces on the left => [   123.457]
println('[${int(x):-10}]') // left-align with spaces on the right => [123       ]
println('[${int(x):010}]') // pad with zeros on the left => [0000000123]
println('[${int(x):+05}]') // include the sign in the padded width => [+0123]
println('[${x:+08.2f}]') // sign, zero padding, and precision => [+0123.46]
println('[${x:-+010.2f}]') // sign and left alignment override zero padding => [+123.46   ]
println('[${int(x):b}]') // output as binary => [1111011]
println('[${int(x):o}]') // output as octal => [173]
println('[${int(x):X}]') // output as uppercase hex => [7B]

println('[${10.0000:.2}]') // remove insignificant 0s at the end => [10]
println('[${10.0000:.2f}]') // do show the 0s at the end, even though they do not change the number => [10.00]
```

V also has `r` and `R` switches, which will repeat the string the specified amount of times.

```v
println('[${'abc':3r}]') // [abcabcabc]
println('[${'abc':3R}]') // [ABCABCABC]
```

#### String operators

```v
name := 'Bob'
bobby := name + 'by' // + is used to concatenate strings
println(bobby) // "Bobby"
mut s := 'hello '
s += 'world' // `+=` is used to append to a string
println(s) // "hello world"
```

All operators in V must have values of the same type on both sides. You cannot concatenate an
integer to a string:

```v failcompile
age := 10
println('age = ' + age) // not allowed
```

> error: infix expr: cannot use `int` (right expression) as `string`

We have to either convert `age` to a `string`:

```v
age := 11
println('age = ' + age.str())
```

or use string interpolation (preferred):

```v
age := 12
println('age = ${age}')
```

See all methods of [string](https://modules.vlang.io/builtin.html#string)
and related modules [strings](https://modules.vlang.io/strings.html),
[strconv](https://modules.vlang.io/strconv.html).

### Runes

A `rune` represents a single UTF-32 encoded Unicode character and is an alias for `u32`.
To denote them, use <code>`</code> (backticks) :

```v
rocket := `🚀`
```

A `rune` can be converted to a UTF-8 string by using the `.str()` method.

```v
rocket := `🚀`
assert rocket.str() == '🚀'
```

A `rune` can be converted to UTF-8 bytes by using the `.bytes()` method.

```v
rocket := `🚀`
assert rocket.bytes() == [u8(0xf0), 0x9f, 0x9a, 0x80]
```

Hex, Unicode, and Octal escape sequences also work in a `rune` literal:

```v
assert `\x61` == `a`
assert `\141` == `a`
assert `\u0061` == `a`

// multibyte literals work too
assert `\u2605` == `★`
assert `\u2605`.bytes() == [u8(0xe2), 0x98, 0x85]
assert `\xe2\x98\x85`.bytes() == [u8(0xe2), 0x98, 0x85]
assert `\342\230\205`.bytes() == [u8(0xe2), 0x98, 0x85]
```

A `rune` literal must decode to one Unicode character. In a rune, `\e` decodes to
U+001B. An ordinary V string preserves `\e` as a backslash followed by `e`. C string
literals pass `\e` through to the C compiler, where it is an extension. Use `\x1b`
for a portable escape byte in V strings and C strings.

```v
assert '\e'.bytes() == [u8(92), 101]
assert `\e` == `\x1b`
assert '\x1b'[0] == 27
text := c'\x1b'
assert unsafe { text[0] } == 27
```

Also remember that strings are indexed as bytes, not runes, so beware:

```v
rocket_string := '🚀'
assert rocket_string[0] != `🚀`
assert 'aloha!'[0] == `a`
```

A string can be converted to runes by the `.runes()` method.

```v
hello := 'Hello World 👋'
hello_runes := hello.runes() // [`H`, `e`, `l`, `l`, `o`, ` `, `W`, `o`, `r`, `l`, `d`, ` `, `👋`]
assert hello_runes.string() == hello
```

### Numbers

```v
a := 123
```

This will assign the value of 123 to `a`. By default `a` will have the
type `int`.

You can also use hexadecimal, binary or octal notation for integer literals:

```v
a := 0x7B
b := 0b01111011
c := 0o173
```

All of these will be assigned the same value, 123. They will all have type
`int`, no matter what notation you used.

Leading zeros do not make a literal octal, unlike in C: `010` is 10. Use the `0o` prefix for octal.

V also supports writing numbers with `_` as separator:

```v
num := 1_000_000 // same as 1000000
three := 0b0_11 // same as 0b11
float_num := 3_122.55 // same as 3122.55
hexa := 0xF_F // same as 255
oct := 0o17_3 // same as 0o173
```

If you want a different type of integer, you can use casting:

```v
a := i64(123)
b := u8(42)
c := i16(12345)
```

Assigning floating point numbers works the same way:

```v
f := 1.0
f1 := f64(3.14)
f2 := f32(3.14)
```

If you do not specify the type explicitly, by default float literals
will have the type of `f64`.
A float literal may start with a decimal point, as in `.5`. A second decimal point,
as in `.1.2`, is an error.

Integer literals can be assigned to `f32` and `f64` variables without a cast.
Unary `+`, unary `-`, parentheses, and arithmetic on integer literals and on the
constants declared with them preserve this behavior:

```v
const tile_size = 32

mut a := f32(0)
a = 1
a = -1
assert a == f32(-1)
a = 6 * tile_size
assert a == f32(192)
```

This does not make typed integer variables implicitly assignable to `f32`;
use an explicit conversion such as `a = f32(value)` for those variables.

Float literals can also be declared as a power of ten:

```v
f0 := 42e1 // 420
f1 := 123e-2 // 1.23
f2 := 456e+2 // 45600
```

#### Checked integer arithmetic

At runtime, integer arithmetic wraps on overflow, a shift by the bit width or more gives `0`,
and a cast to a smaller integer type keeps the low bits.
By default, dividing the minimum signed integer by `-1` returns that minimum value,
and the corresponding remainder is `0`. Integer division and remainder by zero panic at runtime.
These rules also apply to `/=` and `%=`.
String interpolation preserves that integer width before formatting a wrapped result.

For arithmetic and bitwise compound assignments other than shifts, an integer literal
must fit the target type. For example, the compiler rejects both `n += 256` and `n += -1`
when `n` is a `u8`.

Known excessive literal counts for `<<` and `>>` are rejected at compile time. For a direct
integer-literal left operand, these operators reject literal counts of 64 or more. Use a wider left
operand, such as `u128(1) << 100`, when a 128-bit shift is intended. These compile-time checks are
separate from the runtime behavior of shifts whose counts are not known until the program runs.

Two opt-in flags turn the runtime behaviors into panics:

* `v -check-overflow` checks `+`, `-`, `*`, `++`, `--`, and `min / -1` and `min % -1`
  (with their compound forms like `-=`, `/=`). In code outside the standard library, it also
  checks the negation of the minimum value (`-x` for `x == min_i64`), and shifts whose count is
  negative or not less than the bit width of the left operand.
* `v -check-casts` checks integer casts that lose information, like `i8(i64(300))`, `u8(-1)`
  or `u64(i64(-5))`. Casts from floats, or to `char` and enums, are not checked. Only code
  outside the standard library is checked, since vlib uses truncating casts on purpose
  (hashes, byte extraction).

A function tagged with `@[ignore_overflow]` is not checked by either flag:

```v
@[ignore_overflow]
fn hash_step(h u32, b u8) u32 {
	return (h ^ u32(b)) * 16777619 // wraps on purpose
}
```

For `+`, `-` and `*` on signed integer constants, the compiler gives a notice at compile time
where it is sure that `-check-overflow` would stop the operation at run time, like
`x := max_i64 + 1` or `return i8(100) * 2`. Like that check it uses the left operand's type,
so `1 + i8(127)` is not reported. It reports only an expression that its statement always
evaluates (not an arm of `if` or `match`, a loop body, a call argument or a constant's
initializer), outside generic functions and functions tagged `@[ignore_overflow]`, and it does
not find every such overflow. The program builds as before.

### Arrays

Returning a new array through helper calls preserves each helper's parameter scope.
Chained array methods also use the concrete result type of a generic mapper, as in
`values.map(it.str()).join(', ')`.


An array is a collection of data elements of the same type. An array literal is a
list of expressions surrounded by square brackets. An individual element can be
accessed using an *index* expression. Indexing starts from `0`.
An array literal cannot be an assignment target. Store the array in a mutable variable
to replace the array or update its elements.

Array elements must have a value type: `void` is not allowed, including through aliases or
nested arrays. Arrays of `voidptr` or functions returning `void` are allowed.

A string literal keeps its string type even when its text names a type alias.
For example, `['Speed']` contains strings, while `[Speed(7)]` contains `Speed` values.

In `==` and `!=` comparisons, array and map literals use the element or value type of the
other operand. This also applies when that operand propagates an option or result with `?`
or `!`. Operands are evaluated from left to right.

After an array literal, separate `&&` from either adjacent token with whitespace or a comment
to use logical AND, as in `a == [] && flag`. An attached `[]&&Type{}` declares an array of
references to references. Separate `&` on both sides to use the binary AND operator;
`[]&Type{}` and `[] &Type{}` remain array initializers with reference elements.

```v
mut nums := [10, 20, 30]
println(nums) // `[10, 20, 30]`
println(nums[0]) // `10`
println(nums[1]) // `20`

nums[1] = 5
println(nums) // `[10, 5, 30]`
```

<a id='array-operations'></a>

An element can be appended to the end of an array using the push operator `<<`.
It can also append an entire array.

The C backend uses typed stores for scalar element assignments and single-element appends.
Assignments retain bounds checking. Appends retain capacity checks and detach slice storage
when needed. The right-hand side can grow the array before the final element address is resolved.

```v
mut nums := [1, 2, 3]
nums << 4
println(nums) // "[1, 2, 3, 4]"

// append array
nums << [5, 6, 7]
println(nums) // "[1, 2, 3, 4, 5, 6, 7]"
```

Use `<< ...array` to explicitly append the array's elements. When appending an array of
concrete values to an empty interface array, `<< array` appends the whole array as one
interface value, while `<< ...array` converts and appends each element separately.
For example, with `interface Value {}`, appending `['IT']` to `[]Value{}` produces
`[Value(['IT'])]` with `<<` and `[Value('IT')]` with `<< ...`.
`insert(index, ...array)` and `prepend(...array)` also convert each source element to the
destination element type before inserting it.

```v
mut names := ['John']
names << 'Peter'
names << 'Sam'
// names << 10  <-- This will not compile. `names` is an array of strings.
```

`val in array` returns true if the array contains `val`. See [`in` operator](#in-operator).

```v
names := ['John', 'Peter', 'Sam']
println('Alex' in names) // "false"
```

Use `<< ...array` to explicitly append the array's elements. For an interface array,
`<< array` can append the whole array as one interface value, while `<< ...array`
converts each element separately. `array.insert(index, ...values)` and
`array.prepend(...values)` also convert each source element to the destination element type.

The display representation of a string array wraps each element in single quotes.
Quotes in the elements stay verbatim, so arrays with different element boundaries
can produce identical display strings. Compare the arrays directly for equality
and use a serialization format when the element boundaries must be recoverable.

#### Array Fields

There are two fields that control the "size" of an array:

* `len`: *length* - the number of pre-allocated and initialized elements in the array
* `cap`: *capacity* - the amount of memory space which has been reserved for elements,
  but not initialized or counted as elements. The array can grow up to this size without
  being reallocated. Usually, V takes care of this field automatically but there are
  cases where the user may want to do manual optimizations (see [below](#array-initialization)).

```v
mut nums := [1, 2, 3]
println(nums.len) // "3"
println(nums.cap) // "3" or greater
nums = [] // The array is now empty
println(nums.len) // "0"
```

`data` is a field (of type `voidptr`) with the address of the first
element. This is for low-level [`unsafe`](#memory-unsafe-code) code.

> [!NOTE]
> Fields are read-only and can't be modified by the user.

#### Array Initialization

The type of an array is determined by the first element:

* `[1, 2, 3]` is an array of ints (`[]int`).
* `['a', 'b']` is an array of strings (`[]string`).

The user can explicitly specify the type for the first element: `[u8(16), 32, 64, 128]`.
V arrays are homogeneous (all elements must have the same type).
This means that code like `[1, 'a']` will not compile.

Array elements must be written inside square brackets. Braces accept named initializer
parameters only; `[]int{1, 2, 3}` and `[3]int{1, 2, 3}` are syntax errors.
Use `[1, 2, 3]` for a dynamic array or `[1, 2, 3]!` for a fixed array instead.

The above syntax is fine for a small number of known elements but for very large or empty
arrays there is a second initialization syntax:

```v
mut a := []int{len: 10000, cap: 30000, init: 3}
```

This creates an array of 10000 `int` elements that are all initialized with `3`. Memory
space is reserved for 30000 elements. The parameters `len`, `cap` and `init` are optional;
`len` defaults to `0` and `init` to the default initialization of the element type (`0`
for numerical type, `''` for `string`, etc). The run time system makes sure that the
capacity is not smaller than `len` (even if a smaller value is specified explicitly):

```v
arr := []int{len: 5, init: -1}
// `arr == [-1, -1, -1, -1, -1]`, arr.cap == 5

// Declare an empty array:
users := []int{}
```

Setting the capacity improves performance of pushing elements to the array
as reallocations can be avoided:

```v
mut numbers := []int{cap: 1000}
println(numbers.len) // 0
// Now appending elements won't reallocate
for i in 0 .. 1000 {
	numbers << i
}
```

> [!NOTE]
> The above code uses a [range `for`](#range-for) statement.

You can initialize the array by accessing the `index` variable which gives
the index as shown here:

```v
count := []int{len: 4, init: index}
assert count == [0, 1, 2, 3]

mut square := []int{len: 6, init: index * index}
// square == [0, 1, 4, 9, 16, 25]
```

#### Array update syntax

V lets you initialise an array by spreading an existing array, optionally
followed by additional elements:

```v
base := [1, 2]
a := [...base, 3, 4]
assert a == [1, 2, 3, 4]

// Append to a copy of `base`, leaving `base` itself unchanged:
mut b := [...base]
b << 99
assert base == [1, 2]
assert b == [1, 2, 99]
```

This is functionally equivalent to cloning the array and appending to it,
except that you don't have to declare a mutable variable for the intermediate
value, and the additional elements may be inlined at the call site.

#### Array Types

An array can be of these types:

| Types        | Example Definition                   |
|--------------|--------------------------------------|
| Number       | `[]int,[]i64`                        |
| String       | `[]string`                           |
| Rune         | `[]rune`                             |
| Boolean      | `[]bool`                             |
| Array        | `[][]int`                            |
| Struct       | `[]MyStructName`                     |
| Channel      | `[]chan f64`                         |
| Function     | `[]MyFunctionType` `[]fn (int) bool` |
| Interface    | `[]MyInterfaceName`                  |
| Sum Type     | `[]MySumTypeName`                    |
| Generic Type | `[]T`                                |
| Map          | `[]map[string]f64`                   |
| Enum         | `[]MyEnumType`                       |
| Alias        | `[]MyAliasTypeName`                  |
| Thread       | `[]thread int`                       |
| Reference    | `[]&f64`                             |
| Shared       | `[]shared MyStructType`              |
| Option       | `[]?f64`                          |

**Example Code:**

This example uses [Structs](#structs) and [Sum Types](#sum-types) to create an array
which can handle different types (e.g. Points, Lines) of data elements.

```v
struct Point {
	x int
	y int
}

struct Line {
	p1 Point
	p2 Point
}

type ObjectSumType = Line | Point

mut object_list := []ObjectSumType{}
object_list << Point{1, 1}
object_list << Line{
	p1: Point{3, 3}
	p2: Point{4, 4}
}
dump(object_list)
/*
object_list: [ObjectSumType(Point{
    x: 1
    y: 1
}), ObjectSumType(Line{
    p1: Point{
        x: 3
        y: 3
    }
    p2: Point{
        x: 4
        y: 4
    }
})]
*/
```

#### Multidimensional Arrays

Arrays can have more than one dimension.

2d array example:

```v
mut a := [][]int{len: 2, init: []int{len: 3}}
a[0][1] = 2
println(a) // [[0, 2, 0], [0, 0, 0]]
```

3d array example:

```v
mut a := [][][]int{len: 2, init: [][]int{len: 3, init: []int{len: 2}}}
a[0][1][1] = 2
println(a) // [[[0, 0], [0, 2], [0, 0]], [[0, 0], [0, 0], [0, 0]]]
```

#### Array methods

A function literal passed to `map` uses its return type for the output elements. Its parameters
and nested array expressions have their own scope, including parameters named `it`.

All arrays can be easily printed with `println(arr)` and converted to a string
with `s := arr.str()`.

Copying the data from the array is done with `.clone()`:

```v
nums := [1, 2, 3]
nums_copy := nums.clone()
```

Arrays can be efficiently filtered and mapped with the `.filter()` and
`.map()` methods:

```v
nums := [1, 2, 3, 4, 5, 6]
even := nums.filter(it % 2 == 0)
println(even) // [2, 4, 6]
// filter can accept anonymous functions
even_fn := nums.filter(fn (x int) bool {
	return x % 2 == 0
})
println(even_fn)
```

When a call supplies the callback to `.filter()`, the call runs once before the loop.
The implicit `it` is only available while evaluating each element's predicate.

```v
words := ['hello', 'world']
upper := words.map(it.to_upper())
println(upper) // ['HELLO', 'WORLD']
// map can also accept anonymous functions
upper_fn := words.map(fn (w string) string {
	return w.to_upper()
})
println(upper_fn) // ['HELLO', 'WORLD']
```

`it` is a builtin variable which refers to the element currently being
processed in filter/map methods.

User-defined struct methods named `map` keep their declared return type, including when chained.
Additionally, `.any()` and `.all()` can be used to conveniently test
for elements that satisfy a condition.

The default C and FastC backends evaluate the predicate for every element, even
when an earlier element has already determined the result of `.any()` or `.all()`.

```v
nums := [1, 2, 3]
println(nums.any(it == 2)) // true
println(nums.all(it >= 2)) // false
```

For `s.bytes().any(...)` and `s.bytes().all(...)`, the compiler can scan the string directly
without allocating a temporary byte array when the predicate only compares bytes with literals
or uses builtin byte classifiers such as `is_digit()`. Explicit lambda parameters may shadow
the string receiver: `s.bytes().all(|s| s.is_digit())` checks whether every byte is a digit.

There are further built-in methods for arrays:

* `a.repeat(n)` concatenates the array elements `n` times
* `a.insert(i, val)` inserts a new element `val` at index `i` and
  shifts all following elements to the right
* `a.insert(i, [3, 4, 5])` inserts several elements
* On the C backend, `a.try_push(val)` appends one element and `a.try_insert(i, val)` inserts
  one element without growing the array. Both return `false` and leave the array unchanged
  if it is full or is a slice. Insertion also fails if `i` is outside `0` through `a.len`.
* `a.prepend(val)` inserts a value at the beginning, equivalent to `a.insert(0, val)`
* `a.prepend(arr)` inserts elements of array `arr` at the beginning
* `a.trim(new_len)` shortens the array to `new_len` elements. It panics for negative lengths
  and does nothing if `new_len >= a.len`.
* `a.clear()` empties the array without changing `cap` (equivalent to `a.trim(0)`)
* `a.delete_many(start, size)` removes `size` consecutive elements from index `start`,
  preserving order. On the C backend, it reuses the backing buffer and keeps capacity when
  no slices share it
* `a.delete(index)` equivalent to `a.delete_many(index, 1)`
* `a.delete_last()` removes the last element; on the C backend it does not change `cap`
* `a.first()` equivalent to `a[0]`
* `a.last()` equivalent to `a[a.len - 1]`
* `a.pop()` removes the last element and returns it
* `a.reverse()` makes a new array with the elements of `a` in reverse order
* `a.reverse_in_place()` reverses the order of elements in `a`
* `a.join(joiner)` concatenates an array of strings into one string
  using `joiner` string as a separator

See all methods of [array](https://modules.vlang.io/builtin.html#array)

See also [vlib/arrays](https://modules.vlang.io/arrays.html).

##### Sorting Arrays

Sorting arrays of all kinds is very simple and intuitive. Special variables `a` and `b`
are used when providing a custom sorting condition.

```v
mut numbers := [1, 3, 2]
numbers.sort() // 1, 2, 3
numbers.sort(a > b) // 3, 2, 1
```

`sorted()` returns a sorted copy. Alias element types keep their overloaded `<` operator,
including when the receiver is an array literal or a parenthesized array literal.
Nested `sort()` and `sorted()` conditions each have their own `a` and `b` bindings.
Lambda parameters also shadow matching names from an enclosing sorting condition.

```v
struct User {
	age  int
	name string
}

mut users := [User{21, 'Bob'}, User{20, 'Zarkon'}, User{25, 'Alice'}]
users.sort(a.age < b.age) // sort by User.age int field
users.sort(a.name > b.name) // reverse sort by User.name string field
```

V also supports custom sorting, through the `sort_with_compare` array method.
The comparison function takes two pointers to the array element type and returns an `int`.
For arrays of pointers, an inline comparator can also take the pointer elements
directly as `mut` parameters.
Useful for sorting on multiple fields at the same time by custom sorting rules.
The code below sorts the array ascending on `name` and descending `age`.

```v
struct User {
	age  int
	name string
}

mut users := [User{21, 'Bob'}, User{65, 'Bob'}, User{25, 'Alice'}]

custom_sort_fn := fn (a &User, b &User) int {
	// return -1 when a comes before b
	// return 0, when both are in same order
	// return 1 when b comes before a
	if a.name == b.name {
		if a.age < b.age {
			return 1
		}
		if a.age > b.age {
			return -1
		}
		return 0
	}
	if a.name < b.name {
		return -1
	} else if a.name > b.name {
		return 1
	}
	return 0
}
users.sort_with_compare(custom_sort_fn)
```

#### Array Slices

Iteration over an array slice keeps the array's element type: iterating `[]string` yields
strings, including when the containing function is reached through generic calls.
The slice bounds in a `for ... in` loop are evaluated once, before the first iteration.

A slice is a part of a parent array. Initially it refers to the elements
between two indices separated by a `..` operator. The right-side index must
be greater than or equal to the left side index.

If a right-side index is absent, it is assumed to be the array length. If a
left-side index is absent, it is assumed to be 0.

```v
nums := [0, 10, 20, 30, 40]
println(nums[1..4]) // [10, 20, 30]
println(nums[..4]) // [0, 10, 20, 30]
println(nums[1..]) // [10, 20, 30, 40]
```

Slicing a dynamic array keeps its declared alias, even through a chain of aliases.
You can slice the result again using either ordinary or negative indexes.

```v
type Numbers = []int
type Scores = Numbers

fn main() {
	scores := Scores([2, 4, 6, 8])
	tail := scores[1..]
	assert typeof(tail).name == 'Scores'
	assert tail[..2][0] == 4
	assert tail#[-1..][0] == 8
}
```

In V slices are arrays themselves (they are not distinct types). As a result
all array operations may be performed on them. E.g. they can be pushed onto an
array of the same type:

```v
array_1 := [3, 5, 4, 7, 6]
mut array_2 := [0, 1]
array_2 << array_1[..3]
println(array_2) // `[0, 1, 3, 5, 4]`
```

A slice is always created with the smallest possible capacity `cap == len` (see
[`cap` above](#array-initialization)) no matter what the capacity or length
of the parent array is. As a result it is immediately reallocated and copied to another
memory location when the size increases thus becoming independent from the
parent array (*copy on grow*). In particular pushing elements to a slice
does not alter the parent:

When a slice expression like `a[2..4]` is assigned outside `unsafe` and either
the parent array or the resulting slice is mutable, V inserts an implicit
`.clone()` and shows a notice. This prevents changes through one array from
affecting the other. If both arrays are immutable, the slice safely reuses the
parent array's memory without cloning. The shared-memory examples below
therefore use `unsafe {}` intentionally.
Printing or interpolating the parent array shows changes made through such a shared slice.
Formatting such a mutated array with `-b wasm` currently reports an unsupported
runtime-formatting error.

```v
mut a := [0, 1, 2, 3, 4, 5]

// Create a slice, that reuses the *same memory* as the parent array
// initially, without doing a new allocation:
mut b := unsafe { a[2..4] } // the contents of `b`, reuses the memory, used by the contents of `a`.

b[0] = 7 // Note that `b[0]` and `a[2]` refer to *the same element* in memory.
println(a) // `[0, 1, 7, 3, 4, 5]` - changing `b[0]` above, changed `a[2]` too.

// the content of `b` will get reallocated, to have room for the `9` element:
b << 9
// The content of `b`, is now reallocated, and fully independent from the content of `a`.

println(a) // `[0, 1, 7, 3, 4, 5]` - no change, since the content of `b` was reallocated,
// to a larger block, before the appending.

println(b) // `[7, 3, 9]` - the contents of `b`, after the reallocation, and appending of the `9`.
```

Appending to the parent array, may or may not make it independent from its child slices.
The behaviour depends on the *parent's capacity* and is predictable:

```v
mut a := []int{len: 5, cap: 6, init: 2}
mut b := unsafe { a[1..4] } // the contents of `b` uses part of the same memory, that is used by `a` too

a << 3
// still no reallocation of `a`, since `a.len` still fits in `a.cap`
b[2] = 13 // `a[3]` is modified, through the slice `b`.

a << 4
// the content of `a` has been reallocated now, and is independent from `b` (`cap` was exceeded by `len`)
b[1] = 3 // no change in `a`

println(a) // `[2, 2, 2, 13, 2, 3, 4]`
println(b) // `[2, 3, 13]`
```

You can call .clone() on the slice, if you *do* want to have an independent copy right away:

```v
mut a := [0, 1, 2, 3, 4, 5]
mut b := a[2..4].clone()
b[0] = 7 // Note: `b[0]` is NOT referring to `a[2]`, as it would have been, without the `.clone()`
println(a) // [0, 1, 2, 3, 4, 5]
println(b) // [7, 3]
```

If either the parent array or the slice is mutable, V makes an implicit clone
of the slice and displays a notice. Therefore, without the `.clone()` call,
the result of the code above will be the same. When both arrays are immutable,
the slice reuses the parent array's memory because neither array can be changed.
Make the slice in an `unsafe {}` block if you want to share mutable memory;
otherwise use explicit cloning.

```v
mut a := [0, 1, 2, 3, 4, 5]
mut b := a[2..4] // an implicit clone, since `a` and `b` are mutable
b[0] = 7
assert a == [0, 1, 2, 3, 4, 5]
assert b == [7, 3]

c := [0, 1, 2, 3, 4, 5]
mut d := c[2..4] // an implicit clone too: the slice is mutable
d[0] = 7
assert c == [0, 1, 2, 3, 4, 5]
assert d == [7, 3]
```

##### Slices with negative indexes

V supports array and string slices with negative indexes.
Negative indexing starts from the end of the array towards the start,
for example `-3` is equal to `array.len - 3`.
Negative slices have a different syntax from normal slices, i.e. you need
to add a `gate` between the array name and the square bracket: `a#[..-3]`.
The `gate` specifies that this is a different type of slice and remember that
the result is "locked" inside the array.
The returned slice is always a valid array, though it may be empty:

```v
a := [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
println(a#[-3..]) // [7, 8, 9]
println(a#[-20..]) // [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
println(a#[-20..-8]) // [0, 1]
println(a#[..-3]) // [0, 1, 2, 3, 4, 5, 6]

// empty arrays
println(a#[-20..-10]) // []
println(a#[20..10]) // []
println(a#[20..30]) // []
```

#### Array method chaining

You can chain the calls of array methods like `.filter()` and `.map()` and use
the `it` built-in variable to achieve a classic `map/filter` functional paradigm:

```v
// using filter, map and negatives array slices
files := ['pippo.jpg', '01.bmp', '_v.txt', 'img_02.jpg', 'img_01.JPG']
filtered := files.filter(it#[-4..].to_lower() == '.jpg').map(it.to_upper())
// ['PIPPO.JPG', 'IMG_02.JPG', 'IMG_01.JPG']
```

Each method in a chain receives the element type produced by the preceding
method. For example, in `values.map(it.str()).filter(it != '')`, the filter
receives strings even when `values` is a generic array.

Calling `.first()` or `.last()` directly on a nonempty array returned by `m.keys()`,
`m.values()`, or `list.clone()` gives an element of that array's element type.

### Fixed size arrays

Mapping a fixed size array preserves its length and uses the mapping expression or function
return type as its element type. Filtering still produces a dynamic array.

V also supports arrays with fixed size. Calling `sorted()` on a fixed size array
returns a new ordinary array. Unlike ordinary arrays, fixed size arrays have a
constant length. You cannot append elements to them, nor shrink them.
You can only modify their elements in place.

Assigning a fixed size array to a new variable copies its elements. For example, given an
immutable `a` of type `[4]u16`, you can change `b[0]` after `mut b := a` without changing `a[0]`.
Elements that contain references can still share the data they point to.
Equality compares floating-point elements by value, so positive and negative zero compare equal.

A type alias for a fixed size array accepts the same `init:` field as the underlying type.

Fixed size arrays support `first()` and `last()` to read their first and last elements.
Iteration preserves the complete element type, including pointers to generic structs.
For example, iterating over `[2]&Box[string]` yields `&Box[string]` values.

However, access to the elements of fixed size arrays is more efficient,
they need less memory than ordinary arrays, and unlike ordinary arrays,
their data is on the stack, so you may want to use them as buffers if you
do not want additional heap allocations.

Most methods are defined to work on ordinary arrays, not on fixed size arrays.
You can convert a fixed size array to an ordinary array with slicing:

```v
mut fnums := [3]int{} // fnums is a fixed size array with 3 elements.
fnums[0] = 1
fnums[1] = 10
fnums[2] = 100
println(fnums) // => [1, 10, 100]
println(typeof(fnums).name) // => [3]int

fnums2 := [1, 10, 100].to_fixed_size() // explicit conversion syntax
fnums3 := [1, 10, 100]! // short init syntax, equivalent to `.to_fixed_size()`

anums := fnums[..] // same as `anums := fnums[0..fnums.len]`
println(anums) // => [1, 10, 100]
println(typeof(anums).name) // => []int
```

You can also index the value directly where a function returns a fixed size array.

Whole fixed size arrays and their ranges can be passed to mutable array parameters.
These arguments borrow the original elements, so writes through either the array parameter
or another alias are immediately visible through both. Returned or stored views keep sharing
those elements. Local storage is moved to the heap before references to it are formed, so
retained views remain valid after the local goes out of scope. A callee can also retain a
reference to the separately allocated array header. Growing or reassigning that header follows
the usual array slice rules and leaves the original fixed array's size unchanged.
Immutable array-reference parameters, including each variadic argument, also borrow the
original elements. These rules also apply to array-reference parameters declared through aliases.
Fixed array values introduced by guards, multi-declarations, loop bindings, or select receives
also receive durable storage when passed to a retaining array-reference parameter.
Indexed fixed elements of dynamic arrays retain their original backing buffer, including through
managed slice aliases, so retained headers preserve writes and remain valid after owner cleanup.
The same rule applies to fixed elements obtained through `first()` or `last()`.
Fixed values read from maps, including inline fields, are copied into independent durable storage.
Mutable iteration over those fixed elements preserves the same backing lifetime.
Pointer fields and indexed pointers retain the original fixed-array roots recorded by their owners.
Borrowing does not clone elements or require a `clone()` method.

Passing a local struct's fixed-array storage by reference keeps the local on the stack when
the called function only reads or writes scalar fields and array elements, or passes the
reference, or the address of an element (`&buf[i]`), straight on to a function that does the
same. Calls that may retain the storage still move it to the heap; `-warn-about-allocs` reports
these moves.
This also applies to reference receivers and implicitly referenced arguments when the callee
calls a Result-returning function. Handling that Result with `!` or `or` does not itself
require heap storage for a borrowed local. Pointers carried inside an aggregate still retain
their original storage when the callee saves or returns them.
A method can also copy a pointer field into a local and increment a scalar through it
(e.g. `mut w := unsafe { c.w }` followed by `w.n++`) without moving the receiver to the heap.
Returning a pointer into the receiver's fixed array still requires durable storage.
Calls through local function values remain conservative, including values that shadow
function names.
Explicitly destroying owned source elements invalidates views of those elements, as with other
borrowed slices.
With ownership checking enabled, returning or storing a view copies its buffer to independent
storage. Owned elements are cloned so the retained value has independent owners. Retained array
references, including those stored inside options, receive a separate header, so other aliases
in the callee still share the original elements.
An operation that detaches a borrowed buffer also clones its owned elements. Such elements
need a compatible `clone()` method or `IClone` support. Retaining or detaching a nonempty
uncloneable borrowed buffer panics; borrowing it or changing its elements in place is allowed.
An empty view can grow without cloning any source elements.

Note that slicing will cause the data of the fixed size array to be copied to
the newly created ordinary array. The exception is a slice that is written to:
passing it as a `mut` argument, changing its elements, iterating over it with
`for mut`, or calling `sort()`, `sort_with_compare()` or `reverse_in_place()` on it,
updates the fixed size array itself:

```v
fn fill(mut a []int) {
	for i in 0 .. a.len {
		a[i] = 9
	}
}

mut fixed := [4, 3, 2, 1]!
fill(mut fixed[2..])
println(fixed) // => [4, 3, 9, 9]
fixed[..2].sort()
println(fixed) // => [3, 4, 9, 9]
```

To copy elements into an existing array instead, use the builtin `copy` function.
Like Go's `copy`, it copies as many elements as both arguments have, returns that
number, and handles overlapping arguments. The destination can be an ordinary array,
a fixed size array, or a slice of either, and is updated in place. The source can
also be a string, when the destination holds bytes:

```v
items := [1, 2, 3, 4, 5]
mut fixed := [4]int{}
println(copy(mut fixed, items)) // => 4
println(fixed) // => [1, 2, 3, 4]
copy(mut fixed[2..], [9, 9, 9])
println(fixed) // => [1, 2, 9, 9]
mut buf := []u8{len: 3}
copy(mut buf, 'hello')
println(buf.bytestr()) // => hel
```

### Maps

To pass a map's address as a `voidptr`, use `voidptr(&m)`.
Casting the map value itself with `voidptr(m)` is invalid, including inside `unsafe`.

Methods and references on map iteration values address the stored element, including nested maps.
Postfix updates to a mutable map value field, such as `m[key].level++`, update the stored
entry and insert a zero value first when the key is absent. The key is evaluated once.
Field updates through nested maps, such as `m[outer][inner].count = 21`, `+=`, and `++`,
also update the stored entries. A missing outer key first gets an empty inner map. Reads such as
`m[outer][inner].count` do not insert keys.

```v
struct Counter {
mut:
	count int
}

fn main() {
	mut counters := map[string]map[string]Counter{}
	counters['group']['item'].count = 21
	counters['other']['item'].count++
	assert counters['group']['item'].count == 21
	assert counters['other']['item'].count == 1
	assert counters['missing']['item'].count == 0
	assert 'missing' !in counters
}
```

Internal map methods, such as `get`, are private and cannot be passed as function values.
Use indexing (`m[key]`) and the public map operations to access entries.

On the C backend, `m.try_put(key, value)` updates a mutable map without growing or rehashing
its storage. Updating an existing entry succeeds even when the map is full. If a new entry
would require growth or rehashing, it returns `false` and leaves the map unchanged.
The map still clones new string keys.

```v
mut m := map[string]int{} // a map with `string` keys and `int` values
m['one'] = 1
m['two'] = 2
println(m['one']) // "1"
println(m['bad_key']) // "0"
println('bad_key' in m) // Use `in` to detect whether such key exists
println(m.keys()) // ['one', 'two']
m.delete('two')
```

Maps can have keys of type string, rune, integer, float, voidptr,
enum, or fixed arrays of those supported key types.
Struct keys are rejected, including when a generic key parameter is instantiated with a struct.
The native ARM64 backend keeps fixed-array keys distinct from string keys even when their
storage sizes are equal.

The whole map can be initialized using this short syntax:

```v
numbers := {
	'one': 1
	'two': 2
}
println(numbers)
```

If a key is not found, a zero value is returned by default:

```v
sm := {
	'abc': 'xyz'
}
val := sm['bad_key']
println(val) // ''
```

```v
intm := {
	1: 1234
	2: 5678
}
s := intm[3]
println(s) // 0
```

It's also possible to use an `or {}` block to handle missing keys:

```v
mm := map[string]int{}
val := mm['bad_key'] or { panic('key not found') }
```

Inside `unsafe`, `&m[key]` is the address of the stored entry. If the key is missing, it is the
address of a default value that is not added to the map. That value is reset when the same
expression runs again, and it is gone when the current function returns (or, in the initializer
of a constant or global, when the initializer ends), so do not return the pointer or store it
for later. Use `or { nil }` to get `nil` instead:

```v
mut ages := {
	'bob': 30
}
unsafe {
	bob := &ages['bob']
	*bob = 31
	missing := &ages['alice'] or { nil }
	assert missing == nil
}
assert ages['bob'] == 31
```

Modules can opt into stricter map indexing:

```v
@[strict_map_index]
module main

fn main() {
	m := {
		'abc': 'xyz'
	}
	value := m['abc'] or { panic('missing map key') }
	if other := m['abc'] {
		println(other)
	}
	// m['bad_key'] // compile error in `@[strict_map_index]` modules
	println(value)
}
```

You can also check, if a key is present, and get its value, if it was present, in one go:

```v
m := {
	'abc': 'def'
}
if v := m['abc'] {
	println('the map value for that key is: ${v}')
}
```

Note: map indexing returns a copy of the stored value, including with `or {}`
and `if v := m[key] {}`. Mutating that local value does not update the value
stored in the map.

To update a stored value, mutate `m[key]` directly or assign the modified value
back to the map:

```v
mut data := map[string][]int{}
key := 'odd'
value := 1
if _ := data[key] {
	data[key] << value
} else {
	data[key] = [value]
}
```

The same option check applies to arrays:

```v
arr := [1, 2, 3]
large_index := 999
val := arr[large_index] or { panic('out of bounds') }
println(val)
// you can also do this, if you want to *propagate* the access error:
val2 := arr[333]!
println(val2)
```

V also supports nested maps:

```v
mut m := map[string]map[string]int{}
m['greet'] = {
	'Hello': 1
}
m['place'] = {
	'world': 2
}
m['code']['orange'] = 123
print(m)
```

Maps are ordered by insertion, like dictionaries in Python. The order is a
guaranteed language feature. This may change in the future.

See all methods of
[map](https://modules.vlang.io/builtin.html#map)
and
[maps](https://modules.vlang.io/maps.html).

### Map update syntax

As with structs, V lets you initialise a map with an update applied on top of
another map:

```v
const base_map = {
	'a': 4
	'b': 5
}

foo := {
	...base_map
	'b': 88
	'c': 99
}

println(foo) // {'a': 4, 'b': 88, 'c': 99}
```

This is functionally equivalent to cloning the map and updating it, except that
you don't have to declare a mutable variable:

```v failcompile
// same as above (except mutable)
mut foo := base_map.clone()
foo['b'] = 88
foo['c'] = 99
```

## Module imports

For information about creating a module, see [Modules](#modules).

Modules can be imported using the `import` keyword:

```v
import os

fn main() {
	// read text from stdin
	name := os.input('Enter your name: ')
	println('Hello, ${name}!')
}
```

This program can use any public definitions from the `os` module, such
as the `input` function. See the [standard library](https://modules.vlang.io/)
documentation for a list of common modules and their public symbols.

By default, you have to specify the module prefix every time you call an external function.
This may seem verbose at first, but it makes code much more readable
and easier to understand - it's always clear which function from
which module is being called. This is especially useful in large code bases.

A function declared in the current module, or stored in a local variable, keeps its own
behavior even when it has the same name as a standard library function. For example,
`join_path('a', 'b')` calls that binding; `os.join_path('a', 'b')` calls the `os` function.
A local function binding also takes precedence inside the library module that defines
the same function name.

Cyclic module imports are not allowed, like in Go.

### Selective imports

You can also import specific functions and types from modules directly:

```v
import os { input }

fn main() {
	// read text from stdin
	name := input('Enter your name: ')
	println('Hello, ${name}!')
}
```

> [!NOTE]
> This will import the module as well. Also, this is not allowed for
> constants - they must always be prefixed.

You can import several specific symbols at once:

```v
import os { input, user_os }

name := input('Enter your name: ')
println('Name: ${name}')
current_os := user_os()
println('Your OS is ${current_os}.')
```

A selective import applies to its own file. When it names a type, and another file of the same
module declares a type with that name, the file with the import uses the imported type. The other
files of the module keep using their own.

### Module hierarchy

> [!NOTE]
> This section is valid when .v files are not in the project's root directory.

Modules names in .v files, must match the name of their directory.

A .v file `./abc/source.v` must start with `module abc`. All .v files in this directory
belong to the same module `abc`. They should also start with `module abc`.

If you have `abc/def/`, and .v files in both folders, you can `import abc`, but you will have
to `import abc.def` too, to get to the symbols in the subfolder. It is independent.

In `module name` statement, name never repeats directory's hierarchy, but only its directory.
So in `abc/def/source.v` the first line will be `module def`, and not `module abc.def`.

`import module_name` statements must respect file hierarchy, you cannot `import def`, only
`abc.def`

Referring to a module symbol such as a function or const, only needs module name as prefix:

```v ignore
module def

// func is a dummy example function.
pub fn func() {
	println('func')
}
```

can be called like this:

```v ignore
module main

import def

fn main() {
	def.func()
}
```

A function, located in `abc/def/source.v`, is called with `def.func()`, not `abc.def.func()`

This always implies a *single prefix*, whatever sub-module depth. This behavior flattens
modules/sub-modules hierarchy. Should you have two modules with the same name in different
directories, then you should use Module import aliasing (see below).


### Module import aliasing

Any imported module name can be aliased using the `as` keyword:

> [!NOTE]
> This example will not compile unless you have created `mymod/sha256/somename.v`
> (submodule names are determined by their path, not by the names of the .v file(s) in them).

```v failcompile
import crypto.sha256
import mymod.sha256 as mysha256

fn main() {
	v_hash := sha256.sum('hi'.bytes()).hex()
	my_hash := mysha256.sum('hi'.bytes()).hex()
	assert my_hash == v_hash
}
```

A nested module such as `app.html` can import a distinct module named `net.html`, with or without
an alias. Their full module paths determine their identities.
A module cannot import its own full path, even when the project has no `v.mod` file.

You cannot alias an imported function or type.
However, you _can_ redeclare a type.

```v
import time
import math

type MyTime = time.Time

fn (mut t MyTime) century() int {
	return int(1.0 + math.trunc(f64(t.year) * 0.009999794661191))
}

fn main() {
	mut my_time := MyTime{
		year:  2020
		month: 12
		day:   25
	}
	println(time.new(my_time).http_header_string())
	println('Century: ${my_time.century()}')
}
```

## Statements & expressions

### If

```v
a := 10
b := 20
if a < b {
	println('${a} < ${b}')
} else if a > b {
	println('${a} > ${b}')
} else {
	println('${a} == ${b}')
}
```

`if` statements are pretty straightforward and similar to most other languages.
Unlike other C-like languages,
there are no parentheses surrounding the condition and the braces are always required.
The condition cannot start with another `if`, not even a parenthesized one: store the result of
the inner `if` expression in a variable first.
When the condition starts with a `match` expression, parentheses are required around the
condition, for example `if (match enabled { true { false } else { true } }) { ... }`.

#### `If` expressions
Unlike C, V does not have a ternary operator, that would allow you to do: `x = c ? 1 : 2` .
Instead, it has a bit more verbose, but also clearer to read, ability to use `if` as an
expression. The direct translation in V of the ternary construct above, assuming `c` is a
boolean condition, would be: `x = if c { 1 } else { 2 }`.

Here is another example:
```v
num := 777
s := if num % 2 == 0 { 'even' } else { 'odd' }
println(s)
// "odd"
```

You can use multiple statements in each of the branches of an `if` expression, followed by a final
value, that will become the value of the entire `if` expression, when it takes that branch:
```v
n := arguments().len
x := if n > 2 {
	dump(arguments())
	42
} else {
	println('something else')
	100
}
dump(x)
```

An `if` expression combining a byte value with character literals that fit in a byte retains
the byte type. For example, ``name.bytes().map(if it == `-` { `_` } else { it })`` produces
`[]u8`, so the result supports `.bytestr()`. Wider literals and explicit rune values retain
the rune type.

When comparing an enum value with an `if` or `match` expression using `==` or `!=`,
the enum operand supplies the type for shorthand values such as `.red` in the branches.
This works with the enum operand on either side of the comparison.
Branch-local values keep their declared types; unrelated enum types cannot be compared this way.

Appending an `if` or `match` expression to an enum array also supplies the element type
for shorthand values in its branches. Every branch must produce a compatible enum value.

When the first branch has type `?T`, later branches may supply `T` or `none`.
A function returning `?void` supplies an optional value without a payload; it cannot replace
`none` in a branch that needs `?int` or another option with a payload.

An `if` or `match` expression stored as a function value may combine compatible functions
with `unsafe { nil }`. Branch-local variables retain their types: a `voidptr` variable
cannot be stored as a function value.

#### `If` unwrapping
Anywhere you can use `or {}`, you can also use "if unwrapping". This binds the unwrapped value
of an expression to a variable when that expression is not none nor an error.
An optional struct field can be unwrapped this way even after an earlier `none` check.

```v
m := {
	'foo': 'bar'
}

// handle missing keys
if v := m['foo'] {
	println(v) // bar
} else {
	println('not found')
}
```

```v
fn res() !int {
	return 42
}

// functions that return a result type
if v := res() {
	println(v)
}
```

```v
struct User {
	name string
}

arr := [User{'John'}]

// if unwrapping with assignment of a variable
u_name := if v := arr[0] {
	v.name
} else {
	'Unnamed'
}
println(u_name) // John
```

Use `if mut value := expression { ... }` when the unwrapped variable must be mutable,
for example to pass it to a `mut` parameter. The binding stays mutable throughout the
successful branch, including in `if` expressions and chained calls to generic functions
or methods. This applies to option/result, map lookup, array lookup, and channel receive guards.
Channel receive guards used as values also preserve a trailing `match` expression in either branch.

#### Type checks and casts

You can check the current type of a sum type using `is` and its negated form `!is`.

Note that the variable's declared type stays the sum type itself. In the example
below, `x` has the static type `Alphabet`, even though the value it holds is an
`Abc`. Inside an `is` check (or a `match` branch) the compiler automatically
*smart casts* `x` to the matched variant, so within that block `x` has the static
type `Abc` and you can access its fields directly and safely, without writing an
explicit `as` cast.

You can do it either in an `if`:

```v cgen
struct Abc {
	val string
}

struct Xyz {
	foo string
}

type Alphabet = Abc | Xyz

x := Alphabet(Abc{'test'}) // sum type
if x is Abc {
	// x is automatically cast to Abc and can be used here
	println(x)
}
if x !is Abc {
	println('Not Abc')
}
```

or using `match`:

```v oksyntax
match x {
	Abc {
		// x is automatically cast to Abc and can be used here
		println(x)
	}
	Xyz {
		// x is automatically cast to Xyz and can be used here
		println(x)
	}
}
```

This works also with struct fields:

```v
struct MyStruct {
	x int
}

struct MyStruct2 {
	y string
}

type MySumType = MyStruct | MyStruct2

struct Abc {
	bar MySumType
}

x := Abc{
	bar: MyStruct{123} // MyStruct will be converted to MySumType type automatically
}
if x.bar is MyStruct {
	// x.bar is automatically cast
	println(x.bar)
} else if x.bar is MyStruct2 {
	new_var := x.bar as MyStruct2
	// ... or you can use `as` to create a type cast an alias manually:
	println(new_var)
}
match x.bar {
	MyStruct {
		// x.bar is automatically cast
		println(x.bar)
	}
	else {}
}
```

Mutable variables can change, and doing a cast would be unsafe.
However, sometimes it's useful to type cast despite mutability.
In such cases the developer must mark the expression with the `mut` keyword
to tell the compiler that they know what they're doing.

It works like this:

```v oksyntax
mut x := MySumType(MyStruct{123})
if mut x is MyStruct {
	// x is cast to MyStruct even if it's mutable
	// without the mut keyword that wouldn't work
	println(x)
}
// same with match
match mut x {
	MyStruct {
		// x is cast to MyStruct even if it's mutable
		// without the mut keyword that wouldn't work
		println(x)
	}
}
```

### Match

A match expression can return multiple values. A branch ending with comma-separated values can
be combined with a branch ending in a call that returns the same types.

Conditions that compare different nested fields remain distinct match cases, even when
their final field names and comparison operators are the same.

```v
os := 'windows'
print('V is running on ')
match os {
	'darwin' { println('macOS.') }
	'linux' { println('Linux.') }
	else { println(os) }
}
```

A match statement is a shorter way to write a sequence of `if - else` statements.
When a matching branch is found, the following statement block will be run.
The else branch will be run when no other branches match. Comma-separated case values are
checked in order and evaluation stops when one matches.

The subject of `match` is a full expression; parentheses may enclose only part of it.
Separate `match` from a parenthesized subject with whitespace. An adjacent `match(...)`
calls a function named `match`.

```v
fn match() int {
	return 18
}

fn main() {
	a := 1
	b := 2
	result := match (a << 4) | b {
		18 { 'ok' }
		else { 'else' }
	}
	assert result == 'ok'
	assert match() == 18
}
```

```v
number := 2
s := match number {
	1 { 'one' }
	2 { 'two' }
	else { 'many' }
}
```

A match statement can also to be used as an `if - else if - else` alternative:

```v
match true {
	2 > 4 { println('if') }
	3 == 4 { println('else if') }
	2 == 2 { println('else if2') }
	else { println('else') }
}

// 'else if2' should be printed
```

or as an `unless` alternative: [unless Ruby](https://www.tutorialspoint.com/ruby/ruby_if_else.htm)

```v
match false {
	2 > 4 { println('if') }
	3 == 4 { println('else if') }
	2 == 2 { println('else if2') }
	else { println('else') }
}

// 'if' should be printed
```

A match expression returns the value of the final expression from the matching branch.

A `match` expression can propagate results with `!` in its branches, including results
containing pointers to interfaces. A branch error propagates from the enclosing function.
Where a pointer to an interface is expected, such as `&Shape` or `?&Shape`, the branches
can return pointers to different types that implement that interface.

When inferring an enum result, a qualified value in the first branch, such as `Color.red`,
provides the type for shorthand values such as `.blue` in subsequent branches.
This also applies to parenthesized shorthand values and bitwise expressions with flag enums.

```v
enum Color {
	red
	blue
	green
}

fn is_red_or_blue(c Color) bool {
	return match c {
		.red, .blue { true } // comma can be used to test multiple values
		.green { false }
	}
}
```

A match statement can also be used to branch on the variants of an `enum`
by using the shorthand `.variant_here` syntax. An `else` branch is not allowed
when all the branches are exhaustive.

```v
c := `v`
typ := match c {
	`0`...`9` { 'digit' }
	`A`...`Z` { 'uppercase' }
	`a`...`z` { 'lowercase' }
	else { 'other' }
}

println(typ)
// 'lowercase'
```

A `match` value assigned to a sum type may return its variants directly, including in map
values, appended array elements, and struct fields. Different variant arms are wrapped individually;
numeric arms retain their usual numeric promotion.
Arms that exit through `return` or a non-returning call do not affect that promotion.
Temporary match storage does not construct an unused sum variant or evaluate its field defaults.

A match statement also can match the variant types of a `sumtype`. Note that
in that case, the match is exhaustive, since all variant types are mentioned
explicitly, so there is no need for an `else{}` branch.

```v nofmt
struct Dog {}
struct Cat {}
struct Veasel {}
type Animal = Dog | Cat | Veasel
a := Animal(Veasel{})
match a {
	Dog { println('Bay') }
	Cat { println('Meow') }
	Veasel { println('Vrrrrr-eeee') } // see: https://www.youtube.com/watch?v=qTJEDyj2N0Q
}
```

You can also use ranges as `match` patterns. If the value falls within the range
of a branch, that branch will be executed.

Note that the ranges use `...` (three dots) rather than `..` (two dots). This is
because the range is *inclusive* of the last element, rather than exclusive
(as `..` ranges are). Using `..` in a match branch will throw an error.

```v
const start = 1

const end = 10

c := 2
num := match c {
	start...end {
		1000
	}
	else {
		0
	}
}

println(num)
// 1000
```

Constants can also be used in the range branch expressions.

> [!NOTE]
> `match` as an expression is not usable in `for` loop and `if` statements.

### In operator

`in` allows to check whether an array or a map contains an element.
To do the opposite, use `!in`.

```v
nums := [1, 2, 3]
println(1 in nums) // true
println(4 !in nums) // true
```

> [!NOTE]
> `in` checks if map contains a key, not a value.

```v
m := {
	'one': 1
	'two': 2
}

println('one' in m) // true
println('three' !in m) // true
```

It's also useful for writing boolean expressions that are clearer and more compact:

```v
enum Token {
	plus
	minus
	div
	mult
}

struct Parser {
	token Token
}

parser := Parser{}
if parser.token == .plus || parser.token == .minus || parser.token == .div || parser.token == .mult {
	// ...
}
if parser.token in [.plus, .minus, .div, .mult] {
	// ...
}
```

V optimizes such expressions,
so both `if` statements above produce the same machine code and no arrays are created.

### For loop

V has only one looping keyword: `for`, with several forms.

#### `for`/`in`

This is the most common form. You can use it with an array, map or
numeric range.
The opening `{` of the loop body may appear on the next line after the iterable or range.

##### Array `for`

```v
numbers := [1, 2, 3, 4, 5]
for num in numbers {
	println(num)
}
names := ['Sam', 'Peter']
for i, name in names {
	println('${i}) ${name}')
	// Output: 0) Sam
	//         1) Peter
}
```

The `for value in arr` form is used for going through elements of an array.
If an index is required, an alternative form `for index, value in arr` can be used.

The loop value is read-only by default. To modify elements while looping, declare both the
array and the loop value as mutable. A slice used directly in `for mut` follows the same rule.

```v
mut numbers := [0, 1, 2]
for mut num in numbers {
	num++
}
println(numbers) // [1, 2, 3]
```

By default, array elements are taken by value, if you need elements to be taken by
reference, use `&` on the array you want to iterate over:

```v
struct User {
	name string
}

users := [User{
	name: 'someuserwow99'
}, User{
	name: 'visgod'
}]
// note `&users`, this is how a reference to the elements of the array is received
for user in &users {
	// some operations with `user`
}
```

The same applies to maps.

When an identifier is just a single underscore, it is ignored.

##### Custom iterators

Types that implement a `next` method returning an `Option` can be iterated
with a `for` loop.
An immutable iterator value or parameter is copied for iteration. Its `next` method keeps the
type's declaring module, including when the loop is inside that module.

```v
struct SquareIterator {
	arr []int
mut:
	idx int
}

fn (mut iter SquareIterator) next() ?int {
	if iter.idx >= iter.arr.len {
		return none
	}
	defer {
		iter.idx++
	}
	return iter.arr[iter.idx] * iter.arr[iter.idx]
}

nums := [1, 2, 3, 4, 5]
iter := SquareIterator{
	arr: nums
}
for squared in iter {
	println(squared)
}
```

The code above prints:

```
1
4
9
16
25
```

##### Map `for`

```v
m := {
	'one': 1
	'two': 2
}
for key, value in m {
	println('${key} -> ${value}')
	// Output: one -> 1
	//         two -> 2
}
```

A mutable map iteration value still has the map's element type. Assigning it to a map entry copies
that element, including when its struct type comes from another module.
When iterating a reference to a map (`for key, value in &m`), values with ordinary element types
are pointers to their entries. Assigning one to another variable preserves its reference to the
same entry. If the map element is already a pointer or an optional, the loop value keeps that
element type instead.

On the C backend, a mutable optional loop value obtained through a local map
reference is a copy. Assigning to the loop value updates the copy. Iterate over
the map value itself to replace the stored option.
A pointer to a nested array or map remains a reference container when iterated again,
including through parentheses or a closure capture.
Fixed-array map values also refer to their entry storage, so changes through the reference update
the map value.
An enum entry reference can be compared with an enum value using `==` or `!=`, including
shorthand values such as `.on`. The comparison reads the referenced enum value; comparing two
enum pointers still compares their addresses.
Aliases of array and map pointers preserve these reference semantics, including pointer rebinding.
Parentheses around a mutable map container do not change whether assigning the loop value updates
its entry.
Mutable map parameters, including explicit pointer parameters (`mut m &map[K]V`),
keep ordinary value iteration. A mutable loop value writes through to the map entry.
A mutable pointer-valued loop argument can rebind the stored pointer, including through
parentheses, while a mutable struct argument updates the pointed-to struct.

Either key or value can be ignored by using a single underscore as the identifier.

```v
m := {
	'one': 1
	'two': 2
}
// iterate over keys
for key, _ in m {
	println(key)
	// Output: one
	//         two
}
// iterate over values
for _, value in m {
	println(value)
	// Output: 1
	//         2
}
```

##### Range `for`

```v
// Prints '01234'
for i in 0 .. 5 {
	print(i)
}
```

`low..high` means an *exclusive* range, which represents all values
from `low` up to *but not including* `high`.
The loop captures the initial value of `low` before evaluating `high`.

> [!NOTE]
> This exclusive range notation and zero-based indexing follow principles of
logical consistency and error reduction. As Edsger W. Dijkstra outlines in
'Why Numbering Should Start at Zero'
([EWD831](https://www.cs.utexas.edu/users/EWD/transcriptions/EWD08xx/EWD831.html)),
zero-based indexing aligns the index with the preceding elements in a sequence,
simplifying handling and minimizing errors, especially with adjacent subsequences.
This logical and efficient approach shapes our language design, emphasizing clarity
and reducing confusion in programming.

#### Condition `for`

```v
mut sum := 0
mut i := 0
for i <= 100 {
	sum += i
	i++
}
println(sum) // "5050"
```

This form of the loop is similar to `while` loops in other languages.
The loop will stop iterating once the boolean condition evaluates to false.
Again, there are no parentheses surrounding the condition, and the braces are always required.

#### Bare `for`

```v
mut num := 0
for {
	num += 2
	if num >= 10 {
		break
	}
}
println(num) // "10"
```

The condition can be omitted, resulting in an infinite loop.

#### C `for`

```v
for i := 0; i < 10; i += 2 {
	// Don't print 6
	if i == 6 {
		continue
	}
	println(i)
}
```

Finally, there's the traditional C style `for` loop. It's safer than the `while` form
because with the latter it's easy to forget to update the counter and get
stuck in an infinite loop.

Here `i` doesn't need to be declared with `mut` since it's always going to be mutable by definition.

An unsigned counter in an inclusive loop stops at its type limit before `++` or `--`
would wrap it. The counter can appear on either side of the comparison.

#### Labelled break & continue

`break` and `continue` control the innermost `for` loop by default.
You can also use `break` and `continue` followed by a label name to refer to an outer `for`
loop:

```v
outer: for i := 4; true; i++ {
	println(i)
	for {
		if i < 7 {
			continue outer
		} else {
			break outer
		}
	}
}
```

The label must immediately precede the outer loop.
A labelled loop can iterate over a `filter` or `map` result; `break` and `continue`
refer to that loop after its iterable has been evaluated.
The above code prints:

```
4
5
6
7
```

### Defer

A `defer {}` statement, defers the execution of the block of statements
until the surrounding scope of the defer ends. It is a convenient feature
that allows you to group related actions (getting access to a resource
and cleaning/freeing it after you are done) closely together, instead
of spreading them across multiple potentially very remote lines of code.

A `defer` body inherits the `unsafe` context where it is written, including `defer(fn)`
bodies that run later outside that block. It may also contain its own explicit `unsafe` block.
An `unsafe` block at a later return does not make a previously declared safe `defer` unsafe.

```v
import os

fn read_log() ! {
	mut ok := false
	mut f := os.open('log.txt')!
	defer { f.close() }
	// ...
	if !ok {
		// ...
		// defer statement will be called here, the file will be closed
		return
	}
	// ...
	// defer statement will be called here too, the file will be closed
}
```

If the function returns a value the `defer` block is executed *after* the return
expression is evaluated:

```v
import os

enum State {
	normal
	write_log
	return_error
}

// write log file and return number of bytes written

fn write_log(s State) !int {
	mut f := os.create('log.txt')!
	defer {
		f.close()
	}
	if s == .write_log {
		// `f.close()` will be called after `f.write()` has been
		// executed, but before `write_log()` finally returns the
		// number of bytes written to `main()`
		return f.writeln('This is a log file')
	} else if s == .return_error {
		// the file will be closed after the `error()` function
		// has returned - so the error message will still report
		// it as open
		return error('nothing written; file open: ${f.is_opened}')
	}
	// the file will be closed here, too
	return 0
}

fn main() {
	n := write_log(.return_error) or {
		println('Error: ${err}')
		0
	}
	println('${n} bytes written')
}
```

To access the result of the function inside a `defer` block the `$res()` expression can be used.
`$res()` is only used when a single value is returned, while on multi-return the `$res(idx)`
is parameterized.

```v ignore
fn (mut app App) auth_middleware() bool {
	defer {
		if !$res() {
			app.response.status_code = 401
			app.response.body = 'Unauthorized'
		}
	}
	header := app.get_header('Authorization')
	if header == '' {
		return false
	}
	return true
}

fn (mut app App) auth_with_user_middleware() (bool, string) {
	defer {
		if !$res(0) {
			app.response.status_code = 401
			app.response.body = 'Unauthorized'
		} else {
			app.user = $res(1)
		}
	}
	header := app.get_header('Authorization')
	if header == '' {
		return false, ''
	}
	return true, 'TestUser'
}
```

#### defer in loop scopes:
Defer can be used inside loops too, and the deferred statement will be executed once for each
iteration. You can also have multiple defer statements in the same scope, in which case, they
will be executed in reverse order of their appearance in the source code:
```v
fn main() {
	defer { println('Program finish.') }
	println('Loop start.')
	for i in 1 .. 4 {
		defer { println('Deferred execution for ${i}. Defer 1.') }
		defer { println('Deferred execution for ${i}. Defer 2.') }
		defer { println('Deferred execution for ${i}. Defer 3.') }
		println('Loop iteration: ${i}')
	}
	println('Loop done.')
}
```

The example will print this:
```txt
Loop start.
Loop iteration: 1
Deferred execution for 1. Defer 3.
Deferred execution for 1. Defer 2.
Deferred execution for 1. Defer 1.
Loop iteration: 2
Deferred execution for 2. Defer 3.
Deferred execution for 2. Defer 2.
Deferred execution for 2. Defer 1.
Loop iteration: 3
Deferred execution for 3. Defer 3.
Deferred execution for 3. Defer 2.
Deferred execution for 3. Defer 1.
Loop done.
Program finish.
```

#### defer(fn) {}

Note, that in most of the examples above, the `defer{}` statement was directly inside
a function scope, so it was executed when the function itself returned. Sometimes, you
need to defer a statement to execute right at the function end (like the above), even
if you are inside an inner scope (deep inside an `if` or `for`).

For these more rare cases, you can use: `defer(fn) {}` instead of just `defer {}`.

When a loop reaches a `defer(fn)` block several times, it runs that block once per
registration at function exit. Registrations of one block run together, in reverse
source order of the blocks. Each execution reads its bindings at function exit.
For example, registering an `a` block and then a `b` block on each of two loop
iterations runs the blocks in the order `b, b, a, a`.

#### Recovering from panics

On supported C backend targets (the default), in a program that calls
`recover()`, a panic runs the pending `defer` blocks of every function on the
stack, newest first. Calling `recover()` directly in one of these blocks stops
the panic, and returns its message. The function that deferred the block then
runs its other deferred blocks, and returns normally, with the zero value of its
result type. This is how `recover` works in Go, except that Go runs the deferred
calls of every panic.

```v
fn parse_age(s string) int {
	defer {
		if msg := recover() {
			eprintln('invalid age ${s}: ${msg}')
		}
	}
	age := s.int()
	if age < 0 {
		panic('negative age')
	}
	return age
}

fn main() {
	println(parse_age('42')) // 42
	println(parse_age('-1')) // 0, after printing `invalid age -1: negative age`
}
```

`recover()` returns `none` when there is no panic, and when it is not called
directly in a deferred block that runs because of the panic (for example, in a
function that such a block calls). A block can also run cleanup code without
calling `recover()` itself: the panic then goes on to the callers, and if
nothing recovers it, the program prints the message and exits once all pending
deferred blocks ran. Runtime errors that panic, like an array index out of range,
can be recovered as well. Signals, like a segmentation fault, cannot.

The compiler enables panic recovery if a function it keeps calls `recover()`
or takes `recover` as a function value. The code need never run. For example,
a call in a branch that is never taken still counts. The compiler keeps a
function if the program calls it, takes it as a function value, or marks it
with `@[markused]`.

With `-no-skip-unused`, the compiler keeps every function. The module cache,
enabled by default on supported targets, can also make a call to `recover()`
in an unused function of an imported module count. Use `-nocache` to disable
the cache. When panic recovery is disabled, a panic prints the message and
exits without running deferred blocks.

### Goto

V allows unconditionally jumping to a label with `goto`. The label name must be contained
within the same function as the `goto` statement. A program may `goto` a label outside
or deeper than the current scope. `goto` allows jumping past variable initialization or
jumping back to code that accesses memory that has already been freed, so it requires
`unsafe`.

```v ignore
if x {
	// ...
	if y {
		unsafe {
			goto my_label
		}
	}
	// ...
}
my_label:
```

`goto` should be avoided, particularly when `for` can be used instead.
[Labelled break/continue](#labelled-break--continue) can be used to break out of
a nested loop, and those do not risk violating memory-safety.

## Structs

Concrete struct names can be a single capital letter, such as `M`. Functions can return these
structs directly, as results (`!M`), or as options (`?M`).

```v
struct Point {
	x int
	y int
}

mut p := Point{
	x: 10
	y: 20
}
println(p.x) // Struct fields are accessed using a dot
// Alternative positional syntax; values follow the field declaration order.
p = Point{10, 20}
assert p.x == 10
```

Struct fields can re-use reserved keywords, including C keywords such as `bool`:

```v
struct Employee {
	type string
	name string
}

employee := Employee{
	type: 'FTE'
	name: 'John Doe'
}
println(employee.type)
```

### Heap structs

Structs are allocated on the stack. To allocate a struct on the heap
and get a [reference](#references) to it, use the `&` prefix:

```v
struct Point {
	x int
	y int
}

p := &Point{10, 10}
// References have the same syntax for accessing fields
println(p.x)
```

The type of `p` is `&Point`. It's a [reference](#references) to `Point`.
References are similar to Go pointers and C++ references.

```v
struct Foo {
mut:
	x int
}

fa := Foo{1}
mut a := fa
a.x = 2
assert fa.x == 1
assert a.x == 2

// fb := Foo{ 1 }
// mut b := &fb  // error: `fb` is immutable, cannot have a mutable reference to it
// b.x = 2

mut fc := Foo{1}
mut c := &fc
c.x = 2
assert fc.x == 2
assert c.x == 2
println(fc) // Foo{ x: 2 }
println(c) // &Foo{ x: 2 } // Note `&` prefixed.
```

see also [Stack and Heap](#stack-and-heap)

### Default field values

```v
struct Foo {
	n   int    // n is 0 by default
	s   string // s is '' by default
	a   []int  // a is `[]int{}` by default
	pos int = -1 // custom default value
}
```

All struct fields are zeroed by default during the creation of the struct.
Array and map fields are allocated.
In case of reference value, see [here](#structs-with-reference-fields).

It's also possible to define custom default values.

A keyword-named field can follow a default value on the next line:

```v
struct Settings {
	enabled bool = true
	in      string
}
```

The same rule applies to defaults such as `match` expressions, including fields named `or`.

### Required fields

```v
struct Foo {
	n int @[required]
}
```

You can mark a struct field with the `[required]` [attribute](#attributes), to tell V that
that field must be initialized when creating an instance of that struct.
Required fields must also be supplied when using short struct arguments in function or method calls.

This example will not compile, since the field `n` isn't explicitly initialized:

```v failcompile
_ = Foo{}
```

A generic struct literal follows the same initialization rules after its type arguments
are resolved. This includes literals using a type parameter directly, such as `T{}`.
Use `$zero(T)` when generic code needs a default value to populate explicitly, for
example while decoding data. It applies the struct's field defaults without checking
whether required fields were supplied.

For a struct type, an empty generic optional literal `?T{}` produces `none`, like
an empty concrete optional struct literal. Earlier versions produced a present default
value. To retain that behavior, return `$zero(T)` from a function returning `?T`;
the value is wrapped in a present option.

<a id='short-struct-initialization-syntax'></a>

### Short struct literal syntax

Here "short" means omitting the field names and relying on the struct field
order, so `Point{10, 20}` is a shorter form of `Point{x: 10, y: 20}`.

For imported struct types, both forms report an unknown type using its qualified name
and the same suggestions. Dots in field values do not affect which type name is highlighted.

```v
struct Point {
	x int
	y int
}

long_form := Point{
	x: 30
	y: 4
}
short_form := Point{30, 4}
assert short_form == long_form

// Arrays still use `Point{...}` for each element.
// The short part is omitting field names, not the struct type name.
points := [Point{10, 20}, Point{20, 30}, Point{40, 50}]
println(points) // [Point{x: 10, y: 20}, Point{x: 20, y: 30}, Point{x: 40,y: 50}]
```

When the expected type is already known, V can also omit the struct name entirely
when returning a struct literal or passing one as a function argument. That is a
separate shorthand from the positional `Point{10, 20}` syntax above.

### Struct update syntax

V makes it easy to return a modified version of an object:

```v
struct User {
	name          string
	age           int
	is_registered bool
}

fn register(u User) User {
	return User{
		...u
		is_registered: true
	}
}

mut user := User{
	name: 'abc'
	age:  23
}
user = register(user)
println(user)
```

A struct update can also spread a different struct type when the source supplies compatible
fields for every target field that is not explicitly initialized. An embedded struct can be
supplied by explicitly initializing all of its members through their promoted field names:

```v
struct Position {
	x int
	y int
}

struct ButtonConfig {
	width int
}

struct Button {
	Position
	width int
}

config := ButtonConfig{
	width: 80
}
button := Button{
	...config
	x: 10
	y: 20
}
assert button.width == 80
assert button.Position.x == 10
assert button.Position.y == 20
```

Here `config` supplies `width`, while `x` and `y` fully initialize `Position`. If either member
is omitted, the source must instead supply a compatible `Position` field. Declared defaults do
not count as explicit initializers for this requirement. The same rule applies to nested embeds.

Only the embedded field that a promoted name refers to counts as supplied. A direct field
shadows an embedded field of the same name, and a name owned by an earlier embedding cannot also
initialize a later embedding. Use an explicit embedded-struct initializer for shadowed members.

### Trailing struct literal arguments

V doesn't have default function arguments or named arguments, for that trailing struct
literal syntax can be used instead:

```v
@[params]
struct ButtonConfig {
	text        string
	is_disabled bool
	width       int = 70
	height      int = 20
}

struct Button {
	text   string
	width  int
	height int
}

fn new_button(c ButtonConfig) &Button {
	return &Button{
		width:  c.width
		height: c.height
		text:   c.text
	}
}

button := new_button(text: 'Click me', width: 100)
// the height is unset, so it's the default value
assert button.height == 20
```

As you can see, both the struct name and braces can be omitted, instead of:

```v oksyntax nofmt
new_button(ButtonConfig{text:'Click me', width:100})
```

This only works for functions that take a struct for the last argument.

> [!NOTE]
> Note the `[params]` tag is used to tell V, that the trailing struct parameter
> can be omitted *entirely*, so that you can write `button := new_button()`.
> A struct with `@[required]` fields still needs those fields. You can supply them
> by name after skipping optional parameters, as in `configure(value: 1)` for
> `fn configure(opt ?int, config Config)`.
> Without the `[params]` tag, you have to specify *at least* one of the field names, even if it
> has its default value, otherwise the compiler will produce this error message,
> when you call the function with no parameters:
> `error: expected 1 arguments, but got 0`.

### Access modifiers

Struct fields are private and immutable by default (making structs immutable as well).
Their access modifiers can be changed with
`pub` and `mut`. In total, there are 5 possible options:

```v
struct Foo {
	a int // private immutable (default)
mut:
	b int // private mutable
	c int // (you can list multiple fields with the same access modifier)
pub:
	d int // public immutable (readonly)
pub mut:
	e int // public, but mutable only in parent module
__global:
	// (not recommended to use, that's why the 'global' keyword starts with __)
	f int // public and mutable both inside and outside parent module
}
```

Access modifiers can also be written before individual fields to preserve their declaration order:

```v
struct Record {
	a         int
	mut     b int
	pub     c int
	pub mut d int
}
```

An inline `pub`, `mut`, or `pub mut` applies only to that field (or comma-separated field group).
It overrides the current section for that declaration; following fields still use the section's
modifiers. Without a section, following fields remain private and immutable.
`v fmt` preserves inline modifiers and aligns their field types.

Private fields are available only inside the same [module](#modules), any attempt
to directly access them from another module will cause an error during compilation.
Public immutable fields are readonly everywhere.
A public function can return a value of a private struct type. The caller can read its public
fields without naming the private type; its private fields remain inaccessible.

### Anonymous structs

V supports anonymous structs: structs that don't have to be declared separately
with a struct name.

```v
struct Book {
	author struct {
		name string
		age  int
	}

	title string
}

book := Book{
	author: struct {
		name: 'Samantha Black'
		age:  24
	}
}
assert book.author.name == 'Samantha Black'
assert book.author.age == 24
```

### Static type methods

V now supports static type methods like `User.new()`. These are defined on a struct via
`fn [Type name].[function name]` and allow to organize all functions related to a struct:

```v oksyntax
struct User {}

fn User.new() User {
	return User{}
}

user := User.new()
```

This is an alternative to factory functions like `fn new_user() User {}` and should be used
instead.

Static type methods can also be used as function values by omitting the call parentheses,
such as `make_user := User.new`. A field selector rooted in a local variable, constant, or
global reads that value's field; it does not name a static type method.

A static type method and an instance method can share a name. `User.draw(...)` calls the
static method, while `user.draw(...)` calls the instance method. Each method has its own
visibility: a `pub fn User.draw(...)` is accessible from other modules as
`module_name.User.draw(...)`, even when the instance method `draw` is private.

Instance methods can also be used as unbound function values, such as `f := User.register`.
The receiver becomes the first parameter, so a mutable receiver is passed as `f(mut user)`.
Inside a method reflection loop, `T.$method` likewise creates an unbound function value.
Unbound and reflected method values follow the same method privacy and `mut` argument rules.
A reflected method bound to an instance, such as `f := app.$method`, can be stored in an array
like other function values.

> [!NOTE]
> Note, that these are not constructors, but simple functions. V doesn't have constructors or
> classes.

### Type constants

A constant can belong to a type, like a static type method does. Declare it at the module level
as `const [Type name].[constant name]`, and read it through the type:

```v
struct User {
	age int
}

pub const User.max_age = 150
const User.retired_age = User.max_age - 85

fn (u User) is_valid() bool {
	return u.age <= User.max_age
}

println(User.max_age) // 150
println(User.retired_age) // 65
println(User{ age: 200 }.is_valid()) // false
```

It is an ordinary [constant](#constants) in every other way: it is private to its module unless
it is declared with `pub`, it can be used as the length of a fixed array, and it is not part of
the values of the type. Another module reads it as `module_name.User.max_age`. An alias of the
type has the constants of the type too.

Any type declared in the module can have constants: structs, enums, sum types, interfaces, and
aliases. Types of other modules can not.

In a generic function, `T.name` is the constant of the concrete type. Each type can have its own
value, and a type without that constant is a compile-time error:

```v
struct Small {}

struct Big {}

const Small.capacity = 4
const Big.capacity = 1024

fn capacity_of[T]() int {
	return T.capacity
}

println(capacity_of[Small]()) // 4
println(capacity_of[Big]()) // 1024
```

```v failcompile
struct User {}

fn User.new() User {
	return User{}
}

const User.new = 1 // error: `User.new` is already a static method
```

The name of a type constant can not be the name of a method, a static type method, or an enum
value of the same type. The names of the compile-time metadata of types, such as `name`, `idx`,
and `typ`, are reserved.

### `[noinit]` structs

V supports `[noinit]` structs, which are structs that cannot be initialised outside the module
they are defined in. They are either meant to be used internally or they can be used externally
through _factory functions_.

The restriction applies to empty literals and literals with explicit fields, including aliases
and concrete generic instances of the struct.

For an example, consider the following source in a directory `sample`:

```v oksyntax
module sample

@[noinit]
pub struct Information {
pub:
	data string
}

pub fn new_information(data string) !Information {
	if data.len == 0 || data.len > 100 {
		return error('data must be between 1 and 100 characters')
	}
	return Information{
		data: data
	}
}
```

Note that `new_information` is a _factory_ function. Now when we want to use this struct
outside the module:

```v okfmt
import sample

fn main() {
	// This doesn't work when the [noinit] attribute is present:
	// info := sample.Information{
	// 	data: 'Sample information.'
	// }

	// Use this instead:
	info := sample.new_information('Sample information.')!

	println(info)
}
```

### Methods

```v
struct User {
	age int
}

fn (u User) can_register() bool {
	return u.age > 16
}

user := User{
	age: 10
}
println(user.can_register()) // "false"
user2 := User{
	age: 20
}
println(user2.can_register()) // "true"
```

V doesn't have classes, but you can define methods on types.
A method is a function with a special receiver argument.
The receiver appears in its own argument list between the `fn` keyword and the method name.
Methods must be in the same module as the receiver type.
This also applies to receivers with any number of pointer levels
and to types imported under another name.
To add methods for an imported type, declare a local type alias and use it as the receiver.
For a generic receiver such as `other.Box[T]`, the alias must also declare its type parameters:
`type LocalBox[T] = other.Box[T]`. Use `LocalBox[T]` as the receiver and repeat `T` in the method's
generic parameter list.

In this example, the `can_register` method has a receiver of type `User` named `u`.
The convention is not to use receiver names like `self` or `this`,
but a short, preferably one letter long, name.

### Embedded structs

Promoted fields from different nested embeds can be initialized together. Their shared parent
is initialized once, retaining the explicitly supplied fields and defaults for omitted fields.

V supports embedded structs.

```v
struct Size {
mut:
	width  int
	height int
}

fn (s &Size) area() int {
	return s.width * s.height
}

struct Button {
	Size
	title string
}
```

With embedding, the struct `Button` will automatically get all the fields and methods from
the struct `Size`, which allows you to do:

```v oksyntax
mut button := Button{
	title:  'Click me'
	height: 2
}

button.width = 3
assert button.area() == 6
assert button.Size.area() == 6
print(button)
```

output :

```
Button{
    Size: Size{
        width: 3
        height: 2
    }
    title: 'Click me'
}
```

Unlike inheritance, you cannot type cast between structs and embedded structs
(the embedding struct can also have its own fields, and it can also embed multiple structs).

If you need to access embedded structs directly, use an explicit reference like `button.Size`.

Optional fields keep their optional type when accessed through multiple embedded structs.
You can unwrap them with an `if` guard, including after an earlier check against `none`.

Omitted embedded structs retain their declared field defaults, including interface values.

Conceptually, embedded structs are similar to [mixin](https://en.wikipedia.org/wiki/Mixin)s
in OOP, *NOT* base classes.

You can also initialize an embedded struct:

```v oksyntax
mut button := Button{
	Size: Size{
		width:  3
		height: 2
	}
}
```

or assign values:

```v oksyntax
button.Size = Size{
	width:  4
	height: 5
}
```

If multiple embedded structs have methods or fields with the same name, or if methods or fields
with the same name are defined in the struct, you can call methods or assign to variables in
the embedded struct like `button.Size.area()`.
When you do not specify the embedded struct name, the method of the outermost struct will be
targeted.

## Unions

A union is a special type of struct that allows storing different data types in the same memory
location. You can define a union with many members, but only one member may contain a valid value
at any time, depending on the data types of the members. Unions provide an efficient way of using
the same memory location for multiple purposes.

All the members of a union share the same memory location. This means that modifying one member
automatically modifies all the rest. The largest union member defines the size of the union.
When constructing a union that contains interface storage, V clears the entire storage before
initializing the selected member. This also applies to interfaces inside nested union members.
An inactive interface member with no valid type tag formats as `unknown interface value`.
Accessing an inactive member still requires `unsafe` and does not create a valid interface value.

Anonymous unions can be declared as fields and initialized with `union { ... }`,
using the field's declared union type. Initialize at most one member, just as with named unions:

```v
struct Packet {
	data union {
		number u64
		text   string
	}
}

packet := Packet{
	data: union { text: 'hello' }
}
assert unsafe { packet.data.text } == 'hello'
```

Anonymous union values format as `union { ... }`, without an internal generated type name.

An anonymous literal cannot yet initialize a C anonymous aggregate declared in a header.
Anonymous C structs have the same limitation.

### Why use unions?

One reason, as stated above, is to use less memory for storing things.  Since the size of a union
is the size of the largest field in it, and the size of a struct is the size of all the fields in
the struct added together, a union is definitely better for lower memory usage.  As long as you
only need one of the fields to be valid at any time, the union wins.

Another reason is to allow easier access to parts of a field.  For example, without using a union,
if you want to look at each of the bytes of a 32-bit integer separately, you'll need bitwise
`RIGHT-SHIFT`s and `AND` operations.  With a union, you can access the individual bytes directly.
```v
union ThirtyTwo {
	a u32
	b [4]u8
}
```
Since `ThirtyTwo.a` and `ThirtyTwo.b` share the same memory locations, you can directly access
each byte of `a` by referencing `b[byte_offset]`.

### Embedding

Unions also support embedding, the same as structs.

```v
struct Rgba32_Component {
	r u8
	g u8
	b u8
	a u8
}

union Rgba32 {
	Rgba32_Component
	value u32
}

clr1 := Rgba32{
	value: 0x008811FF
}

clr2 := Rgba32{
	Rgba32_Component: Rgba32_Component{
		a: 128
	}
}

sz := sizeof(Rgba32)
unsafe {
	println('Size: ${sz}B,clr1.b: ${clr1.b},clr2.b: ${clr2.b}')
}
```

Output: `Size: 4B, clr1.b: 136, clr2.b: 0`

Union member access must be performed in an `unsafe` block.

> [!NOTE]
> Embedded struct arguments are not necessarily stored in the order listed.

## Functions 2

### Immutable function args by default

In V function arguments are immutable by default, and mutable args have to be
marked on call.

Since there are also no globals, that means that the return values of the functions,
are a function of their arguments only, and their evaluation has no side effects
(unless the function uses I/O).

Function arguments are immutable by default, even when [references](#references) are passed.
An array returned from an immutable argument remains immutable, including when returned through
a local function value, a narrowed `if` or `match` branch, or after an exiting `if` guard.
Use `.clone()` for a mutable copy.

A cloned map has separate entry storage. After replacing a copied struct's map field with
a clone, replacing entries leaves the original map unchanged. The compiler may reject such
writes if a reference to the containing struct could rebind the field, including references
taken before the clone. A callback that may rebind a map also prevents subsequent entry writes
from being treated as independent of the original; a callback that shadows the enclosing
function's name still counts as a callback.

A pointer returned through a callback can still refer to an immutable argument, even if the
callback returns `voidptr`. Converting that result to a typed reference does not make the
underlying object mutable. Different pointee types do not prove separate storage: a `voidptr`
can erase the type of an existing reference. For an opaque container lookup that guarantees
separate mutable component storage, place the conversion in `unsafe { ... }`. The caller must
ensure the returned pointer does not provide mutable access to an immutable argument.

When a readable function returns a stored pointer to separate storage, or newly allocated storage
that contains no references or other shared storage from its arguments, the returned reference does
not borrow the containing object or the function's other arguments. A new outer object can still
borrow an argument through a reference-bearing field, such as `&Box{item: item}`.

A scalar passed by value to a callback is independent of the caller's storage. If a callback
parameter is a reference, an implicitly referenced scalar remains borrowed from its immutable
argument; the scalar's expression type alone does not establish a by-value copy.
Scalar fields supplied with collapsed struct argument syntax and scalar elements decomposed
into by-value parameters are copied too. Pointer fields and elements can still share storage.

> [!NOTE]
> However, V is not a purely functional language.

There is a compiler flag to enable global variables (`-enable-globals`), but this is
intended for low-level applications like kernels and drivers.

### Mutable arguments

It is possible to modify function arguments by declaring them with the keyword `mut`:

A method with a `mut` receiver requires a mutable value receiver even when it only
changes private fields in another module. An immutable value parameter cannot call
such a method: mutations would affect its copy and be lost when the function returns.
Declare the parameter or receiver with `mut` when its changes must reach the caller.

An explicit `mut param &T` takes mutable pointer storage. Passing `mut &value`
creates temporary pointer storage for that call, including when `value` is a
`mut value T` parameter. Changes to fields reach `value`; rebinding the temporary
pointer does not rebind the caller's value.

```v
struct User {
	name string
mut:
	is_registered bool
}

fn (mut u User) register() {
	u.is_registered = true
}

mut user := User{}
println(user.is_registered) // "false"
user.register()
println(user.is_registered) // "true"
```

In this example, the receiver (which is just the first argument) is explicitly marked as mutable,
so `register()` can change the user object. The same works with non-receiver arguments:

```v
fn multiply_by_2(mut arr []int) {
	for i in 0 .. arr.len {
		arr[i] *= 2
	}
}

mut nums := [1, 2, 3]
multiply_by_2(mut nums)
println(nums)
// "[2, 4, 6]"
```

Note that you have to add `mut` before `nums` when calling this function. This makes
it clear that the function being called will modify the value.

A comptime `app.$method(...)` call also requires `mut` when passing a pointer variable
to an explicit `mut param &T` parameter.

A mutable struct parameter refers to the caller's struct. Casting it to an integer
produces that struct's address.

It is preferable to return values instead of modifying arguments,
e.g. `user = register(user)` (or `user.register()`) instead of `register(mut user)`.
Modifying arguments should only be done in performance-critical parts of your application
to reduce allocations and copying.

A parameter declared directly as `mut value string` or `mut value int` is rejected.
A generic `mut value T` parameter can specialize to `string` or `int` and update
the caller's variable.

```v
fn replace[T](mut value T, next T) {
	value = next
}

fn main() {
	mut value := 'original'
	replace(mut value, 'updated')
	assert value == 'updated'
}
```

### Variable number of arguments
V supports functions that receive an arbitrary, variable amounts of arguments, denoted with the
`...` prefix.
Below, `a ...int` refers to an arbitrary amount of parameters that will be collected
into an array named `a`.

Methods on generic structs can also accept these arguments. The receiver type determines
the specialization, and the arguments are collected into the parameter array.
The element type keeps its declaring module when the method is called from another module.

```v
fn sum(a ...int) int {
	mut total := 0
	for x in a {
		total += x
	}
	return total
}

println(sum()) // 0
println(sum(1)) // 1
println(sum(2, 3)) // 5
// using array decomposition
a := [2, 3, 4]
println(sum(...a)) // <-- using prefix ... here. output: 9
b := [5, 6, 7]
println(sum(...b)) // output: 18
```

### Anonymous & higher order functions

Calling a function parameter or local function variable uses that binding, even when
another module defines a function constant with the same name.

```v
fn sqr(n int) int {
	return n * n
}

fn cube(n int) int {
	return n * n * n
}

fn run(value int, op fn (int) int) int {
	return op(value)
}

fn main() {
	// Functions can be passed to other functions
	println(run(5, sqr)) // "25"
	// Anonymous functions can be declared inside other functions:
	double_fn := fn (n int) int {
		return n + n
	}
	println(run(5, double_fn)) // "10"
	// Functions can be passed around without assigning them to variables:
	res := run(5, fn (n int) int {
		return n + n
	})
	println(res) // "10"
	// You can even have an array/map of functions:
	fns := [sqr, cube]
	println(fns[0](10)) // "100"
	fns_map := {
		'sqr':  sqr
		'cube': cube
	}
	// Reading a function from a map needs an `or {}` block for a missing key:
	cube_fn := fns_map['cube'] or { panic('missing function') }
	println(cube_fn(2)) // "8"
}
```

### Lambda expressions

Lambda expressions in V are small anonymous functions, defined using
the `|variables| expression` syntax. V infers parameter types from the expected callback type,
for example in a call to a higher-order function or when initializing a function field.
A declaration like `f := |x| x + 1` gives V no type for `x`. Use an anonymous function
with explicit types instead, such as `f := fn (x int) int { return x + 1 }`.

An array method's lambda parameter has its own scope. Reusing an enclosing local's name in
`map`, `filter`, `any`, `all`, or `count` does not change that local's value or type.

Here are some examples:
```v
mut a := [1, 2, 3]
a.sort(|x, y| x > y) // sorts the array, defining the comparator with a lambda expression
println(a.map(|x| x * 10)) // prints [30, 20, 10]
```

```v
// Lambda function can be used as callback
fn f(cb fn (a int) int) int {
	return cb(10)
}

println(f(|x| x + 4)) // prints 14
```

Function values passed to generic methods are checked by their parameter and return types.
Parameter names and whitespace do not affect function type compatibility.

Arguments to callbacks in generic functions must match the specialized parameter types.
For example, `array.pointers()` returns `[]voidptr`, including for an array of `T` values.
Call it inside an `unsafe` block, convert an element to `&T`, and dereference it before passing
the value to a `fn (T) bool` callback. An `unsafe` block does not change a raw pointer's type.

### Closures

An instance method can be used as an unbound function value through its type, such as
`App.method`. Its first parameter is the receiver, including the receiver's `&` or `mut`
modifier. This form captures no receiver and creates no closure. The same applies to
`T.$method` inside a compile-time loop over `T.methods`.

Callbacks in specialized generic functions retain the functions they call, including imported
functions referenced only from the callback body.

V supports closures too.
This means that anonymous functions can inherit variables from the scope they were created in.
List each inherited variable exactly once in the capture list, even when using `mut`.

Each anonymous function has its own local scope. Locals, including `for` iteration variables,
may reuse names of enclosing variables that are not captured.

```v oksyntax
my_int := 1
my_closure := fn [my_int] () {
	println(my_int)
}
my_closure() // prints 1
```

Inherited variables are copied when the anonymous function is created.
This means that if the original variable is modified after the creation of the function,
the modification won't be reflected in the function.

```v oksyntax
mut i := 1
func := fn [i] () int {
	return i
}
println(func() == 1) // true
i = 123
println(func() == 1) // still true
```

However, the captured copy can be modified inside the anonymous function.
`mut` only makes the closure's copy mutable; it does not capture the original
variable by reference. The change won't be reflected outside, but will be in
later function calls.

This also applies to captured arrays, maps, and structs. For example,
`fn [mut files]` inside `os.walk(...)` will modify the closure's `files` copy,
not the outer `files` variable.

```v oksyntax
fn new_counter() fn () int {
	mut i := 0
	return fn [mut i] () int {
		i++
		return i
	}
}

c := new_counter()
println(c()) // 1
println(c()) // 2
println(c()) // 3
```

On wasm32, the C backend reserves 256 trampoline slots per closure signature by default.
Use `-d closure_pool_size=512` to raise that limit to 512. Releasing a closure makes its
slot available again. Creating a closure when all its slots are in use causes a panic.

A callback's captured values remain available while the callback is stored in a
struct field, including when that field is assigned through a pointer to the struct.

If you need the value to be modified outside the function, use a reference.
Capturing a `mut` parameter preserves its reference to the caller's value, including when the
closure passes it to a spawned function.

```v oksyntax
mut i := 0
mut ref := &i
print_counter := fn [ref] () {
	println(*ref)
}

print_counter() // 0
i = 10
print_counter() // 10
```

For callbacks like `os.walk`, use `os.walk_with_context` when the callback
needs to update caller-owned state:

```v oksyntax
import os

mut files := []string{}
os.walk_with_context('.', &files, fn (mut files []string, file string) {
	files << file
})
println(files.len > 0)
```

### Parameter evaluation order

The evaluation order of the parameters of function calls is *NOT* guaranteed.
Take for example the following program:

```v
fn f(a1 int, a2 int, a3 int) {
	dump(a1 + a2 + a3)
}

fn main() {
	f(dump(100), dump(200), dump(300))
}
```

V currently does not guarantee that it will print 100, 200, 300 in that order.
The only guarantee is that 600 (from the body of `f`) will be printed after all of them.

This *may* change in V 1.0 .

## References

An unsafe cast such as `&[]u8(bytes)` takes the address of an addressable dynamic
array's header, including when the array is declared through a type alias. Appending
to that array updates the header seen through the reference. If the operand produces
a temporary array value, such as an `if` or `match` expression, the cast allocates a
separate header that can outlive the cast.

Pointers to concrete values can be passed to optional interface parameters when their types
implement the interface. The option contains an interface value referring to the original object.
Additional pointer layers, such as `&&Record`, must be dereferenced before passing the object.
Pointers to interface values, such as `&Named`, must also be dereferenced first.
Parentheses around a concrete value or pointer also work when assigning or returning an optional
or result interface; the conversion is applied once.

Returning a stored pointer field returns that pointer value. It does not borrow the storage of
the containing struct, unlike taking the address of one of its fields.

With the C backend's default memory management, a local struct whose implicit
reference can escape through a returned call stays alive after its function returns.

For a field declared as `letter ?rune`, `field := &token.letter` takes the address of the
whole option. The pointer has type `&?rune` and remains valid when the field holds `none`.
Use `if letter := *field { ... }` to read the payload. A guard on `field` itself is invalid
because the pointer is always present. Writing through `*field` requires `unsafe`.

A parameter of type `&?rune` requires storage for the whole option. The expression
`&token.letter?` addresses the unwrapped rune and has type `&rune`.
Take the address before a check such as `if token.letter != none` narrows the field to a rune.
The usual restrictions on references to array elements and map values also apply to their fields.

```v
struct Foo {}

fn (foo Foo) bar_method() {
	// ...
}

fn bar_function(foo Foo) {
	// ...
}
```

If a function argument is immutable (like `foo` in the examples above)
V can pass it either by value or by reference. The compiler will decide,
and the developer doesn't need to think about it.

You no longer need to remember whether you should pass the struct by value
or by reference.

You can ensure that the struct is always passed by reference by
adding `&`:

```v
struct Foo {
	abc int
}

fn (foo &Foo) bar() {
	println(foo.abc)
}
```

`foo` is still immutable and can't be changed. For that,
`(mut foo Foo)` must be used.

When a returned call borrows a constant struct through an implicit reference
parameter of the same pointer type, it uses the constant's address. This is
the same storage as when the caller uses an explicit `&`.

When immutable reference parameters to structs are compared with `==` or `!=`,
V compares their addresses, not their fields. Dereference the parameters explicitly
to compare their values instead:

```v
struct Point {
	x int
}

fn same_reference(a &Point, b &Point) bool {
	return a == b
}

fn same_value(a &Point, b &Point) bool {
	return *a == *b
}

a := Point{
	x: 1
}
b := Point{
	x: 1
}
assert !same_reference(a, b)
assert same_reference(a, a)
assert same_value(a, b)
```

This address-comparison rule also applies when reference parameters are captured by
a closure or their reference types are written through aliases. A user-defined `==`
operator takes precedence over the default address or value comparison.

In general, V's references are similar to Go pointers and C++ references.
For example, a generic tree structure definition would look like this:

```v
struct Node[T] {
	val   T
	left  &Node[T]
	right &Node[T]
}
```

To dereference a reference, use the `*` operator, just like in C.

## Constants

A constant can be qualified with its module name inside that module, including in module tests.

A fixed array constant can be initialized by a function call; the call runs during initialization.
Fixed array constants can contain dynamic arrays, including other constants and array literals.
Their elements are initialized at startup after any constants they depend on.
Sum type constants with aggregate variants are initialized at startup, including when compiling
with GCC.
Their resolved sum type remains the same when an import alias shares its module prefix.

```v
const pi = 3.14
const world = '世界'

println(pi)
println(world)
```

Constants are declared with `const`. They can only be defined
at the module level (outside of functions).
Global variables can infer their types from constants, including constants initialized by functions.
Global pointers to fixed-array literals are initialized at startup, including nested elements
computed by function calls.

Constant values can never be changed. Returning a map constant by value copies its entries
into a separate map. You can also declare a single constant separately:

```v
const e = 2.71828
```

A constant initializer may call a function with the same name, such as `const answer = answer()`.
Reading the constant itself in its initializer is still a cycle.
Dependencies in initializer expressions and helper calls are resolved in the initializer's module
and source file. This context is preserved when initialization waits for another constant.

V constants are more flexible than in most languages. You can assign more complex values:

```v
struct Color {
	r int
	g int
	b int
}

fn rgb(r int, g int, b int) Color {
	return Color{
		r: r
		g: g
		b: b
	}
}

const numbers = [1, 2, 3]
const red = Color{
	r: 255
	g: 0
	b: 0
}
// evaluate function call at compile time*
const blue = rgb(0, 0, 255)

println(numbers)
println(red)
println(blue)
```

\* WIP - for now function calls are evaluated at program start-up

Global variables are not normally allowed, so this can be really useful.

A constant can also belong to a type, as in `const User.max_age = 150`. See
[Type constants](#type-constants).

**Modules**

Constants can be made public with `pub const`:

```v oksyntax
module mymodule

pub const golden_ratio = 1.61803

fn calc() {
	println(golden_ratio)
}
```

The `pub` keyword is only allowed before the `const` keyword and cannot be used inside
a `const ( )` block.

Constants can be referenced without a module prefix from within the module where they are
defined. To access a public constant from another module, prefix it with the module name.

### Required module prefix

When naming constants, `snake_case` must be used. Outside the module where a constant is
defined, its full path must be specified. For example, use `math.pi` to access the public
`pi` constant from another module. Inside the `math` module, the unqualified name `pi` can
be used.

<!--
Many people prefer all caps consts: `TOP_CITIES`. This wouldn't work
well in V, because consts are a lot more powerful than in other languages.
They can represent complex structures, and this is used quite often since there
are no globals:

```v oksyntax
println('Top cities: ${top_cities.filter(.usa)}')
```
-->

## Builtin functions

Some functions are builtin like `println`. Here is the complete list:

```v ignore
fn print(s string) // prints anything on stdout
fn println(s string) // prints anything and a newline on stdout

fn eprint(s string) // same as print(), but uses stderr
fn eprintln(s string) // same as println(), but uses stderr

fn exit(code int) // terminates the program with a custom error code
fn panic(s string) // prints a message and backtraces on stderr, and terminates the program with error code 1
fn recover() ?string // stops a panic from a `defer` block, see [Recovering from panics](#recovering-from-panics)
fn print_backtrace() // prints backtraces on stderr
```

> [!NOTE]
> Although the `print` functions take a string, V accepts other printable types too.
> See below for details.

There is also a special built-in function called [`dump`](#dumping-expressions-at-runtime).

### println

`println` is a simple yet powerful builtin function, that can print anything:
strings, numbers, arrays, maps, structs.

```v
struct User {
	name string
	age  int
}

println(1) // "1"
println('hi') // "hi"
println([1, 2, 3]) // "[1, 2, 3]"
println(User{ name: 'Bob', age: 20 }) // "User{name:'Bob', age:20}"
```

See also [String interpolation](#string-interpolation).

<a id='custom-print-of-types'></a>

### Printing custom types

Automatic string conversion also works for values whose local name was used for a reference in
an earlier scope.

Recursive sum types print nested values, including repeated types and shared payloads.
An actual circular reference is shown as `<circular>`.

If you want to define a custom print value for your type, simply define a
`str() string` method:

```v
struct Color {
	r int
	g int
	b int
}

pub fn (c Color) str() string {
	return '{${c.r}, ${c.g}, ${c.b}}'
}

red := Color{
	r: 255
	g: 0
	b: 0
}
println(red)
```

**Note:** Calling `.str()` on an unchanged receiver, or an unchanged alias of it,
inside a custom `str()` method is not allowed because it causes infinite recursion.
Use string interpolation of the individual fields instead, or for type aliases,
cast to the underlying type first:

```v failcompile
struct Color {
	r int
	g int
	b int
}

fn (c Color) str() string {
	return c.str() // error: cannot call `str()` method recursively
}
```

### Dumping expressions at runtime

You can dump/trace the value of any V expression using `dump(expr)`.
The expression and closing parenthesis can be on separate lines.
For example, save this code sample as `factorial.v`, then run it with
`v run factorial.v`:

```v
fn factorial(n u32) u32 {
	if dump(n <= 1) {
		return dump(1)
	}
	return dump(n * factorial(n - 1))
}

fn main() {
	println(factorial(5))
}
```

You will get:

```
[factorial.v:2] n <= 1: false
[factorial.v:2] n <= 1: false
[factorial.v:2] n <= 1: false
[factorial.v:2] n <= 1: false
[factorial.v:2] n <= 1: true
[factorial.v:3] 1: 1
[factorial.v:5] n * factorial(n - 1): 2
[factorial.v:5] n * factorial(n - 1): 6
[factorial.v:5] n * factorial(n - 1): 24
[factorial.v:5] n * factorial(n - 1): 120
120
```

Note that `dump(expr)` will trace both the source location,
the expression itself, and the expression value.

## Modules

Every file in the root of a folder is part of the same module.
Simple programs don't need to specify module name, in which case it defaults to 'main'.
This also applies to scripts with top-level statements that import other modules.

See [symbol visibility](#symbol-visibility), [Access modifiers](#access-modifiers).

### Create modules

V is a very modular language. Creating reusable modules is encouraged and is
quite easy to do.
To create a new module, create a directory with your module's name containing
.v files with code:

```shell
cd ~/code/modules
mkdir mymodule
vim mymodule/myfile.v
```

```v failcompile
// myfile.v
module mymodule

// To export a function we have to use `pub`
pub fn say_hi() {
	println('hello from mymodule!')
}
```
All items inside a module can be used between the files of a module regardless of whether or
not they are prefaced with the `pub` keyword.
```v failcompile
// myfile2.v
module mymodule

pub fn say_hi_and_bye() {
	say_hi() // from myfile.v
	println('goodbye from mymodule')
}
```

You can now use `mymodule` in your code:

```v failcompile
import mymodule

fn main() {
	mymodule.say_hi()
	mymodule.say_hi_and_bye()
}
```

* Module names should be short, under 10 characters.
* Module names must use `snake_case`.
* Circular imports are not allowed.
* You can have as many .v files in a module as you want.
* You can create modules anywhere under a valid V module lookup root.
* All modules are compiled statically into a single executable.

Reserved keywords can be module names without escaping. For example, `type/type.v` can declare
`module type`; another file can use `import type` and call `type.value()`. Keywords also work in
longer import paths, such as `import type.bar`. If a keyword cannot be used as an expression
qualifier, give the import an alias with `as`.
Module path segments must not start with `@`.

In normal projects, the nearest `v.mod` file is that lookup root.
Besides package metadata, `v.mod` also acts as a relative module anchor:
V prepends the folder containing `v.mod` to the module lookup path, so
files beside or below it can import sibling modules under the same tree.

A checkout can be inside another checkout of the same project, like a git worktree.
When both have the module that a file imports through the name of the project, such as
`import mylib.greet`, the inner checkout uses its own.

When two modules each have a child directory named `leaf`, a bare `import leaf`
in either parent can resolve to its own child. A `leaf` module at the project
root takes precedence. You can also import a particular child by its qualified
path, such as `import west.leaf`.

To keep module lookup inside a project, place an empty `.v.mod.stop` file in
its root. When V walks upward from a source file, it searches that directory
but not its parents. The marker also prevents V from selecting a `v.mod` above
it as the project's root. An explicit `-path` can still name modules outside
the boundary. `v doc` follows the same boundary when resolving a module name.

A `.git`, `.hg`, or `.svn` entry also prevents V from selecting a parent
directory's `v.mod`. These repository markers do not stop the upward module
search, so projects can still import a module checked out beside them.

For example, this layout works:

```text
myapp/
├── v.mod
├── main.v
└── myapp/common/structs.v
```

`main.v` can use `import myapp.common`, and `structs.v` should still
declare `module common`.

A module's import path is its path under that lookup root, so the directory
holding a module has to sit at the root itself. There is no virtual `modules/`
directory anymore: `modules/mymod` is not searched, the same way the virtual
`src/` source root is no longer searched. Move such a directory up beside the
`v.mod` it belongs to, which leaves every `import` unchanged:

```text
myapp/
├── v.mod
├── main.v
└── mymod/            # was myapp/modules/mymod
```

V reports the move for you when an import would otherwise have resolved there.

### Module aliases

When a module moves, an `alias.v` file can keep its old import path working without copying its
implementation. The alias module contains only a module declaration with an `alias` attribute:

```v ignore
@[alias: '@VMODROOT/new_name']
module old_name
```

The attribute value is the path to the canonical module. Relative paths are resolved from the
alias directory. `@VMODROOT` is resolved from the `v.mod` that contains `alias.v`. An alias also
applies to submodules: if `old_name` aliases `new_name`, importing `old_name.sub` resolves to
`new_name.sub`. The old and new import paths refer to the same module and use the same types.

### Special considerations for project folders

For the top level project folder (the one, compiled with `v .`), and *only*
that folder, you can have several .v files, that may be mentioning different modules
with `module main`, `module abc` etc

This is to ease the prototyping workflow in that folder:
- you can start developing some new project with a single .v file
- split functionality as necessary to different .v files in the same folder
- when that makes logical sense to be further organised, put them into their own directory module.

Note that in ordinary modules, all .v files must start with `module name_of_folder`.

### `init` functions

If you want a module to automatically call some setup/initialization code when it is imported,
you can define a module `init` function:

```v
fn init() {
	// your setup code here ...
}
```

The `init` function cannot be public - it will be called automatically by V, *just once*, no matter
how many times the module was imported in your program. This feature is particularly useful for
initializing a C library.

### `cleanup` functions

If you want a module to automatically call some cleanup/deinitialization code, when your program
ends, you can define a module `cleanup` function:

```v
fn cleanup() {
	// your deinitialisation code here ...
}
```

Just like the `init` function, the `cleanup` function for a module cannot be public - it will be
called automatically, when your program ends, once per module, even if the module was imported
transitively by other modules several times, in the reverse order of the init calls.

## Type Declarations

### Type aliases

To define a new type `NewType` as an alias for `ExistingType`,
do `type NewType = ExistingType`.<br/>
This is a special case of a [sum type](#sum-types) declaration.

Methods declared on a fixed-array alias keep that alias receiver, including methods whose names
match builtin array methods.

Inherited generic `mut` methods update the original alias value, including through a `mut`
parameter whose alias has the same name as its underlying type in another module.

Enum aliases stored in struct fields support `.str()` and interpolation using the enum's value name.
Aliases also inherit custom `.str()` methods, including after unwrapping an optional alias value.

A function can return the address of a local map as a pointer type or a pointer alias.
On the C backend, the map header remains valid after the function returns in either case.

Numeric aliases use ordinary conversions for initialization:

```v
type Decimal = f64

amount := Decimal(0.0)
```

### Enums

C enum constants can initialize V enum members through `C.name`, including lowercase C names.
Flag enum initializers specify bit positions and must be known to the V compiler at compile time;
Integer casts of known V enum values can supply these positions; C enum constants cannot.
A flag enum without a backing type is stored as a 32-bit `int`. Its member at bit 31 compares
equal to the same value held in a variable or parameter, or obtained through `$for` reflection;
`int(member)` gives a negative number for that member.

Methods on an ordinary enum keep their definitions even when another module declares a
flag enum with the same type name.

An enum is a group of constant integer values, each having its own name,
whose values start at 0 and increase by 1 for each name listed.
For example:
```v
enum Color as u8 {
	red   // the default start value is 0
	green // the value is automatically incremented to 1
	blue  // the final value is now 2
}

mut color := Color.red
// V knows that `color` is a `Color`. No need to use `color = Color.green` here.
color = .green
println(color) // "green"
match color {
	.red { println('the color was red') }
	.green { println('the color was green') }
	.blue { println('the color was blue') }
}

println(int(color)) // prints 1
```

The enum type can be any integer type, but can be omitted, if it is `int`: `enum Color {`.
An enum backed by `u64` can use unsigned constant expressions such as `u64(1) << 63`.
When a struct field expects an enum, its value can use the short `.field` form, including
inside parentheses in a collapsed struct call argument.

A `u32` value of a member without a declared type is converted to the 32-bit `int` that stores it:
`~u32(0)` gives -1, and it duplicates a member with the value -1.

An unqualified enum name or alias in a struct field's default resolves in the struct's module.
An importing module's same-named enum does not change that default, including in fixed arrays.

Enum match must be exhaustive or have an `else` branch.
This ensures that if a new enum field is added, it's handled everywhere in the code.

A public enum or sum type marked `@[non_exhaustive]` opts into an open
contract: external modules must include an `else` branch even when all
currently known variants are listed, so adding a variant is non-breaking
for fallback consumers. The defining module keeps exhaustive matching
without a fallback.

Enum fields can re-use reserved keywords:

The `@` escape is also accepted in qualified and shorthand member references, including
comparisons, assignments, struct defaults, `match` branches, and constant integer expressions.
These references also work with the eval backend, with shorthand on either side of a comparison.
Enum initializers can refer to earlier keyword members, for example `next = int(Kind.@struct) + 1`.
Exact declarations take precedence: if both `none` and `@none` are declared, they retain distinct
values and match coverage.

```v
enum Color {
	none
	red
	green
	blue
}

color := Color.none
println(color)
```

Integers may be assigned to enum fields.

```v
enum Grocery {
	apple
	orange = 5
	pear
}

g1 := int(Grocery.apple)
g2 := int(Grocery.orange)
g3 := int(Grocery.pear)
println('Grocery IDs: ${g1}, ${g2}, ${g3}')
```

Output: `Grocery IDs: 0, 5, 6`.

Compile-time `$if` blocks can also be used inside enum bodies to include fields conditionally.

```v nofmt
enum Feature {
	base
	$if beta ? {
		beta_extension
	}
}
```

Operations are not allowed on enum variables; they must be explicitly cast to `int`.
String conversion uses the member name when one exists. A plain enum value with no
matching member is formatted as a signed integer.

Enums can have methods, just like structs.

```v
enum Cycle {
	one
	two
	three
}

fn (c Cycle) next() Cycle {
	match c {
		.one {
			return .two
		}
		.two {
			return .three
		}
		.three {
			return .one
		}
	}
}

mut c := Cycle.one
for _ in 0 .. 10 {
	println(c)
	c = c.next()
}
```

Output:

```
one
two
three
one
two
three
one
two
three
one
```

Enums can be created from string or integer value and converted into string

`Enum.from(value)` returns a Result. It can be forwarded directly from a function returning
`!Enum`, preserving the enum value on success and the conversion error on failure.

```v
enum Cycle {
	one
	two = 2
	three
}

// Create enum from value
println(Cycle.from(10) or { Cycle.three })
println(Cycle.from('two')!)

// Convert an enum value to a string
println(Cycle.one.str())
```

Output:

```
three
two
one
```

### Function Types

You can use type aliases for naming specific function signatures - for
example:

```v
type Filter = fn (string) string
```

Function signatures can include fixed-size arrays, pointers to fixed-size arrays, and other
function types. Arrays of explicitly backed enums retain their element type in these signatures.
This also applies to optional and result callback return types.

This works like any other type - for example, a function can accept an
argument of a function type:

```v
type Filter = fn (string) string

fn filter(s string, f Filter) string {
	return f(s)
}
```

V has duck-typing, so functions don't need to declare compatibility with
a function type - they just have to be compatible:

```v
fn uppercase(s string) string {
	return s.to_upper()
}

// now `uppercase` can be used everywhere where Filter is expected
```

Compatible functions can also be explicitly cast to a function type:

```v oksyntax
my_filter := Filter(uppercase)
```

The cast here is purely informational - again, duck-typing means that the
resulting type is the same without an explicit cast:

```v oksyntax
my_filter := uppercase
```

You can pass the assigned function as an argument:

```v oksyntax
println(filter('Hello world', my_filter)) // prints `HELLO WORLD`
```

And you could of course have passed it directly as well, without using a
local variable:

```v oksyntax
println(filter('Hello world', uppercase))
```

And this works with anonymous functions as well:

```v oksyntax
println(filter('Hello world', fn (s string) string {
	return s.to_upper()
}))
```

You can see the complete
[example here](https://github.com/vlang/v/tree/master/examples/function_types.v).

### Interfaces

An array boxed in an interface retains aliases in its element type. If `type Number = int`,
a boxed `[]Number` satisfies `value is []Number` and the corresponding `match` branch.
This also applies to nested arrays and fixed-size arrays.

A mutable interface alias can use `mut value as OtherInterface` when its source is mutable.
A narrowed interface value can be cast for an immediate scalar getter that only reads fields.
Type tests joined by `||` do not narrow the value in the true branch; they do not require `mut`
unless a nested condition itself narrows the value.
A negative type guard whose body exits also narrows the value after the guard and requires `mut`.

Casting a pointer to an interface can be used directly as the receiver of a method returning
multiple values. Interface data fields retain their individual types during the conversion.

An explicit cast such as `pkg.Interface(value)` uses the interface from its declaring module,
even if another imported module defines a sum type with the same name.
Import aliases and selective imports retain this type identity.

```v
// interface-example.1
struct Dog {
	breed string
}

fn (d Dog) speak() string {
	return 'woof'
}

struct Cat {
	breed string
}

fn (c Cat) speak() string {
	return 'meow'
}

// unlike Go, but like TypeScript, V's interfaces can define both fields and methods.
interface Speaker {
	breed string
	speak() string
}

fn main() {
	dog := Dog{'Leonberger'}
	cat := Cat{'Siamese'}

	mut arr := []Speaker{}
	arr << dog
	arr << cat
	for item in arr {
		println('a ${item.breed} says: ${item.speak()}')
	}
}
```

#### Implement an interface

A type implements an interface by implementing its methods and fields.
An `@[unsafe]` implementation can only satisfy a method declared `@[unsafe]` in the interface.
The checker applies the same unsafe-call rules through that interface as it does to a direct
call to an `@[unsafe]` method. A safe implementation can satisfy either declaration.
Automatic formatting of an interface value skips an `@[unsafe]` concrete `str()` method.

The `free()` methods on `hash.Hash`, `log.Logger`, and `rand.PRNG` are declared
`@[unsafe]`. Call them inside an `unsafe` block once the value and any aliases
to its state are no longer in use.

Equivalent fixed array lengths in method signatures may use different constant expressions.
Callback userdata parameters may use `voidptr` or a concrete pointer type.
An interface field's default value may be a pointer to a type that implements the interface.
Fixed array fields are supported when converting a pointer to an interface with `I(value)`
or `&I(value)`. Mutable fields continue to refer to the concrete object's fields.

An interface can have a `mut:` section. Implementing types will need
to have a `mut` receiver, for methods declared in the `mut:` section
of an interface.

```v
// interface-example.2
module main

interface Foo {
	write(string) string
}

// => the method signature of a type, implementing interface Foo should be:
// `fn (s Type) write(a string) string`

interface Bar {
mut:
	write(string) string
}

// => the method signature of a type, implementing interface Bar should be:
// `fn (mut s Type) write(a string) string`

struct MyStruct {}

// MyStruct implements the interface Foo, but *not* interface Bar
fn (s MyStruct) write(a string) string {
	return a
}

fn main() {
	s1 := MyStruct{}
	fn1(s1)
	// fn2(s1) -> compile error, since MyStruct does not implement Bar
}

fn fn1(s Foo) {
	println(s.write('Foo'))
}

// fn fn2(s Bar) { // does not match
//      println(s.write('Foo'))
// }
```

There is an **optional** `implements` keyword for explicit declaration
of intent, which applies to `struct` declarations.

```v
struct PathError implements IError {
	Error
	path string
}

fn (err PathError) msg() string {
	return 'Failed to open path: ${err.path}'
}

fn try_open(path string) ! {
	return PathError{
		path: path
	}
}

fn main() {
	try_open('/tmp') or { panic(err) }
}
```

#### Casting an interface

We can test the underlying type of an interface using dynamic cast operators.
> [!NOTE]
> Dynamic cast converts variable `s` into a pointer inside the `if` statements in this example:

```v oksyntax
// interface-example.3 (continued from interface-example.1)
interface Something {}

fn announce(s Something) {
	if s is Dog {
		println('a ${s.breed} dog') // `s` is automatically cast to `Dog` (smart cast)
	} else if s is Cat {
		println('a cat speaks ${s.speak()}')
	} else {
		println('something else')
	}
}

fn main() {
	dog := Dog{'Leonberger'}
	cat := Cat{'Siamese'}
	announce(dog)
	announce(cat)
}
```

Smart casting an interface value to `T` also means the smart-casted variable has type `&T`
inside that branch. This matters when returning the value from a generic function:

```v oksyntax
fn get_component[T](entity Entity) !T {
	for component in entity.components {
		if component is T {
			return *component
		}
	}
	return error('Entity does not have component')
}
```

If you want to return the smart-casted pointer itself, use `!&T` as the return type instead.

After an optional interface passes a `!= none` check, an unsafe cast such as
`unsafe { &T(value) }` uses its unwrapped interface value.

Appending a smart-casted value to an array of its original interface type preserves the
complete interface value. Both `animals << animal` and `animals << Animal(animal)` retain
the underlying type and allow interface method calls on the appended element.

```v
// interface-example.4
interface IFoo {
	foo()
}

interface IBar {
	bar()
}

// implements only IFoo
struct SFoo {}

fn (sf SFoo) foo() {}

// implements both IFoo and IBar
struct SFooBar {}

fn (sfb SFooBar) foo() {}

fn (sfb SFooBar) bar() {
	dump('This implements IBar')
}

fn main() {
	mut arr := []IFoo{}
	arr << SFoo{}
	arr << SFooBar{}

	for a in arr {
		dump(a)
		// In order to execute instances that implements IBar.
		if a is IBar {
			a.bar()
		}
	}
}
```

A test against another interface checks the type of the stored value at run time. It compiles
even when no type implements both interfaces; it is then always `false`. Casting with
`a as IBar` panics when the stored value does not implement `IBar`.

For more information, see [Dynamic casts](#dynamic-casts).

#### Interface method definitions

Also unlike Go, an interface can have its own methods, similar to how
structs can have their methods. These 'interface methods' do not have
to be implemented, by structs which implement that interface.
They are just a convenient way to write `i.some_function()` instead of
`some_function(i)`, similar to how struct methods can be looked at, as
a convenience for writing `s.xyz()` instead of `xyz(s)`.

An immediate read-only interface method call on a smart-casted value can return
a scalar, including `char`, `rune`, `int`, `uint`, or an enum.

Receiver methods are also available through embedded interfaces. A mutable receiver method
updates the underlying concrete object's mutable fields, including when called through an
interface pointer or multiple levels of interface embedding.

> [!NOTE]
> This feature is NOT a "default implementation" like in C#.

For example, if a struct `cat` is wrapped in an interface `a`, that has
implemented a method with the same name `speak`, as a method implemented by
the struct, and you do `a.speak()`, *only* the interface method is called:

```v
interface Adoptable {}

fn (a Adoptable) speak() string {
	return 'adopt me!'
}

struct Cat {}

fn (c Cat) speak() string {
	return 'meow!'
}

struct Dog {}

fn main() {
	cat := Cat{}
	assert dump(cat.speak()) == 'meow!'

	a := Adoptable(cat)
	assert dump(a.speak()) == 'adopt me!' // call Adoptable's `speak`
	if a is Cat {
		// Inside this `if` however, V knows that `a` is not just any
		// kind of Adoptable, but actually a Cat, so it will use the
		// Cat `speak`, NOT the Adoptable `speak`:
		dump(a.speak()) // meow!
	}

	b := Adoptable(Dog{})
	assert dump(b.speak()) == 'adopt me!' // call Adoptable's `speak`
	// if b is Dog {
	// 	dump(b.speak()) // error: unknown method or field: Dog.speak
	// }
}
```

#### Embedded interface

Interfaces support embedding, just like structs. When embedded interfaces declare a method
with the same name, their signatures must match:

```v
pub interface Reader {
mut:
	read(mut buf []u8) ?int
}

pub interface Writer {
mut:
	write(buf []u8) ?int
}

// ReaderWriter embeds both Reader and Writer.
// The effect is the same as copy/pasting all of the
// Reader and all of the Writer methods/fields into
// ReaderWriter.
pub interface ReaderWriter {
	Reader
	Writer
}
```

An interface value smart cast to a struct refers to the concrete object stored in the interface.
It can be dereferenced to copy the struct or returned through a struct reference.
This applies to single-type `match` branches as well as `if` and `assert` smart casts.
For a value pattern such as `item is T`, a function returning that struct by value can copy the
smart-casted value directly, including through `?T` and `!T` returns and `if`/`match` expressions.
An explicit pointer pattern such as `item is &T` requires `*item` to copy the struct by value.

### Sum types

Mapping an array variant inside a `match` branch infers the result element type from the mapper.

Assignments to common struct fields also work through sum type array elements, including
compound assignments after filtering or smart casting other elements. An increment
or decrement of a common field updates the field in the active variant.

A sum type instance can hold a value of several different types. Use the `type`
keyword to declare a sum type:

```v
struct Moon {}

struct Mars {}

struct Venus {}

type World = Mars | Moon | Venus

sum := World(Moon{})
assert sum.type_name() == 'Moon'
println(sum)
```

The built-in method `type_name` returns the name of the currently held
type.

When a sum declares both an alias and its base type as variants, `is` distinguishes them,
just as `match` and `type_name()` do. For example, if `type Version = string` and
`type Value = Version | string`, a `Value('plain')` does not satisfy `value is Version`.

You can construct a sum directly from a function when exactly one of its function alias
variants has the same signature. If multiple aliases share the signature, cast the
function to the intended alias first. After narrowing the sum to a function variant,
include `mut` when passing an argument to a mutable parameter.

Copying a sum type copies its held value. Reference variants still refer to the same object.

For example, after `b := a`, changing a scalar field of a value variant in `a` leaves `b`
unchanged. Passing a sum by value follows the same rule. This follows the held type's ordinary
copy behavior; it does not recursively clone objects reached through references or containers.

References to a sum and reference variants refer to different storage:

| Type | Referenced storage |
| --- | --- |
| `Value` with a `Point` variant | A point held directly in the sum |
| `&Value` | The complete sum, including its selected variant |
| `Value` with an `&Point` variant | A point allocated separately from the sum |

If `value` already has sum type `Value`, use `&value` to refer to it. In safe code,
`&Value(value)` is rejected because the cast would point to a copy. To refer to a separate
copy, assign `copy := value` and take `&copy`. You can still use `&Value(point)` to construct
a new sum from a declared variant, even when that variant is itself a sum type.

Value and reference variants, including different reference depths, are distinct variants.
Use the declared variant type in `is`, `as`, and `match`.
A reference to a selected value borrows that payload's storage. Keep the containing sum alive
and its variant unchanged while using the reference. When an addressed projection comes from
a temporary sum, the compiler retains storage for the addressed value, including fields and
fixed-array elements.

A mutable sum argument requires a variable of the sum type: it can replace the complete sum
with another variant. Wrap a concrete value in a sum variable before passing it with `mut`.
Inside a mutable smartcast, modifying a field modifies the selected payload in that sum.
Assigning `0` to a sum with integer and reference variants selects the integer variant,
including when its current variant is a reference.

Sum payloads must have finite layout. References, dynamic arrays, and maps break recursive
storage cycles; ordinary fields, options, and fixed arrays do not. A function variant stores
a function reference, so its parameter and return types may refer to the containing sum type.
This validity rule also applies to generic sum declarations used only as constraints.

Migration from boxed sums: a recursive field previously written as `child Tree` must now use
indirection, such as `child &Tree` or `children []Tree`. This also applies to indirect and mutual
cycles through other structs or sum types. An option `?Tree` still stores its `Tree` payload by
value; it is not a nullable pointer and does not break a layout cycle. Use `?&Tree` for an
optional reference. A `?Tree` field outside the recursive variant graph remains valid.
Recursive-layout errors identify the field path and inline type cycle, and suggest a reference
or dynamic array to break it.

With [ownership checking](ownership.md), a sum that owns its payload can move rather than copy.
Ownership and `-autofree` builds also track pointer-variant borrowing and cleanup, and reject
some escaping local references. Autofree uses the shared lifetime analysis with its compatibility
copy policy. Default GC builds without either flag do not enable these additional checks.

The experimental [FastC backend](fastc.md) currently retains the older boxed sum representation
and does not yet provide independent copies of value variants. Use the default C backend for
the value semantics described here.

Use references for recursive fields, as in this binary tree:

```v
// V's binary tree
struct Empty {}

struct Node {
	value f64
	left  &Tree
	right &Tree
}

type Tree = Empty | Node

// sum up all node values

fn sum(tree Tree) f64 {
	return match tree {
		Empty { 0 }
		Node { tree.value + sum(tree.left) + sum(tree.right) }
	}
}

fn main() {
	empty := Tree(Empty{})
	left := Tree(Node{0.2, &empty, &empty})
	leaf := Tree(Node{0.4, &empty, &empty})
	right := Tree(Node{0.3, &empty, &leaf})
	tree := Tree(Node{0.5, &left, &right})
	println(sum(tree)) // 0.2 + 0.3 + 0.4 + 0.5 = 1.4
}
```

#### Dynamic casts

To check whether a sum type instance holds a certain type, use `sum is Type`.
To cast a sum type to one of its variants you can use `sum as Type`:

```v
struct Moon {}

struct Mars {}

struct Venus {}

type World = Mars | Moon | Venus

fn (m Mars) dust_storm() bool {
	return true
}

fn main() {
	mut w := World(Moon{})
	assert w is Moon
	w = Mars{}
	// use `as` to access the Mars instance
	mars := w as Mars
	if mars.dust_storm() {
		println('bad weather!')
	}
}
```

`as` will panic if `w` doesn't hold a `Mars` instance.
A safer way is to use a smart cast.

`as` does not dereference an ordinary struct pointer. Use `*p` to read a value from `p &T`;
`p as T` is rejected when `T` is an ordinary struct.

#### Smart casting

```v oksyntax
if w is Mars {
	assert typeof(w).name == 'Mars'
	if w.dust_storm() {
		println('bad weather!')
	}
}
```

`w` has type `Mars` inside the body of the `if` statement. This is
known as *flow-sensitive typing*.
If `w` is a mutable identifier, it would be unsafe if the compiler smart casts it without a warning.
That's why you have to declare a `mut` before the `is` expression:

```v ignore
if mut w is Mars {
	assert typeof(w).name == 'Mars'
	if w.dust_storm() {
		println('bad weather!')
	}
}
```

Otherwise `w` would keep its original type.
> This works for both simple variables and complex expressions like `user.name`
> and `values[i]`.
> The same rule applies to mutable method receivers, for example
> `fn (mut w World) fn_name() { for mut w is Mars { ... } }`.

Smart casts also work on indexed expressions in `match` branches:

```v oksyntax
type Entry = int | string

values := [Entry('v')]
match values[0] {
	string {
		assert values[0] == 'v'
	}
	else {
		assert false
	}
}
```

#### Matching sum types

You can also use `match` to determine the variant:

```v
struct Moon {}

struct Mars {}

struct Venus {}

type World = Mars | Moon | Venus

fn open_parachutes(n int) {
	println(n)
}

fn land(w World) {
	match w {
		Moon {} // no atmosphere
		Mars {
			// light atmosphere
			open_parachutes(3)
		}
		Venus {
			// heavy atmosphere
			open_parachutes(1)
		}
	}
}
```

`match` must have a pattern for each variant or have an `else` branch.

```v ignore
struct Moon {}
struct Mars {}
struct Venus {}

type World = Moon | Mars | Venus

fn (m Moon) moon_walk() {}
fn (m Mars) shiver() {}
fn (v Venus) sweat() {}

fn pass_time(w World) {
    match w {
        // using the shadowed match variable, in this case `w` (smart cast)
        Moon { w.moon_walk() }
        Mars { w.shiver() }
        else {}
    }
}
```

#### Named variants

A sum type can also identify its variants by name instead of by type. Each named variant
holds at most one payload, so two variants can carry the same payload type, and a variant
can carry no payload at all:

```v
type Expr = IntLit(int) | Count(int) | Str(string) | Void

fn describe(e Expr) string {
	return match e {
		Expr.IntLit(n) { 'literal ${n}' }
		Expr.Count(n) { 'count ${n}' }
		Expr.Str(s) { 'string ${s}' }
		Expr.Void { 'void' }
	}
}

fn main() {
	e := Expr.Count(3)
	println(describe(e)) // count 3
	println(e) // Expr.Count(3)
	println(e is Expr.Count) // true
	println(e == Expr.IntLit(3)) // false
	println(describe(Expr.Void)) // void
}
```

A declaration is named as soon as one variant is written as `Name(Type)`. Then every
variant is either `Name(Type)` or a bare `Name` without a payload, and its name must be
capitalized and unique in the sum type. The names belong to the sum type: `Expr.Void` does
not clash with a type called `Void` or with a `Void` variant of another sum type.
Declarations without any `Name(Type)` variant keep their usual meaning, where each variant
is a type.

Values are created with `Expr.Count(3)` and `Expr.Void`. A `match` branch like
`Expr.Count(n)` binds the payload to `n`. The binding is an immutable copy of the payload;
to change a value in a `match mut` branch, assign a new variant to the matched variable.
Payload bindings follow the same redeclaration and global shadowing rules as other local variables.
A branch can list several variants, like `Expr.IntLit, Expr.Count {`, when it binds no
payload. `match` must cover every variant or have an `else` branch, and `is`/`!is` checks
work with variants as well: `e is Expr.Void`. Two values are equal when they hold the same
variant and equal payloads.

Payloads can have any type, including structs, arrays, maps, options and other sum types,
and a payload can refer to its own sum type, like `Node([]Tree)` in
`type Tree = Leaf(int) | Node([]Tree)`. A payload with several values is written as a
struct: `Rect(Size)`. Generic sum types are supported too, but their values need explicit
type arguments:

```v
type Opt[T] = Some(T) | Nothing

fn main() {
	a := Opt[int].Some(3)
	b := Opt[int].Nothing
	println(a) // Opt[int].Some(3)
	println(b) // Opt[int].Nothing
	println(a is Opt[int].Some) // true
	match a {
		Opt[int].Some(n) { println(n) } // 3
		Opt[int].Nothing {}
	}
}
```

`$for v in Expr.variants` iterates the named variants; `typeof(v.typ).name` gives their
names, like `Expr.Count`. Types in `@[generated]` modules can also use named variants
when their type names start with a lowercase letter or underscore.

### Option/Result types and error handling

Option types can represent a value or `none`. Result types may
represent a value, or an error returned from a function.

`Option` types are declared by prepending `?` to the type name: `?Type`.
`Result` types use `!`: `!Type`.

Compare an option with `none` before unwrapping it: `value == none` or `value != none`.
Options do not expose `.ok` or `.value`. Use an `if` guard, `or` block, or `?` to get the payload.
After `call()?`, the expression has the payload type, so an expression such as
`call()? == none` is a type error when the payload is not itself an option.
An optional pointer such as `?&int` prints the reference marker inside the option,
for example `Option(&1)`. An absent pointer prints as `Option(none)`. A present nil pointer
prints as `Option(&nil)` without reading the pointed-to value.

An `if` guard can produce a value of a different type from the unwrapped payload.
For example, subtracting two `time.Time` values in the success branch and returning
`time.second` in the fallback branch gives a `time.Duration`.

An option array initializer with fields, such as `?[]int{len: 2, init: 3}`,
creates a present array. The empty option initializer `?[]int{}` creates `none`.

```v
struct User {
	id   int
	name string
}

struct Repo {
	users []User
}

fn (r Repo) find_user_by_id(id int) !User {
	for user in r.users {
		if user.id == id {
			// V automatically wraps this into a result or option type
			return user
		}
	}
	return error('User ${id} not found')
}

// A version of the function using an option
fn (r Repo) find_user_by_id2(id int) ?User {
	for user in r.users {
		if user.id == id {
			return user
		}
	}
	return none
}

fn main() {
	repo := Repo{
		users: [User{1, 'Andrew'}, User{2, 'Bob'}, User{10, 'Charles'}]
	}
	user := repo.find_user_by_id(10) or { // Option/Result types must be handled by `or` blocks
		println(err)
		return
	}
	println(user.id) // "10"
	println(user.name) // "Charles"

	user2 := repo.find_user_by_id2(10) or { return }

	// To create an Option var directly:
	my_optional_int := ?int(none)
	my_optional_string := ?string(none)
	my_optional_user := ?User(none)
}
```

Trailing option-typed parameters can also be omitted in function calls.
When they are not passed, V supplies `none`:

```v ignore
fn connect(url string, timeout ?int) {
	actual_timeout := timeout or { 1000 }
	println('${url} -> ${actual_timeout}')
}

fn main() {
	connect('https://vlang.io')
	connect('https://vlang.io', 5000)
}
```

An Option stores either a value or `none`. It has no error field and cannot carry an error as
its failure state. A Result stores either a value or an `IError`.
Compare an Option with `none` before unwrapping it. For example, `value() == none` checks an
optional return value. In `value()? == none`, the `?` has already unwrapped the value, so the
comparison is invalid.
An `IError` may still be an ordinary Option payload, for example `?IError`.
A concrete value implementing `IError` is also a successful Result payload when it is assignable
to the declared payload type, including `!IError` and compatible interfaces. Otherwise, returning
that value from a Result function produces an error.

A function returning only `!` or `?` has no success payload. Its return type is a Result or
Option of `void`; callers still handle errors or absence with an `or` block or propagation.

With the C backend, Options store their payload inline. Wrapping a value or returning `none`
does not allocate; the payload itself can require allocation, as with arrays or interface values.
Results also store their payload inline, sharing storage between the value and error.
The success flag determines which is valid. An `IError` references its concrete error object;
`msg()` and `code()` dispatch to that object. Creating an error object may allocate.

The amount of work required to "upgrade" a function to an option/result function is minimal;
you have to add a `?` or `!` to the return type and return `none` or an error (respectively)
when something goes wrong.

This is the primary mechanism for error handling in V. They are still values, like in Go,
but the advantage is that errors can't be unhandled, and handling them is a lot less verbose.
Unlike other languages, V does not handle exceptions with `throw/try/catch` blocks.

A Result's `or` block and failed `if` guard bind `err` to its `IError`.
Use `err.msg()` for its message and `err.code()` for its code.
An Option's `or` block or failed `if` guard does not bind `err`.
Any existing outer variable named `err` keeps its ordinary meaning in those blocks.
Use `or { return none }` to propagate absence, or construct an explicit error when converting
absence to a Result failure.

```v oksyntax
user := repo.find_user_by_id(7) or {
	println(err) // "User 7 not found"
	return
}
```

Use `err is ...` to compare errors:
```v oksyntax
import io

x := read() or {
	if err is io.Eof {
		println('end of file')
	}
	return
}
```

A local `err` declared in a nested block shadows the implicit `or` error variable, including in
result values.

#### Options/results when returning multiple values

Only one `Option` or `Result` is allowed to be returned from a function. It is
possible to return multiple values and still signal an error.

```v
fn multi_return(v int) !(int, int) {
	if v < 0 {
		return error('must be positive')
	}
	return v, v * v
}
```

An individual return value can also be optional. For example, a module can return
`(?&Item, int)` from a lookup. The status code is available even when the item is absent.
On success, unwrapping the option gives a reference to the original item.

#### Handling options/results

There are four ways of handling an option/result. The first method is to
propagate the error:

```v
import net.http

fn f(url string) !string {
	resp := http.get(url)!
	return resp.body
}
```

`http.get` returns `!http.Response`. Because `!` follows the call, the
error will be propagated to the caller of `f`. When using `?` after a
function call producing an option, the enclosing function must return
an option as well. If error propagation is used in the `main()`
function it will `panic` instead, since the error cannot be propagated
any further.

The body of `f` is essentially a condensed version of:

```v ignore
    resp := http.get(url) or { return err }
    return resp.body
```

---
The second method is to break from execution early:

```v oksyntax
user := repo.find_user_by_id(7) or { return }
```

Here, you can either call `panic()` or `exit()`, which will stop the execution of the
entire program, or use a control flow statement (`return`, `break`, `continue`, etc)
to break from the current block.

> [!NOTE]
> `break` and `continue` can only be used inside a `for` loop.

V does not have a way to forcibly "unwrap" an option (as other languages do,
for instance Rust's `unwrap()` or Swift's `!`). To do this, use `or { panic(err) }` instead.

---
The third method is to provide a default value at the end of the `or` block.
In case of an error, that value would be assigned instead,
so it must have the same type as the content of the `Option` being handled.

```v
fn do_something(s string) !string {
	if s == 'foo' {
		return 'foo'
	}
	return error('invalid string')
}

a := do_something('foo') or { 'default' } // a will be 'foo'
b := do_something('bar') or { 'default' } // b will be 'default'
println(a)
println(b)
```

---
The fourth method is to use `if` unwrapping:

```v
import net.http

if resp := http.get('https://google.com') {
	println(resp.body) // resp is a http.Response, not an option
} else {
	println(err)
}
```

Above, `http.get` returns a `!http.Response`. `resp` is only in scope for the first
`if` branch. `err` is only in scope for the `else` branch.

### Custom error types

V gives you the ability to define custom error types through the `IError` interface.
The interface requires two methods: `msg() string` and `code() int`. Every type that
implements these methods can be used as an error.
This includes type aliases and enums with these methods; conversion to `IError` preserves
their method dispatch and concrete type.

In a Result's `or` block, use `err.msg()` to read the error message.
The `IError` interface has no `message` field.

When defining a custom error type it is recommended to embed the builtin `Error` default
implementation. This provides an empty default implementation for both required methods,
so you only have to implement what you really need, and may provide additional utility
functions in the future.

```v
struct PathError {
	Error
	path string
}

fn (err PathError) msg() string {
	return 'Failed to open path: ${err.path}'
}

fn try_open(path string) ! {
	// V automatically casts this to IError
	return PathError{
		path: path
	}
}

fn main() {
	try_open('/tmp') or { panic(err) }
}
```

### Generics

An explicit cast to a type parameter converts the operand to the concrete type.
For example, when `T` is `f32`, `T(text.f64())` converts the method's `f64` result to `f32`.

Generic callback parameters retain their declared return shape while inferring element types.
For example, `maps.flat_map` requires a callback returning an array, even when its element type
is inferred from the callback.

Cross-module privacy violations that do not depend on type parameters are diagnosed even
in the program's unused generic functions and methods. Accesses that depend on type parameters
are checked in concrete instances.

Before instantiation, generic declarations check the number of explicit return values and
compare simple values of known type with the declared concrete return type. In an expression
such as `return a + missing`, V reports an undeclared `missing` even when `a` has type `T`.
Checks that depend on a type argument or on selection by `$if` or `$for` are deferred to
instantiation.

Generic method calls retain the declaring modules of their type arguments when selecting
the concrete method, including methods returning Result or Option values.
Unwrapping those values with `or` preserves the caller's type even when the generic function's
module declares a different type with the same name.

Omitted fields of a generic struct use their declared defaults, including in nested structs.
This also applies through concrete generic aliases and imported structs; defaults use the
imports visible in the declaring file.
Fixed array fields initialize each element with its specialized generic defaults.

Generic types brought into scope by a selective import retain their declaring module when
passed to generic functions and methods in other modules.
Their struct literals also infer omitted type arguments from their field values, just as
module-qualified literals do.

Type arguments retain the module where they are declared when used in a generic struct from
another module, including arguments inside arrays, pointers, and maps.
For example, if a callback in `main` returns `[2]Loop`, a generic struct that stores the
callback keeps the element type `main.Loop` even if its own module declares a `Loop`.

A function can return a concrete generic struct alongside other values, as in
`(Box[int], int)` or `!(Box[int], int)`. The program can leave the function unused
even if it never constructs a `Box[int]` elsewhere.

Methods called on a generic factory result retain their dependencies in the compiled program.

The type of a field accessed directly on a generic function's result is determined by the
concrete type arguments, including when they are inferred. For example, if `wrap(3)`
returns a `Box[int]` with a `value` field of type `int`, `wrap(3).value << 1` yields `6`.

Returning a generic struct as a generic interface retains its concrete methods, including when
an interface type argument is itself a generic interface.

```v wip

struct Repo[T] {
    db DB
}

struct User {
	id   int
	name string
}

struct Post {
	id   int
	user_id int
	title string
	body string
}

fn new_repo[T](db DB) Repo[T] {
    return Repo[T]{db: db}
}

// This is a generic function. V will generate it for every type it's used with.
fn (r Repo[T]) find_by_id(id int) ?T {
    table_name := T.name // in this example getting the name of the type gives us the table name
    return r.db.query_one[T]('select * from ${table_name} where id = ?', id)
}

db := new_db()
users_repo := new_repo[User](db) // returns Repo[User]
posts_repo := new_repo[Post](db) // returns Repo[Post]
user := users_repo.find_by_id(1)? // find_by_id[User]
post := posts_repo.find_by_id(1)? // find_by_id[Post]
```

A generic method retains its receiver type when called inside a function returning multiple
values, including a Result tuple. The enclosing return type does not replace receiver arguments.
This also applies when a value from a Result tuple is returned as an interface.
An explicitly specialized generic method can also be stored as a function value when the
method is promoted from an embedded struct; the value binds that embedded receiver.

Editor hover and definition queries resolve generic type parameters within their declaration.
A later declaration using a module type with the same name resolves to that module type.

Generic calls keep the identity of caller types even when an imported module declares a type
with the same short name. This includes imported interfaces: a program's `Connection` struct
remains the table type in ORM queries even though `orm` declares a `Connection` interface.
This also applies to iteration over a generic struct's `[]T` field: each loop variable
keeps the concrete element type, including aliases, enums, interfaces, module names,
and pointer modifiers.
When an imported generic constructs a caller's struct, omitted fields use that struct's defaults,
including shared fields and fixed arrays. This applies to value and heap literals and
Result returns.
Inside a generic declaration, its type parameters take precedence over same-named concrete
types. A concrete single-letter struct can still be passed as a generic type argument.
Generic struct fields retain their concrete argument types when read or printed, even if a
module type or imported alias has the same name as the declared type parameter.
For a field of type `fn () T`, calling the field returns the caller's concrete `T`.
If `T` is `[]Loop`, the array keeps the caller's element type even when the module
declaring the field has its own `Loop`.

Currently generic function definitions must declare their type parameters, but in
future versions, V will infer generic type parameters from single-letter type names in
runtime parameter types. This is why the `find_by_id(1)` calls above can omit `[T]`,
because the receiver argument `r` in the method declaration, uses a generic type `T`.

A generic function can be specialized as a function value, such as `f := identity[int]`.
Fixed-array lengths in its parameters, including C constants such as `[C.N]int`, do not
add generic type parameters.

Receiver inference also works across module imports and aliases. Declared receiver types
are resolved in the module that defines the method, so a caller type with the same name
does not change the inferred type arguments. `typeof(call()).name` reports the concrete
return type of an inferred generic method call.
Inference also follows receivers obtained by unwrapping an option or propagating a result.

Assigning a generic call to an optional variable or field does not make its inferred type
arguments optional. For `fn identity[T](value T) T`, assigning `identity(3)` to `?int`
infers `T` as `int` from the argument, then wraps the result in the destination option.
For a declared optional return such as `fn optional[T](value T) ?T`, a `?f64` destination
provides `f64` context to untyped numeric literals; typed arguments still determine their own type.

Each nested generic call infers its own type arguments. For example, if `type Id = int`
and `item` has type `Id`, then `kind(item)` infers `Id` and `kind(1)` infers `int`
for `fn kind[T](_ T) string`, even inside a generic function specialized for `Id`.

Nested generic calls preserve reference return types when passed directly to another generic
call, including references stored as map values.

A parameter declared as `[]T` still requires an array when its type argument is inferred.
For `fn first[T](values []T) T`, `first([1, 2])` infers `T` as `int`, while `first(5)` is invalid.

Generic variadic calls in a reflected field loop infer each scalar or array argument as one
element. Spreading an array with `...` instead infers the variadic element type from its contents.
For `fn accept[T](items ...T)`, both `accept(1, 2)` and `accept(...[1, 2])` infer `T` as `int`.
A separate type parameter absent from the parameters, return type, and constraints still needs
an explicit type argument.

Another example:

```v
fn compare[T](a T, b T) int {
	if a < b {
		return -1
	}
	if a > b {
		return 1
	}
	return 0
}

// compare[int]
println(compare(1, 0)) // Outputs: 1
println(compare(1, 1)) //          0
println(compare(1, 2)) //         -1
// compare[string]
println(compare('1', '0')) // Outputs: 1
println(compare('1', '1')) //          0
println(compare('1', '2')) //         -1
// compare[f64]
println(compare(1.1, 1.0)) // Outputs: 1
println(compare(1.1, 1.1)) //          0
println(compare(1.1, 1.2)) //         -1
```

V can also infer a generic callback's return type from an unbound instance
method passed as an argument, such as `item.call(Item.value)` when `call[T]`
accepts a `fn (mut Item) T` callback.

Generic type inference also works with field initialization shorthand in nested calls.
For `struct Box[T] { value T }` and `fn wrap[U](box Box[U]) Box[U]`,
`wrap(value: 42)` infers `U` as `int`. The struct and function may use different
parameter names or arrange those parameters in a different order.

#### Constraints

A type parameter can name, after it, what its type arguments must be: an interface,
which a type argument implements; a sum type, or an alias of one, whose variants are
the types it takes; or a struct, which takes that struct and the structs that embed it.
A call is checked against the constraint where it is written, and in the body a value
of the type parameter has what the constraint provides: the members of the interface
or of the struct, or what every variant of the sum type has, operators included.
Nested generic sums retain the variants of each concrete instance. For example,
`Part[int] | Part[string]` accepts variants from both instances of `Part[T]`.
Recursive sum constraints that keep growing their type arguments are rejected instead of
silently omitting nested variants. Finite recursive instances and aliases remain valid.
Modules referenced only by a generic constraint still count as used imports.
Struct constraints accept finite embedding paths without a depth limit.

```v
interface Named {
	name string
}

struct User {
	name string
	age  int
}

fn longest[T Named](a T, b T) T {
	return if a.name.len >= b.name.len { a } else { b }
}

type Number = int | f64

fn half[T Number](x T) T {
	return x / 2
}

fn main() {
	println(longest(User{ name: 'ana' }, User{ name: 'leonor' }).name) // leonor
	println(half(7)) // 3
	println(half(1.5)) // 0.75
}
```

`longest(1, 2)` is reported at the call: `int` does not implement `Named`. And a body
that used `a.age` would be reported too, as `Named` declares no `age`. In a branch of
`$if T is f64 {`, `T` is `f64`, and in its `$else` the rest of the set.

#### Structured generic receiver patterns

Generic methods can constrain their receiver to a *structured* shape of the
wrapped type, and the checker will bind the inner type parameters from the
concrete receiver.

The most common case is requiring the wrapped type to be a dynamic array:

```v
struct Expect[T] {
	value T
}

fn (e Expect[[]T]) first_or(value T) T {
	if e.value.len == 0 {
		return value
	}
	return e.value[0]
}

fn main() {
	a := Expect[[]int]{
		value: [1, 2, 3]
	}
	println(a.first_or(0)) // 1, T is bound to int

	b := Expect[[]string]{
		value: []string{}
	}
	println(b.first_or('none')) // none, T is bound to string
}
```

Nested array patterns are matched recursively, so `Expect[[][]int]` binds
`T = []int`, and `Expect[[]map[string]int]` binds `T = map[string]int`.

Maps work the same way and can bind two parameters at once:

```v
struct Expect[T] {
	value T
}

fn (e Expect[map[K]V]) get_or(key K, value V) V {
	if key in e.value {
		return e.value[key]
	}
	return value
}

fn main() {
	m := Expect[map[string]int]{
		value: {
			'a': 1
		}
	}
	println(m.get_or('a', 0)) // 1   (K = string, V = int)
	println(m.get_or('b', -1)) // -1
}
```

`Expect[map[string]map[string]int]` binds `K = string` and
`V = map[string]int`.

Rules:

- `Expect[[]T]` matches dynamic arrays; fixed-size arrays are not matched.
- `Expect[map[K]V]` matches maps.
- Nested patterns are matched recursively.
- Plain generic receivers like `Expect[T]` continue to work, and an exact
  concrete receiver method (for example `fn (e Expect[[]int]) ...`) keeps
  precedence over a structured pattern.
- A repeated placeholder must bind consistently: `Expect[map[K]K]` on
  `Expect[map[string]int]` is rejected because `K` cannot be both `string`
  and `int`.
- Raw `voidptr` is not allowed to bind into these patterns; cast through an
  explicit V type instead.

## Concurrency

### Spawning Concurrent Tasks

V's model of concurrency is similar to Go's.

`go foo()` runs `foo()` concurrently in a lightweight thread managed by the V runtime.

`spawn foo()` runs `foo()` concurrently in a different thread:

```v
import math

fn p(a f64, b f64) { // ordinary function without return value
	c := math.sqrt(a * a + b * b)
	println(c)
}

fn main() {
	spawn p(3, 4)
	// p will be run in parallel thread
	// It can also be written as follows
	// spawn fn (a f64, b f64) {
	// 	c := math.sqrt(a * a + b * b)
	// 	println(c)
	// }(3, 4)
}
```

A spawned call with a `mut param &T` parameter receives the caller's mutable pointer
storage, including when another function forwards that parameter. Keep that storage alive
until the thread finishes; `wait()` also makes its field changes and pointer replacement
available to the caller.

If a spawned thread's handle is discarded, including inside a discarded array or struct,
V detaches the thread. Keep its handle and call `wait()` when the result or completion matters.
The detached thread releases an owned return value after its function finishes.
If the return value is a thread handle, it joins that thread; a returned closure releases
its captured context.

> [!NOTE]
> Threads rely on the machine's CPU (number of cores/threads).
> Be aware that OS threads spawned with `spawn`
> have limitations in regard to concurrency,
> including resource overhead and scalability issues,
> and might affect performance in cases of high thread count.

Sometimes it is necessary to wait until a parallel thread has finished. This can
be done by assigning a *handle* to the started thread and calling the `wait()` method
to this handle later:

```v
import math

fn p(a f64, b f64) { // ordinary function without return value
	c := math.sqrt(a * a + b * b)
	println(c) // prints `5`
}

fn main() {
	h := spawn p(3, 4)
	// p() runs in parallel thread
	h.wait()
	// p() has definitely finished
}
```

This approach can also be used to get a return value from a function that is run in a
parallel thread. There is no need to modify the function itself to be able to call it
concurrently.

```v
import math { sqrt }

fn get_hypot(a f64, b f64) f64 { //       ordinary function returning a value
	c := sqrt(a * a + b * b)
	return c
}

fn main() {
	g := spawn get_hypot(54.06, 2.08) // spawn thread and get handle to it
	h1 := get_hypot(2.32, 16.74) //   do some other calculation here
	h2 := g.wait() //                 get result from spawned thread
	println('Results: ${h1}, ${h2}') //   prints `Results: 16.9, 54.1`
}
```

Discarding a spawned thread's handle, including through `dump(spawn ...)`, detaches the thread.
Keep the handle when you need to call `.wait()`.

If there is a large number of tasks, it might be easier to manage them
using an array of threads.

```v
import time

fn task(id int, duration int) {
	println('task ${id} begin')
	time.sleep(duration * time.millisecond)
	println('task ${id} end')
}

fn main() {
	mut threads := []thread{}
	threads << spawn task(1, 500)
	threads << spawn task(2, 900)
	threads << spawn task(3, 100)
	threads.wait()
	println('done')
}

// Output:
// task 1 begin
// task 2 begin
// task 3 begin
// task 3 end
// task 1 end
// task 2 end
// done
```

Additionally for threads that return the same type, calling `wait()`
on the thread array will return all computed values.
Arrays whose elements are aliases of thread handles support `wait()` as well,
including aliases of `thread` and `thread T`.
The elements must be handles themselves; arrays of pointers to handles cannot be joined.

```v
fn expensive_computing(i int) int {
	return i * i
}

fn main() {
	mut threads := []thread int{}
	for i in 1 .. 10 {
		threads << spawn expensive_computing(i)
	}
	// Join all tasks
	r := threads.wait()
	println('All jobs finished: ${r}')
}

// Output: All jobs finished: [1, 4, 9, 16, 25, 36, 49, 64, 81]
```

When the spawned function returns `?T` or `!T`, waiting on the thread array returns
`?[]T` or `![]T`. That means the batch can be handled with `or`, `?`, or `!` the same
way as a single thread handle.

```v
fn maybe_square(i int) !int {
	if i < 0 {
		return error('negative input')
	}
	return i * i
}

fn main() {
	mut threads := []thread !int{}
	for i in 1 .. 4 {
		threads << spawn maybe_square(i)
	}
	values := threads.wait() or { panic(err) }
	println(values)
}
```

### Channels

Channels are the preferred way to communicate between threads. They allow threads to exchange data
safely without requiring explicit locking. V's channels are similar to those in Go, enabling you
to push objects into a channel on one end and pop objects from the other.
Channels can be buffered or unbuffered, and you can use the `select` statement to monitor multiple
channels simultaneously.

#### Syntax and Usage

Channels are declared with the type `chan objtype`.
The only supported initializer field is `cap`, which sets the buffer capacity.
It takes an integer expression. A negative constant is a compile-time error.

```v
ch := chan int{} // unbuffered - "synchronous"
ch2 := chan f64{cap: 100} // buffered with a capacity of 100
```

Channels do not have to be declared as `mut`. The buffer length is not part of the type but
a field of the individual channel object. Channels can be passed to threads like normal
variables:

```v
import time

fn worker(ch chan int) {
	for i in 0 .. 5 {
		ch <- i // push values into the channel
	}
}

fn clock(ch chan int) {
	for i in 0 .. 5 {
		time.sleep(1 * time.second)
		println('Clock tick')
		ch <- (i + 1000) // push a value into the channel
	}
	ch.close() // close the channel when done
}

fn main() {
	ch := chan int{cap: 5}
	spawn worker(ch)
	spawn clock(ch)
	for {
		value := <-ch or { // receive/pop values from the channel
			println('Channel closed')
			break
		}
		println('Received: ${value}')
	}
}
```

Sending a value through a channel can preserve references to its backing storage.
For example, arrays nested in the sent value can still share elements with the
sender. Synchronize later access to those elements or make independent copies
before sending if both goroutines need to modify them.

#### Buffered Channels

Buffered channels allow you to push multiple items without blocking,
as long as the buffer is not full:

```v
ch := chan string{cap: 2}
ch <- 'hello'
ch <- 'world'
// ch <- '!' // This would block because the buffer is full

println(<-ch) // "hello"
println(<-ch) // "world"
```

#### Closing Channels

A channel can be closed to indicate that no further objects can be pushed. Any attempt
to do so will then result in a runtime panic (with the exception of `select` and
`try_push()` - see below). Attempts to pop will return immediately if the
associated channel has been closed and the buffer is empty. This situation can be
handled using an `or {}` block (see [Handling options/results](#handling-optionsresults)).
When a receive is used as a value, its `or {}` block must provide a default of the channel's
element type or exit the enclosing scope with `return`, `break`, `continue`, or a nonreturning call.
An optional `IError` can be passed to `close(err)` so receive operations that use
`or {}` or `?` can distinguish an error termination from a normal close.
In `if value := <-ch { ... } else { ... }`, the `else` branch receives the close error as
`err`. After a plain `ch.close()`, `err.msg()` returns `channel closed`.

```v wip
ch := chan int{}
ch2 := chan f64{}
// ...
ch.close()
// ...
m := <-ch or {
    println('channel has been closed')
}

// propagate error
y := <-ch2 ?

ch2.close(error('worker failed'))
z := <-ch2 or {
	println(err.msg())
	0.0
}
```

Note: buffered channels can be closed while they have unread values in them.
The buffered values can be retrieved, even after the closing:
```v
ich := chan int{cap: 5}
for i in 0 .. 5 {
	ich <- i
}

for _ in 0 .. 2 {
	x := <-ich or { break }
	eprintln('>>  loop 0..2 | x: ${x} | ich.closed: ${ich.closed}')
}

ich.close()

for {
	x := <-ich or { break }
	eprintln('>> final loop | x: ${x} | ich.closed: ${ich.closed}')
}
```
... will produce:
```
>>  loop 0..2 | x: 0 | ich.closed: false
>>  loop 0..2 | x: 1 | ich.closed: false
>> final loop | x: 2 | ich.closed: true
>> final loop | x: 3 | ich.closed: true
>> final loop | x: 4 | ich.closed: true
```

Note: reading from the .closed field of the channel in the example,
is done just for clarity of illustration. The recommended way to pop values
from the channel is with: `x := <-ich or { break }` in a `for` loop,
which will cleanly break out of the loop, when the channel is closed and empty.
Avoid manually checking, whether the channel was closed or not, because that
can introduce data races, if you are not careful.

#### Channel Select

Assertion messages inside a select branch can use values declared or received in that branch,
including arrays and structs converted to strings.

The `select` command allows monitoring several channels at the same time
without noticeable CPU load. It consists of a list of possible transfers and associated branches
of statements - similar to the [match](#match) command:

```v
import time

fn main() {
	ch := chan f64{}
	ch2 := chan f64{}
	ch3 := chan f64{}
	mut b := 0.0
	c := 1.0
	// ... setup spawn threads that will send on ch/ch2
	spawn fn (the_channel chan f64) {
		time.sleep(5 * time.millisecond)
		the_channel <- 1.0
	}(ch)
	spawn fn (the_channel chan f64) {
		time.sleep(1 * time.millisecond)
		the_channel <- 1.0
	}(ch2)
	spawn fn (the_channel chan f64) {
		_ := <-the_channel
	}(ch3)

	select {
		a := <-ch {
			// do something with `a`
			eprintln('> a: ${a}')
		}
		b = <-ch2 {
			// do something with predeclared variable `b`
			eprintln('> b: ${b}')
		}
		ch3 <- c {
			// do something if `c` was sent
			time.sleep(5 * time.millisecond)
			eprintln('> c: ${c} was send on channel ch3')
		}
		500 * time.millisecond {
			// do something if no channel has become ready within 0.5s
			eprintln('> more than 0.5s passed without a channel being ready')
		}
	}
	eprintln('> done')
}
```

`select` receive branches support fixed-array payloads, including fixed-array aliases, with GCC and
Clang.

The timeout branch is optional. If it is absent `select` waits for an unlimited amount of time.
It is also possible to proceed immediately if no channel is ready in the moment `select` is called
by adding an `else { ... }` branch. `else` and `<timeout>` are mutually exclusive.
In statement form, `else` also runs when every channel operation is unavailable because the
channels are already closed. To drain buffered values from a closed channel, use a plain
receive with `or {}` instead of `select ... else`.

The `select` command can be used as an *expression* of type `bool`
that becomes `false` if all channels are closed:

```v wip
if select {
    ch <- a {
        // ...
    }
} {
    // channel was open
} else {
    // channel is closed
}
```

#### Special Channel Features

For special purposes there are some builtin fields and methods:

```v
ch := chan int{cap: 2}
println(ch.try_push(42)) // `.success` if pushed, `.not_ready` if full, `.closed` if closed
println(ch.len) // Number of items in the buffer
println(ch.cap) // Buffer capacity
println(ch.closed) // Whether the channel is closed
```

```v
struct Abc {
	x int
}

a := 2.13
ch := chan f64{cap: 1} // buffered so `try_push()` can succeed without a waiting receiver
res := ch.try_push(a) // try to perform `ch <- a`
println(res)
l := ch.len // number of elements in queue
c := ch.cap // maximum queue length
is_closed := ch.closed // bool flag - has `ch` been closed
println(l)
println(c)
mut b := Abc{}
ch2 := chan Abc{}
res2 := ch2.try_pop(mut b) // try to perform `b = <-ch2`
```

The `try_push/pop()` methods will return immediately with one of the results
`.success`, `.not_ready` or `.closed` - dependent on whether the object has been transferred or
the reason why not.
These methods also work in generic functions with a `chan T`. Their arguments must match the
channel's element storage type, and `try_pop(mut value)` requires mutable destination storage.
For a channel of pointers, the destination can be a mutable pointer variable. A successful
`try_pop` replaces that pointer; it does not overwrite the object it previously pointed to.
The destination stays unchanged when the result is `.not_ready` or `.closed`.

```v
struct Item {
	x int
}

ch := chan &Item{cap: 1}
sent := &Item{ x: 7 }
ch <- sent
// A nil pointer is valid destination storage: try_pop writes the pointer itself.
mut received := &Item(unsafe { nil })
assert ch.try_pop(mut received) == .success
assert voidptr(received) == voidptr(sent)
assert received.x == 7
```

Arguments keep their active smartcasts, including when their address escapes.
A sum-type channel requires storage of the full sum type when popping. A shared destination
is writable inside its `lock` block. Pointer values can be pushed into a `chan voidptr`.
Methods declared on a channel alias take precedence over these builtins.
On an unbuffered channel, `try_push()` will return `.not_ready` unless a receiver is ready at
the same time.
Usage of these methods and fields in production is not recommended -
algorithms based on them are often subject to race conditions. Especially `.len` and
`.closed` should not be used to make decisions.
Use `or` branches, error propagation or `select` instead (see [Syntax and Usage](#syntax-and-usage)
and [Channel Select](#channel-select) above).

### Shared Objects

Data can be exchanged between a thread and the calling thread via a shared variable.
Such variables should be created as `shared` and passed to the thread as such, too.
The underlying `struct` contains a hidden *mutex* that allows locking concurrent access
using `rlock` for read-only and `lock` for read/write access.

With Boehm GC and without `-prealloc`, shared storage and its referenced data remain reachable
through shared aliases and running threads. Once no references remain, the storage is eligible
for collection.

Note: Shared variables must be structs, arrays or maps.

#### Example of Shared Objects

```v
struct Counter {
mut:
	value int
}

fn (shared counter Counter) increment() {
	lock counter {
		counter.value += 1
		println('Incremented to: ${counter.value}')
	}
}

fn main() {
	shared counter := Counter{}

	spawn counter.increment()
	spawn counter.increment()

	rlock counter {
		println('Final value: ${counter.value}')
	}
}
```

#### Thread-safe maps

A single operation on a `shared` map does not need a `lock`/`rlock` block: it locks
the map by itself, for the duration of that one operation. So a `shared` map can be used
as a thread-safe map:

```v
import sync

fn count(shared words map[string]int, text string, mut wg sync.WaitGroup) {
	for word in text.split(' ') {
		words[word]++ // locks `words` while it is updated
	}
	wg.done()
}

fn main() {
	shared words := map[string]int{}
	mut wg := sync.new_waitgroup()
	wg.add(2)
	spawn count(shared words, 'a b a', mut wg)
	spawn count(shared words, 'b c', mut wg)
	wg.wait()
	println(words['a']) // 2, read with an `rlock`
	println('c' in words) // true
	println(words.len) // 3
}
```

A `shared` parameter already passes a reference to the synchronized storage.
It keeps referring to the caller's storage when used as a mutable channel destination inside a
`lock` block, including in generic functions.
Declare it as `shared m map[K]V` and pass `shared m`. Explicit address arguments such
as `shared &m` are unsupported; remove `&` from both the parameter type and the argument.

Statements that change the map (`m[k] = v`, `m[k] += v`, `m[k]++`, `m[k] << v`,
`m.delete(k)` and `m.clear()`) take a `lock`. The whole statement runs with the map
locked, so `m[k] = m[k] * 2` is atomic too. Reads (`m[k]`, `m[k] or { ... }`, `k in m`,
`m.len`, `m.keys()`, `m.values()` and `m.clone()`) take an `rlock`. This works for
`shared` variables, parameters, globals and struct fields.

Custom map methods can operate on a `shared` map inside an explicit lock block.
A method with a `mut map` receiver updates the map's contents, including when the method
is defined in an imported module.

Operations that must happen together still need an explicit block, and so do iterating
over the map, `if v := m[k] {` and statements that use two `shared` maps:

```v
shared m := map[string]int{}
// check and insert in one step
lock m {
	if 'a' !in m {
		m['a'] = 0
	}
}
rlock m {
	for k, v in m {
		println('${k}: ${v}')
	}
}
```

### Structured Concurrency with TaskGroup

`sync.with_task_group` runs a callback that spawns concurrent tasks and joins
every task before returning. Results follow submission order, regardless of
completion order. Returning early from the callback still joins its tasks:

```v
import sync

fn main() {
	results := sync.with_task_group[int](fn (mut group sync.TaskGroup[int]) ! {
		for i in 0 .. 4 {
			id := i
			group.spawn(fn [id] () !int {
				return id * 10
			})!
		}
	})!
	println(results) // [0, 10, 20, 30]
}
```

If the callback returns an error, the helper cancels the group, waits for
every task to finish, and returns the callback error. That error takes
precedence over child errors. Otherwise the first child error cancels the
group and is returned after all tasks finish. The helper owns joining;
calling `group.wait()` from its callback or tasks returns an error.

Tasks observe cancellation through the group's `TaskContext`
(`ctx := group.context()`, then `ctx.check_cancelled()!`). Cancellation is
cooperative: tasks must finish or check their context for the scope to
return. A scope does not interrupt a task that ignores cancellation.

For manual lifetime management, `sync.new_task_group[T]()` creates a group
whose owner must call `wait()` on every normal or error return path after
spawning tasks. Dropping a group or calling `cancel()` alone does not join
its tasks. A manual group is single-use: spawning after `wait` has started
and waiting twice both return errors.

### Difference Between Channels and Shared Objects

**Purpose**:
- Channels: Used for message passing between threads, ensuring safe communication.
- Shared objects: Used for direct data sharing and modification between threads.

**Synchronization**:
- Channels: Implicit (via channel operations)
- Shared objects:  Explicit (via `rlock`/`lock` blocks)

### Race Detector

A data race happens when two threads access the same memory at the same time, and at least
one of the accesses is a write, without a channel, a `lock`/`rlock` block, a `sync` primitive
or an atomic operation ordering them. Data races are hard to find: they depend on timing, and
the program usually works until it does not.

Like Go, V has a race detector built in. Build or run a program, or its tests, with `-race`:

```shell
v -race run main.v
v -race test .
```

Consider this program, where two threads increment one counter without synchronization:

```v
struct Counter {
mut:
	n int
}

fn inc(mut c Counter) {
	for _ in 0 .. 1000 {
		c.n++
	}
}

fn main() {
	mut c := &Counter{}
	t1 := spawn inc(mut c)
	t2 := spawn inc(mut c)
	t1.wait()
	t2.wait()
	println(c.n)
}
```

`v -race run main.v` reports the race with the V source positions of both accesses, of the
allocation, and of the `spawn` calls that started the threads:

```
==================
WARNING: ThreadSanitizer: data race (pid=55780)
  Write of size 8 at 0x000109800380 by thread T2:
    #0 inc main.v:8
    #1 inc_args_thread_wrapper src.c:2438

  Previous write of size 8 at 0x000109800380 by thread T1:
    #0 inc main.v:8
    #1 inc_args_thread_wrapper src.c:2438

  Location is heap block of size 8 at 0x000109800380 allocated by main thread:
    #0 malloc <null>
    #1 v_malloc allocation.c.v:96
    #2 memdup allocation.c.v:503
    #3 main main.v:13

  Thread T2 (tid=19154470, running) created by main thread at:
    #0 pthread_create <null>
    #1 __v_thread_spawn src.c:672
    #2 main main.v:15
  ...
SUMMARY: ThreadSanitizer: data race main.v:8 in inc
==================
2000
ThreadSanitizer: reported 1 warnings
```

Making `n` an `atomic int`, putting it in a `shared` object, or guarding it with a
`sync.Mutex` removes the race.

The race detector finds the races that happen while the program runs; it cannot find races
in code that does not run. So it is most useful with tests and realistic workloads. A program
that reported races exits with status 66, so a test that races fails.

How it works: `-race` compiles the program with ThreadSanitizer (`-fsanitize=thread`), the
race detection runtime that Go's race detector uses too. Like Go's runtime, V's channels,
`sync` types and closure allocator tell it the happens-before relations that the language
guarantees, instead of those of their implementation. V passes the race detector test suite
of Go (`vlib/v/slow_tests/race`). `-race` needs `clang` or `gcc` with the ThreadSanitizer
runtime (on some Linux distributions, the `libtsan` package for gcc), and uses clang when it
is installed: gcc does not instrument copies of whole struct values, like strings and arrays
passed to functions, so it misses races on them. It is supported on linux (amd64, arm64,
ppc64le, s390x, loongarch64, riscv64), macos (amd64, arm64), freebsd/amd64 and netbsd/amd64.
Race builds:

* do not use a garbage collector, like `-gc none`, and cannot use `-prealloc`:
  ThreadSanitizer has to see every allocation and free of heap memory, which a garbage
  collector or an arena allocator hides from it;
* typically run 2-20x slower and use 5-10x more memory, like in Go (with `-prod`, a function
  that was inlined into its caller is reported as the caller);
* are not link-time optimized with `-prod` (no `-flto`): link time optimization runs after
  the ThreadSanitizer instrumentation, and with clang 15 and older it turns copies of strings,
  arrays and structs back into plain loads and stores, which the race detector does not see;
* define `race`, so code can check for them with `$if race ? {}`, and `_d_race.v` files are
  compiled in them. That define is reserved: `-d race` without `-race` is an error.

The `VRACE` environment variable passes options to the race detector, in the same format as
Go's `GORACE`. For example, `VRACE="halt_on_error=1"` stops the program at the first race,
`VRACE="log_path=/tmp/race"` writes the reports to `/tmp/race.<pid>` instead of stderr, and
`VRACE="exitcode=1"` changes the exit status. `TSAN_OPTIONS` takes the same options, and
overrides `VRACE`.

On some Linux kernels, older ThreadSanitizer runtimes stop with
`FATAL: ThreadSanitizer: unexpected memory mapping`. Run the program with address space
randomization reduced (`setarch $(uname -m) -R ./program`, or
`sudo sysctl vm.mmap_rnd_bits=28`), or use a newer compiler.

## JSON

Because of the ubiquitous nature of JSON, V provides the pure V `json2` module for encoding and
decoding. It uses compile-time reflection instead of runtime reflection.

### Decoding JSON

```v
import json2

struct Foo {
	x int
}

struct User {
	// Adding a [required] attribute will make decoding fail, if that
	// field is not present in the input.
	// If a field is not [required], but is missing, it will be assumed
	// to have its default value, like 0 for numbers, or '' for strings,
	// and decoding will not fail.
	name string @[required]
	age  int
	// Use the `@[skip]` attribute to skip certain fields.
	// You can also use `@[json: '-']`, and `@[sql: '-']`, which will cause only
	// the JSON encoder to skip the field, or only the SQL ORM to skip it.
	foo Foo @[skip]
	// If the field name is different in JSON, it can be specified
	last_name string @[json: lastName]
}

data := '{ "name": "Frodo", "lastName": "Baggins", "age": 25, "nullable": null }'
user := json2.decode[User](data) or {
	eprintln('Failed to decode json, error: ${err}')
	return
}
println(user.name)
println(user.last_name)
println(user.age)
// You can also decode JSON arrays:
sfoos := '[{"x":123},{"x":456}]'
foos := json2.decode[[]Foo](sfoos)!
println(foos[0].x)
println(foos[1].x)
```

The `json2.decode` function takes the target type as a generic type argument and the JSON data as
a string argument.

### Encoding JSON

```v
import json2

struct User {
	name  string
	score i64
}

mut data := map[string]int{}
user := &User{
	name:  'Pierre'
	score: 1024
}

data['x'] = 42
data['y'] = 360

println(json2.encode(data, escape_unicode: true)) // {"x":42,"y":360}
println(json2.encode(user, escape_unicode: true)) // {"name":"Pierre","score":1024}
```

The `json2` module also supports anonymous struct fields, which helps with complex JSON APIs with
many levels.

## Protocol Buffers

V ships `encoding.protobuf`, the Protocol Buffers binary wire format in pure V. It has no C
dependency and needs no `protoc` at build time.

The usual way in is the `v pbgen` tool, which reads a `.proto` file and writes the message
structs, their codecs, and the gRPC service declarations:

```sh
v pbgen -m kv -o kv/codec.v kv.proto
```

```v ignore
pub struct GetRequest {
pub mut:
	// key is `string key = 1`.
	key string
}

pub fn (msg GetRequest) encode() ![]u8 {
	return msg.encode_with(protobuf.EncodeOpts{})
}

pub fn decode_get_request(data []u8) !GetRequest {
	return decode_get_request_with(data, protobuf.DecodeOpts{})
}
```

Only proto3 is supported. `v help pbgen` documents the options, and
`vlib/encoding/protobuf/README.md` documents the runtime, the type mapping, and the shape of
the generated code.

## Testing

### Asserts

```v
fn foo(mut v []int) {
	v[0] = 1
}

mut v := [20]
foo(mut v)
assert v[0] < 4
```

An `assert` statement checks that its expression evaluates to `true`. If an assert fails,
the program will usually abort. Asserts should only be used to detect programming errors. When an
assert fails it is reported to *stderr*, and the values on each side of a comparison operator
(such as `<`, `==`) will be printed when possible. This is useful to easily find an
unexpected value. Assert statements can be used in any function, not just test ones,
which is handy when developing new functionality, to keep your invariants in check.
Failure reports keep type names and string literals as written in the assertion.

> [!NOTE]
> All `assert` statements are *removed*, when you compile your program with the `-prod` flag,
> except for those in `_test.v` files: `v -prod test` checks them too.

Since `-prod` removes an assert together with its condition, a condition that changes state
does not change it in that build. The compiler prints a notice for an assert that contains a
channel receive, an assignment, an increment or a `wait()` call; when compiling with `-prod`,
it also prints one for a call that modifies its receiver or takes a `mut` argument. Do the work
in a statement of its own and assert on the result:

```v
ch := chan int{cap: 1}
ch <- 1
value := <-ch // not `assert <-ch == 1`
assert value == 1
```

The operand of `typeof` and `sizeof` is only read for its type and is never evaluated, so
`assert typeof(<-ch).name == 'int'` receives nothing in any build, and gets no notice.

### Asserts with an extra message

This form of the `assert` statement, will print the extra message when it fails. Note that
you can use any string expression there - string literals, functions returning a string,
strings that interpolate variables, etc.

```v
fn test_assertion_with_extra_message_failure() {
	for i in 0 .. 100 {
		assert i * 2 - 45 < 75 + 10, 'assertion failed for i: ${i}'
	}
}
```

### Asserts that do not abort your program

When initially prototyping functionality and tests, it is sometimes desirable to
have asserts that do not stop the program, but just print their failures. That can
be achieved by tagging your assert containing functions with an `[assert_continues]`
tag, for example running this program:

```v
@[assert_continues]
fn abc(ii int) {
	assert ii == 2
}

for i in 0 .. 4 {
	abc(i)
}
```

... will produce this output:

```
assert_continues_example.v:3: FAIL: fn main.abc: assert ii == 2
   left value: ii = 0
   right value: 2
assert_continues_example.v:3: FAIL: fn main.abc: assert ii == 2
   left value: ii = 1
  right value: 2
assert_continues_example.v:3: FAIL: fn main.abc: assert ii == 2
   left value: ii = 3
  right value: 2
```

> [!NOTE]


### Test files

```v
// hello.v
module main

fn hello() string {
	return 'Hello world'
}

fn main() {
	println(hello())
}
```

```v failcompile
// hello_test.v
module main

fn test_hello() {
	assert hello() == 'Hello world'
}
```

To run the test file above, use `v hello_test.v`. This will check that the function `hello` is
producing the correct output. V executes all test functions in the file.

> [!NOTE]
> All `_test.v` files (both external and internal ones), are compiled as *separate programs*.
> In other words, you may have as many `_test.v` files, and tests in them as you like, they will
> not affect the compilation of your other code in `.v` files normally at all, but only when you
> do explicitly `v file_test.v` or `v test .`.

* All test functions have to be inside a test file whose name ends in `_test.v`.
* Test function names must begin with `test_` to mark them for execution.
* Normal functions can also be defined in test files, and should be called manually. Other
  symbols can also be defined in test files e.g. types.
* There are two kinds of tests: external and internal.
* Internal tests must *declare* their module, just like all other .v
  files from the same module. Internal tests can even call private functions in
  the same module.
* External tests must *import* the modules which they test. They do not
  have access to the private functions/types of the modules. They can test only
  the external/public API that a module provides.

In the example above, `test_hello` is an internal test that can call
the private function `hello()` because `hello_test.v` has `module main`,
just like `hello.v`, i.e. both are part of the same module. Note also that
since `module main` is a regular module like the others, internal tests can
be used to test private functions in your main program .v files too.

You can also define these special test functions in a test file:

* `testsuite_begin` which will be run *before* all other test functions.
* `testsuite_end` which will be run *after* all other test functions.

If a test function has an error return type, any propagated errors will fail the test:

```v
import strconv

fn test_atoi() ! {
	assert strconv.atoi('1')! == 1
	assert strconv.atoi('one')! == 1 // test will fail
}
```

On the C backend, if an option-returning test propagates a Result with `!`,
the test failure includes the Result's error message.

### Running tests

To run test functions in an individual test file, use `v foo_test.v`.

To test an entire module, use `v test mymodule`. You can also use `v test .` to test
everything inside your current folder (and subfolders). You can pass the `-stats`
option to see more details about the individual tests run.

To run only the tests a change can reach, pass `--changed`:

```sh
v test --changed              # changed since HEAD
v test --changed=master dir/  # changed since the merge base with master
```

The changed set is what Git reports for the committed range, the index, the
working tree and untracked files. A test file runs when it changed itself or when
the compiler parses a changed file for it (`v -print-v-files`), so the filter
follows real imports instead of a heuristic. A test whose dependency cone cannot
be computed is kept. With nothing changed, nothing runs.

To reuse a passing verdict, pass `--cache`.

```sh
v test --cache dir/           # default cache directory
v test --cache=/tmp/vtests dir/
v test --cache-refresh dir/   # discard matching entries and run again
```

The key includes the compiler path and version, flags, seed, test source,
imported V sources, the V file names in their directories, and the timeout,
batching and module cache settings of the run. Any missing input
or invalid record causes the test to run again. A successful run saves a verdict
only if the inputs still match and the test ran successfully. The runner bypasses
the verdict cache when resuming a session with `VTEST_RESUME_DIR` or listing
units with `VTEST_LIST_UNITS`. For tests that read other files or external services,
use `--cache-refresh` or change `VTEST_CACHE_SALT` when those inputs change.

To pin or draw the seed for seeded/randomized tests, pass `-seed`:

```sh
v test -seed 42 dir/      # fixed seed
v test -seed random dir/  # draw one seed for the session (0 does the same)
```

`VTEST_SEED` sets the seed when `-seed` is absent; a failure prints the seed
needed to repeat it.

You can put additional test data, including .v source files in a folder, named
`testdata`, right next to your _test.v files. V's test framework will *ignore*
such folders, while scanning for tests to run. This is useful, if you want to
put .v files with invalid V source code, or other tests, including known
failing ones, that should be run in a specific way/options by a parent _test.v
file.

> [!NOTE]
> The path to the V compiler, is available through @VEXE, so a _test.v
> file, can easily run *other* test files like this:

```v oksyntax
import os

fn test_subtest() {
	res := os.exec([@VEXE, 'other_test.v'])
	assert res.exit_code == 1
	assert res.output.contains('other_test.v does not exist')
}
```

### Test coverage

The C backend can record line and function coverage for a test run:

```sh
v -no-skip-unused -coverage vcov/ test mymodule/
v cover vcov/
v cover vcov/ --functions
v cover vcov/ --uncovered
v cover vcov/ --json coverage.json
```

`-no-skip-unused` keeps functions that no test calls in the build. Function coverage
records entry into a function, including one with an empty body; it does not measure branches.
Reports combine function hits across test files. Delete the coverage directory before
recording a fresh run so previous runs do not contribute hits.

`v cover vcov/ --write-tests --filter mymodule/` appends starter tests beside selected
sources within the working directory. Use `--dry-run` to preview the generated contents.
Existing tests are preserved. The starter can call functions with simple zero-value
arguments; generic, option, result, tuple and other complex signatures get a comment instead.
Replace the generated `assert true` with a meaningful assertion before using the tests.

## Memory management

V avoids doing unnecessary allocations in the first place by using value types,
string buffers, promoting a simple abstraction-free code style.

There are 4 ways to manage memory in V.

The default is a minimal and a well performing tracing GC.

With Boehm GC, `-d no_gc_thread_local_alloc` builds the bundled collector without thread-local
allocation, so allocation counters also observe warmed small-object allocations. It uses the
platform C compiler unless `-cc` selects one explicitly. This option preserves compiler selection
when GC is disabled or `-d dynamic_boehm` is enabled; an empty define value does not enable a flag.

For programs whose live heap keeps growing, `-d gc_proportional_growth` makes the Boehm runtime
grow the heap in proportion to its size when free space runs low. This avoids one full collection
per 8 MiB of growth, at the cost of using up to about twice the live heap.

With `-gc vgc`, `-d vgc_parallel_mark` enables helper threads for the mark phase (up to four).
Mark bits are updated with 32-bit atomic compare-and-swap; only the shared work queue is locked,
so this is opt-in because queue contention can cost more than it saves on small heaps. The
GreenTea span queue (`-d vgc_greentea`) remains single-threaded.
`-d vgc_mark_stats` makes the default marker update the mark-phase counters returned by
`vgc_mark_stats()`; without it (and without `-d vgc_greentea`) they stay zero, so the default
collector does not pay for them.
`-d vgc_phase_stats` makes every collection print the time of its phases to stderr, in nanoseconds.

Programs built with `-gc vgc` read two environment variables at startup. Both accept decimal
digits only. Missing, malformed or out-of-range values use the corresponding default.

- `VGC_PERCENT` sets the allowed growth as a percentage of the live heap, from 0 to 2147483647.
  The default of 100 doubles the live size to set the next collection threshold. A value of 0
  allows no growth beyond the live size, subject to the minimum threshold.
- `VGC_MIN_HEAP` sets the initial and minimum collection threshold in bytes, from 0 to
  18446744073709551615. The default is 268435456 (256 MiB). Set it to 0 to remove the minimum.
  When the variable is not set at all, the threshold adapts to the live heap instead: it
  starts at 4194304 (4 MiB), doubles toward the 256 MiB default as the live heap grows, and
  halves back when the live heap shrinks, so a program with a small live heap does not wait
  for a 256 MiB heap before its first collection.

With `-gc vgc`, `gc_set_percent(percent)` and `gc_set_min_heap(bytes)` override these
startup settings and recompute the collection threshold immediately. Percentages outside
0 to 2147483647 are ignored. Setting the minimum pins it and stops adaptation, even
when the minimum is zero. Both calls are safe across threads and have no effect with
other collectors.

A collection of `-gc vgc` stops all the threads that it knows, also blocked ones: those that the
program starts, and others, like the ones of a C library, from their first allocation on. On Linux
and the BSDs it uses a signal: `SIGPWR`, or `SIGXCPU` where that does not exist or is in use. When
both are in use, it takes the highest free real-time signal. If no signal is available or the
handler cannot be installed, a collection that needs to stop another thread frees nothing.
A program must not handle or block the collector's signal. A V library built with `-gc vgc` can
have its own collector, which takes the next free signal. System calls that a signal always
interrupts, like `poll` and `epoll_wait`, can return with `EINTR`, as with the Boehm GC on Linux.
macOS and Windows suspend the threads without a signal. When a thread does not stop within a
second, the collection frees nothing, and the first time this happens the program prints a message.
A thread that runs on a stack of its
own, like a ucontext or a coroutine of a C library, does not stop there: while it waits on such a
stack, each collection waits a second for it and then frees nothing, and it must not allocate there.
A signal handler must not allocate either, as with `malloc` in C: when the signal arrives while its
thread holds a lock of the heap, the program can hang. The result of a thread that is never joined
stays in memory, as with the default GC. At most 16384 threads can use the heap at the same time.

The second way is autofree, it can be enabled with `-autofree`. It takes care of most objects
(~90-100%): the compiler inserts necessary free calls automatically during compilation.
Remaining small percentage of objects is freed via GC. The developer doesn't need to change
anything in their code. "It just works", like in Python, Go, or Java, except there's no
heavy GC tracing everything or expensive RC for each object.

For developers willing to have more low-level control, memory can be managed manually with
`-gc none`.

Arena allocation is available via a `-prealloc` flag. It uses thread-local
bump arenas (16MB base blocks, 256KB scope blocks) plus a process-wide block
pool, and suits batch-like programs (like compilers) best: `free()` is a
no-op and memory is reclaimed in bulk at scope end or process exit.
Request-scoped work should use `prealloc_scope_begin()` /
`prealloc_scope_end()` (see `vlib/builtin/README.md`); that scope API is
`unsafe` because a rewound or freed scope invalidates its pointers.
`-prealloc` needs `_Thread_local` (bundled tcc is excluded). Linux, the BSDs
and Windows run it in CI; macOS is currently build-tested only.

For scoped arenas, use the `arena` module: while an arena is pushed on a
thread, all V allocations on that thread (strings, arrays, maps, ...) come
from it, and they are released together by `reset()` or `free()`. This keeps
memory bounded in long-running, multi-threaded programs built with `-gc none`.
It also works with the default GC and with `-prealloc`, where a pushed arena
is backed by a `prealloc_scope_*` arena.

```v
import arena

mut a := arena.new()
mut results := []string{}
for i in 0 .. 3 {
	a.push()
	s := 'iteration ${i}: ' + 'x'.repeat(i)
	a.pop()
	results << s.clone() // copy the value out of the arena
	a.reset() // reuse the arena memory in the next iteration
}
a.free()
println(results)
```

### Control

You can take advantage of V's autofree engine and define a `free()` method on custom
data types:

```v
struct MyType {}

@[unsafe]
fn (data &MyType) free() {
	// ...
}
```

Just as the compiler frees C data types with C's `free()`, it will statically insert
`free()` calls for your data type at the end of each variable's lifetime.

When a custom `free()` method directly calls builtin `free(receiver)`, explicitly calling it
on a named value of its receiver type passes a shallow heap copy. Existing pointers, borrowed
mutable receivers, and receivers already stored on the heap keep their original storage.
Methods that only free fields receive the original value, so their field updates remain visible.
This shallow copy does not duplicate any allocations referenced by the value's fields.

Autofree can be enabled with an `-autofree` flag.

For developers willing to have more low-level control, autofree can be disabled with
`-manualfree`, or by adding a `[manualfree]` on each function that wants to manage its
memory manually. (See [attributes](#attributes)).

> [!NOTE]
> Autofree is still WIP. Until it stabilises and becomes the default, please
> avoid using it. Right now allocations are handled by a minimal and well performing GC
> until V's autofree engine is production ready.
>
> The intended semantics are recorded in `doc/autofree-semantics.md`.

**Examples**

```v
import strings

fn draw_text(s string, x int, y int) {
	// ...
}

fn draw_scene() {
	// ...
	name1 := 'abc'
	name2 := 'def ghi'
	draw_text('hello ${name1}', 10, 10)
	draw_text('hello ${name2}', 100, 10)
	draw_text(strings.repeat(`X`, 10000), 10, 50)
	// ...
}
```

The strings don't escape `draw_text`, so they are cleaned up when
the function exits.

In fact, with the `-prealloc` flag, the first two calls won't result in any allocations at all.
These two strings are small, so V will use a preallocated buffer for them.

```v
struct User {
	name string
}

fn test() []int {
	number := 7 // stack variable
	user := User{} // struct allocated on stack
	numbers := [1, 2, 3] // array allocated on heap, will be freed as the function exits
	println(number)
	println(user)
	println(numbers)
	numbers2 := [4, 5, 6] // array that's being returned, won't be freed here
	return numbers2
}
```

### Stack and Heap

#### Stack and Heap Basics

Like with most other programming languages there are two locations where data can
be stored:

* The *stack* allows fast allocations with almost zero administrative overhead. The
  stack grows and shrinks with the function call depth &ndash; so every called
  function has its stack segment that remains valid until the function returns.
  No freeing is necessary, however, this also means that a reference to a stack
  object becomes invalid on function return. Furthermore stack space is
  limited (typically to a few Megabytes per thread).
* The *heap* is a large memory area (typically some Gigabytes) that is administrated
  by the operating system. Heap objects are allocated and freed by special function
  calls that delegate the administrative tasks to the OS. This means that they can
  remain valid across several function calls, however, the administration is
  expensive.

#### V's default approach

Due to performance considerations V tries to put objects on the stack if possible,
but allocates them on the heap when obviously necessary. Example:

```v
struct MyStruct {
	n int
}

struct RefStruct {
	r &MyStruct
}

fn main() {
	q, w := f()
	println('q: ${q.r.n}, w: ${w.n}')
}

fn f() (RefStruct, &MyStruct) {
	a := MyStruct{
		n: 1
	}
	b := MyStruct{
		n: 2
	}
	c := MyStruct{
		n: 3
	}
	e := RefStruct{
		r: &b
	}
	x := a.n + c.n
	println('x: ${x}')
	return e, &c
}
```

Here `a` is stored on the stack since its address never leaves the function `f()`.
However a reference to `b` is part of `e` which is returned. Also a reference to
`c` is returned. For this reason `b` and `c` will be heap allocated.

Returning an address into a dynamic array, string, or map uses that container's backing
storage; it does not require moving the containing local or by-value parameter to the heap.
An address into an inline fixed array can require moving its owner instead.
Casting a local address to an integer preserves the lifetime of the addressed storage.
Calling through an interface field likewise borrows the interface's object, without retaining
the address of the interface header. Unwrapping a Result into a narrow scalar can leave named
receiver values and identifier arguments on the stack when the callee is proven to borrow only
their storage. Embedded pointers still retain the storage they reference. Dereferenced operands
and mutable reference-iteration bindings remain conservative. Unknown callees and callees that
store or forward an argument retain its address sources conservatively,
including calls evaluated inside another call's arguments. Integer results as wide as a pointer
and floating point or multiple results can carry encoded pointers and retain those arguments
conservatively.

Heap allocation preserves value reads in declaration initializers. An initializer reads
the bindings that are visible before the new declaration is installed.
Leaving a nested scope restores the storage and type metadata of outer heap-backed bindings.

Moving a local to the heap preserves its source-level type. For example, `typeof(c).name`
still reports `MyStruct`; the pointer used to store the local does not change type reflection.

Things become less obvious when a reference to an object is passed as a function argument:

```v
struct MyStruct {
mut:
	n int
}

fn main() {
	mut q := MyStruct{
		n: 7
	}
	w := MyStruct{
		n: 13
	}
	x := q.f(&w) // references of `q` and `w` are passed
	println('q: ${q}\nx: ${x}')
}

fn (mut a MyStruct) f(b &MyStruct) int {
	a.n += b.n
	x := a.n * b.n
	return x
}
```

Here the call `q.f(&w)` passes references to `q` and `w` because `a` is
`mut` and `b` is of type `&MyStruct` in `f()`'s declaration, so technically
these references are leaving `main()`. However the *lifetime* of these
references lies inside the scope of `main()` so `q` and `w` are allocated
on the stack.

#### Manual Control for Stack and Heap

In the last example the V compiler could put `q` and `w` on the stack
because it assumed that in the call `q.f(&w)` these references were only
used for reading and modifying the referred values &ndash; and not to pass the
references themselves somewhere else. This can be seen in a way that the
references to `q` and `w` are only *borrowed* to `f()`.

Things become different if `f()` is doing something with a reference itself:

```v
struct RefStruct {
mut:
	r &MyStruct
}

// see discussion below
@[heap]
struct MyStruct {
	n int
}

fn main() {
	mut m := MyStruct{}
	mut r := RefStruct{
		r: &m
	}
	r.g()
	println('r: ${r}')
}

fn (mut r RefStruct) g() {
	s := MyStruct{
		n: 7
	}
	r.f(&s) // reference to `s` inside `r` is passed back to `main() `
}

fn (mut r RefStruct) f(s &MyStruct) {
	r.r = s // would trigger error without `[heap]`
}
```

Here `f()` looks quite innocent but is doing nasty things &ndash; it inserts a
reference to `s` into `r`. The problem with this is that `s` lives only as long
as `g()` is running but `r` is used in `main()` after that. For this reason
the compiler would complain about the assignment in `f()` because `s` *"might
refer to an object stored on stack"*. The assumption made in `g()` that the call
`r.f(&s)` would only borrow the reference to `s` is wrong.

A solution to this dilemma is the `[heap]` [attribute](#attributes) at the declaration of
`struct MyStruct`. It instructs the compiler to *always* allocate `MyStruct`-objects
on the heap. This way the reference to `s` remains valid even after `g()` returns.
The compiler takes into consideration that `MyStruct` objects are always heap
allocated when checking `f()` and allows assigning the reference to `s` to the
`r.r` field.

Type aliases of a heap struct retain its allocation behavior. Returning such a value as
`Alias`, `?Alias`, or `!Alias` preserves the struct value, including when a `defer` runs.

There is a pattern often seen in other programming languages:

```v failcompile
fn (mut a MyStruct) f() &MyStruct {
	// do something with a
	return &a // would return address of borrowed object
}
```

Here `f()` is passed a reference `a` as receiver that is passed back to the caller and returned
as result at the same time. The intention behind such a declaration is method chaining like
`y = x.f().g()`. However, the problem with this approach is that a second reference
to `a` is created &ndash; so it is not only borrowed and `MyStruct` has to be
declared as `[heap]`.

In V the better approach is:

```v
struct MyStruct {
mut:
	n int
}

fn (mut a MyStruct) f() {
	// do something with `a`
}

fn (mut a MyStruct) g() {
	// do something else with `a`
}

fn main() {
	x := MyStruct{} // stack allocated
	mut y := x
	y.f()
	y.g()
	// instead of `mut y := x.f().g()
}
```

This way the `[heap]` attribute can be avoided &ndash; resulting in better performance.

However, stack space is very limited as mentioned above. For this reason the `[heap]`
attribute might be suitable for very large structures even if not required by use cases
like those mentioned above.

There is an alternative way to manually control allocation on a case to case basis. This
approach is not recommended but shown here for the sake of completeness:

```v
struct MyStruct {
	n int
}

struct RefStruct {
mut:
	r &MyStruct
}

// simple function - just to overwrite stack segment previously used by `g()`

fn use_stack() {
	x := 7.5
	y := 3.25
	z := x + y
	println('${x} ${y} ${z}')
}

fn main() {
	mut m := MyStruct{}
	mut r := RefStruct{
		r: &m
	}
	r.g()
	use_stack() // to erase invalid stack contents
	println('r: ${r}')
}

fn (mut r RefStruct) g() {
	s := &MyStruct{ // `s` explicitly refers to a heap object
		n: 7
	}
	// change `&MyStruct` -> `MyStruct` above and `r.f(s)` -> `r.f(&s)` below
	// to see data in stack segment being overwritten
	r.f(s)
}

fn (mut r RefStruct) f(s &MyStruct) {
	r.r = unsafe { s } // override compiler check
}
```

Here the compiler check is suppressed by the `unsafe` block. To make `s` be heap
allocated even without `[heap]` attribute the `struct` literal is prefixed with
an ampersand: `&MyStruct{...}`.

This last step would not be required by the compiler but without it the reference
inside `r` becomes invalid (the memory area pointed to will be overwritten by
`use_stack()`) and the program might crash (or at least produce an unpredictable
final output). That's why this approach is *unsafe* and should be avoided!

## ORM

(This is still in an alpha state)

> **Deprecation notice:** the Function Call API (`orm_fn`;
> `orm.new_query[T]` / `QueryBuilder`) is deprecated and will be removed
> from the standard library after **2027-08-17**, to be maintained in a
> separate repository. Prefer the built-in `sql` ORM syntax shown below
> for new code. Compiler deprecation warnings begin on **2027-02-18**;
> until then the compiler emits a migration notice. See
> https://github.com/vlang/v/issues/27001 for details.

V has a built-in ORM (object-relational mapping) which supports SQLite, MySQL and Postgres,
but soon it will support MS SQL and Oracle.

V's ORM provides a number of benefits:

- One syntax for all SQL dialects. (Migrating between databases becomes much easier.)
- Queries are constructed using V's syntax. (There's no need to learn another syntax.)
- Safety. (All queries are automatically sanitised to prevent SQL injection.)
- Compile time checks. (This prevents typos which can only be caught during runtime.)
- Readability and simplicity. (You don't need to manually parse the results of a query and
  then manually construct objects from the parsed results.)

```v
import db.sqlite

// sets a custom table name. Default is struct name (case-sensitive)
@[table: 'customers']
struct Customer {
	id        int @[primary; serial] // a field named `id` of integer type must be the first field
	name      string
	nr_orders int
	country   ?string
}

db := sqlite.connect('customers.db')!

// You can create tables from your struct declarations. For example the next query will issue SQL similar to this:
// CREATE TABLE IF NOT EXISTS `Customer` (
//      `id` INTEGER PRIMARY KEY,
//      `name` TEXT NOT NULL,
//      `nr_orders` INTEGER NOT NULL,
//      `country` TEXT
// )
sql db {
	create table Customer
}!

// insert a new customer:
new_customer := Customer{
	name:      'Bob'
	country:   'uk'
	nr_orders: 10
}
sql db {
	insert new_customer into Customer
}!

us_customer := Customer{
	name:      'Martin'
	country:   'us'
	nr_orders: 5
}
sql db {
	insert us_customer into Customer
}!

none_country_customer := Customer{
	name:      'Dennis'
	country:   none
	nr_orders: 2
}
sql db {
	insert none_country_customer into Customer
}!

// update a customer:
sql db {
	update Customer set nr_orders = nr_orders + 1 where name == 'Bob'
}!

// select count(*) from customers
nr_customers := sql db {
	select count from Customer
}!
println('number of all customers: ${nr_customers}')

// V's syntax can be used to build queries:
uk_customers := sql db {
	select from Customer where country == 'uk' && nr_orders > 0 order by id desc limit 10
}!
println('We found a total of ${uk_customers.len} customers matching the query.')
for c in uk_customers {
	println('customer: ${c.id}, ${c.name}, ${c.country}, ${c.nr_orders}')
}

// You can select just the fields you need. The result still has type `[]Customer`,
// and non-selected fields keep their zero values.
partial_customers := sql db {
	select id, name from Customer where nr_orders > 0
}!
println(partial_customers)

none_country_customers := sql db {
	select from Customer where country is none
}!
println('We found a total of ${none_country_customers.len} customers, with no country set.')
for c in none_country_customers {
	println('customer: ${c.id}, ${c.name}, ${c.country}, ${c.nr_orders}')
}

// delete a customer
sql db {
	delete from Customer where name == 'Bob'
}!
```

For more examples and the docs, see [vlib/orm](https://github.com/vlang/v/tree/master/vlib/orm).

### Checking ORM code against a database schema

The compiler checks `sql db { ... }` statements against the V structs they name. To
also check them against the database itself, pass a schema snapshot with
`-orm-schema`:

```sh
v orm dump --sqlite mydb.sqlite -o orm-schema.txt
v -orm-schema orm-schema.txt app.v
```

`v orm dump` reads the tables, columns, nullability and keys of a SQLite
database. The `db.pg` and `db.mysql` drivers expose the same `schema_snapshot()`
method, so a short program can dump their schemas too.

With `-orm-schema`, the compiler reports a table or column that the model uses
but the database does not have, and warns when a nullable column maps to a
non-option field (its NULL value is silently dropped) or when a column type does
not match the V field type. `v orm check --sqlite mydb.sqlite -check app.v`
dumps the schema and runs the compiler in one step. Keep the snapshot in the
repository and refresh it when migrations change.

### Database migrations

`orm.migration` applies versioned schema changes against any driver that
provides `execute(query string) ![]orm.Row`, recording applied versions in a
`schema_migrations` table. Application migrations live in `db/migrations` and
export a generic `migration_<version>_<name>[T]()` function, so one file works
with any database type `T`.

```sh
v orm migrate create create_users
v orm migrate up
v orm migrate status
v orm migrate down 1
```

`create` writes a timestamped skeleton and refreshes the generated
`db/migrations/registry.v` list (`migrations.all[T]()`). `up`, `down` and
`status` delegate to a project `db/migrate.vsh` entry point that connects to
the database and calls `orm.migration`, so the CLI never guesses a connection
URL. See the
[orm.migration README](https://github.com/vlang/v/tree/master/vlib/orm/migration)
for the file and hook templates.

### Troubleshooting compilation problems with SQLite

On **any platform** (Windows, Linux, macOS), you can run:

`v vlib/db/sqlite/install_thirdparty_sqlite.vsh`

This downloads the SQLite amalgamation source and places it in
`v/thirdparty/sqlite`. V will then compile it automatically
during your build.

On **Linux**, you can also install the system development package
instead:

- Debian/Ubuntu: `sudo apt install -y libsqlite3-dev`
- Fedora/RHEL: `sudo dnf -y install sqlite-devel`
- Arch: `sudo pacman -S sqlite`

### Interactive SQLite CLI

V includes a built-in SQLite CLI (`v sqlite`) as a V-native
replacement for `sqlite3`:

```sh
v sqlite mydb.db
```

It provides a full readline REPL with history and tab completion,
9 output modes, `.dump`, `.import`/`.export`, `.backup`, session
control, and schema tools. Run `.help` inside the REPL for the
full command list.

### Convenience Methods

The `db.sqlite` module includes helper methods for common queries:

```v ignore
db.tables()!         // list all user table names
db.columns('users')! // column names for a table
db.schema('users')!  // CREATE statement(s)
db.db_size()!        // file size in bytes
db.to_bytes()!       // serialize the main database to a byte image
```

A database can also be reopened from such a byte image with
`sqlite.connect_from_bytes(bytes)`, which returns a writable in-memory
database owning a copy of the image; no database file is needed.

### Using the `sqlite` VPM package
V also maintains the [`sqlite`](https://vpm.vlang.io/packages/sqlite) VPM package.
It wraps an SQLite amalgamation, but otherwise has the same API as `db.sqlite`.

Its benefit is that you do not need to install a separate system-level SQLite package or
library on your system, which can be harder on Windows or musl-based systems.
Its downside is that it can make compilation a bit slower, since it compiles SQLite from C
in addition to your own code.

To install it, run:
```sh
v install sqlite
```
Then, in your code, use this:
```v ignore
import sqlite
```
instead of:
```v ignore
import db.sqlite
```

## Dependency Injection

V ships a small dependency injection and service container in the `di`
module, inspired by NestJS and Go's Fx/Dig/Wire. Services are registered
by type or by named token, wired with `@[inject]` field attributes, and
resolved with singleton, transient or request lifetimes, plus optional
lifecycle hooks:

```v
import di

struct Logger {
pub mut:
	prefix string = 'app'
}

struct UserService {
pub mut:
	logger &Logger @[inject]
}

fn main() {
	mut c := di.new_container()
	c.register[Logger](.singleton)!
	c.register[UserService](.singleton)!
	svc := c.resolve[UserService]()!
	println(svc.logger.prefix) // app
	c.dispose()!
}
```

`register[T](lifetime)` registers `T` under its type name, derived with
comptime metadata instead of runtime reflection. `register_named[T]`,
`register_factory` and `use_instance` cover named bindings, manual
factories and pre-built values such as test doubles.

Typed registrations check the requested type before resolving or injecting a service.
A type mismatch returns an error even for optional fields. With raw factories or
`use_instance`, the caller must supply a pointer to the exact type that consumers expect.

`@[inject]` resolves by field type name, `@[inject: 'token']` resolves
by named token, while `@[inject: optional]` and `?&T` fields tolerate a
missing provider. Only `&T` and `?&T` fields can be auto-wired.
Interface fields cannot be rebuilt from a `voidptr`, so `inject` reports
a guidance error for them; wire interfaces with an explicit factory:

```v oksyntax
c.register_factory('ctrl', .singleton, fn (mut cc di.Container) !voidptr {
	mut ctrl := &Ctrl{}
	ctrl.repo = cc.resolve_by_token[SqlRepo]('repo')!
	return voidptr(ctrl)
})!
```

Lifetimes:

- `singleton`: one instance per container, shared with child scopes.
- `transient`: a new instance on every resolve, never cached.
- `request`: cached per scope (see below); behaves as transient on the root.

`register[T]` also detects lifecycle interfaces with comptime checks:
`on_init` runs after injection, `on_start` runs in `Container.start`,
and `on_stop` runs in `Container.dispose` in reverse creation order:

```v oksyntax
pub interface Initializable {
mut:
	on_init() !
}
```

Related services can be grouped into modules with visible exports and
declared imports, then merged into one root container:

```v oksyntax
import di

mut users := di.new_module('users')
users.provide[UserService](.singleton)!
users.export('UserService')!
mut app := di.new_module('app')
app.import_module('users')
mut c := di.build_container([users, app])!
```

A resolution stack tracks the active chain, so dependency cycles fail
with the full chain, e.g.
`di: circular dependency detected: CycleA -> CycleB -> CycleA`.

### Request scopes and veb

`create_scope` returns a child container: singletons are shared with the
parent, `request` instances are cached per scope, transients are never
cached. A web server creates one scope per request, resolves its
controllers from it, and disposes it afterwards. See `examples/veb/di/`
for a runnable app:

```v oksyntax
mut scope := app.container.create_scope()
defer {
	scope.dispose() or {}
}
mut svc := scope.resolve[UserService]()!
```

`Container` performs no internal locking, so warm up singletons with
`container.start()` before serving: handlers then only read the shared
container, while `request` instances live and die inside their own scope.
The full module documentation lives in `vlib/di/README.md`.

## Writing Documentation

The way it works is very similar to Go. It's very simple: there's no need to
write documentation separately for your code,
vdoc will generate it from docstrings in the source code.

Documentation for each function/type/const must be placed right before the declaration:

```v
// clearall clears all bits in the array
fn clearall() {
}
```

The comment must start with the name of the definition.

Sometimes one line isn't enough to explain what a function does, in that case comments should
span to the documented function using single line comments:

```v
// copy_all recursively copies all elements of the array by their value,
// if `dupes` is false all duplicate values are eliminated in the process.
fn copy_all(dupes bool) {
	// ...
}
```

By convention it is preferred that comments are written in *present tense*.

An overview of the module must be placed in the first comment right after the module's name.

To generate documentation use vdoc, for example `v doc net.http`.

The ANSI and HTML formats highlight enum values, attributes, map types, compile-time keywords,
and string interpolation format specifications.

### Newlines in Documentation Comments

Comments spanning multiple lines are merged together using spaces, unless

- the line is empty
- the line is purely of at least 3 of `-`, `=`, `_`, `*`, `~` (horizontal rule)
- the line starts with at least one `#` followed by a space (header)
- the line starts and ends with a `|` (table)
- the line starts with `- ` (list)

## Tools

### v fmt

You don't need to worry about formatting your code or setting style guidelines.
`v fmt` takes care of that:

```shell
v fmt file.v
```

It's recommended to set up your editor, so that `v fmt -w` runs on every save.
A vfmt run is usually pretty cheap (takes <30ms).

Always run `v fmt -w file.v` before pushing your code.

Formatting checks accept both LF and CRLF line endings. When rewriting a file with
consistent CRLF line endings, `v fmt -w` preserves that style.

The formatter checks syntax without requiring the code to pass semantic checks.
For example, it preserves closure captures and loop binder mutability while you edit
incomplete code.

Adjacent struct fields align their inline attributes, including fields with default values.
Mixed volatile and non-volatile fields account for the width of the `volatile ` prefix.
The alignment accounts for the type, the ` = ` separator, and the default value:

```v
struct SearchOptions {
	quiet bool      @[long: quiet; short: q]
	thold f64 = 0.9 @[long: thold; short: t]
	query string    @[tail]
}
```

Fields written on one line with semicolons retain their attribute alignment after formatting.
An attributed default that spans several lines separates the attribute alignment groups around it.
Comments between a default value and its attributes stay with that field, after its attributes.
Deferred inline comments align with neighboring trailing field comments on the first pass.
Fields following a multiline attributed default start a fresh trailing comment alignment group.
Comments inside a default expression remain inside that expression.

Backend options before `fmt`, such as `v -b arm64 fmt file.v`, or in `VFLAGS` are honored.
The `arm64` and `eval` backends use the same source formatting rules as `c`.

A function, loop, `if` branch or `match` branch whose body is a single statement
stays on one line when you write it that way and it fits in 100 columns:

```v
struct Point {
	x int
	y int
}

fn (p Point) sum() int { return p.x + p.y }

fn first_positive(a []int) int {
	for x in a { if x > 0 { return x } }
	return 0
}
```

A comment after a compact `match` branch's closing brace stays with that branch,
including the final `else` branch.

During the formatter transition, `v fmt -verify` and `v fmt -c` accept
files matching either current or legacy vfmt output. `v fmt -w` uses current formatting,
so it may rewrite a file accepted by either check mode.

#### Disabling the formatting locally

To disable formatting for a block of code, wrap it with `// vfmt off` and
`// vfmt on` comments.

These directives retain their source order relative to struct field attributes.
Attribute groups that cross a directive boundary retain the affected field's source text.
This preservation also applies to the first field in a struct.
Compile-time members also provide source boundaries for following field attributes.
Header line comments stay on separate lines from preserved body text.
CRLF line endings in preserved field prefixes are normalized to LF.
A completed directive region before an attribute leaves the enabled field subject to formatting.

```bash
// Not affected by fmt
// vfmt off

... your code here ...

// vfmt on

// Affected by fmt
... your code here ...
```

### Git pre-commit hook

`v git-fmt-hook install`, run inside a Git repository, installs a pre-commit
hook that runs `v fmt -w` on the staged V files before every commit, so
unformatted code never reaches the remote:

```shell
cd my-project
v git-fmt-hook install
```

`v git-fmt-hook status` reports whether the hook is installed and current,
and `v git-fmt-hook remove` removes it. Pass `--no-verify` to `git commit`
to skip the hook for a single commit. Set
`git config --bool --add hooks.stopCommitOfNonVfmtedVFiles true` to make the
hook reject unformatted files instead of formatting them.

On Windows the hook runs under Git Bash, MSYS2 or Cygwin, which resolve `v`
through `env`. That only works if `v` is visible there: after `v symlink`,
a native symlink covers all shells, and where only the `v.bat` fallback can
be created, a POSIX shell shim is installed next to it for the same purpose.
The shim preserves arguments and treats spaces, dollar signs, backticks, and apostrophes
in the compiler's path literally.
If the hook fails with `env: 'v': No such file or directory`, re-run
`v symlink` with a current V and restart the shell.

### v mcp

`v mcp` runs a [Model Context Protocol](https://modelcontextprotocol.io) server
that gives a coding agent the V compiler's own view of a project: what the code
declares, what does not compile, what a symbol refers to, and the bundled skills
that describe the language.

```shell
v mcp serve                          # over stdio, which is what an MCP client launches
v mcp serve --http 127.0.0.1:0       # over Streamable HTTP
v mcp serve --root DIR               # resolve relative paths against DIR
v mcp serve --read-only              # register no tool that writes a file
v mcp serve --resource 'v://docs/*'  # select built-in resources by URI glob
v mcp serve --docs 'docs/**/*.md'    # expose workspace files under v://project/
v mcp serve --no-resources           # publish no document resources
v mcp tools                          # list the tools, with what each one answers
```

Resources are selected separately from tools. By default the server publishes
`v://version`, every `v://help/<topic>` page and `v://docs/language`;
`--resource SPEC` (repeatable) selects them with a URI glob, and `all` or `none`
select everything or nothing. `--no-resources` is `--resource none`.
`--docs SPEC` exposes workspace files under `v://project/<relative-path>` and is
opt-in. An unmatched `--resource` pattern stops startup; an unmatched `--docs`
spec only warns on stderr.

The server is not a separate index. It calls the V parser, checker and formatter
in process, so it answers correctly about code that does not compile yet. Only the
tools that genuinely compile or run something start the compiler.

The tools fall into groups:

- Project: `v_project_info`, `v_modules`, `v_files`.
- Code: `v_ast`, `v_symbols`, `v_symbol_at`, `v_references`, `v_stdlib_doc`.
- Checking: `v_check`, `v_test_run`, `v_doctor`, `v_veb_routes`, `v_skills`.
- Running: `v_run`, `v_eval`.
- Editing: `v_edit_replace`, `v_rename_symbol`, `v_format`.

The editing tools default to reporting a plan rather than writing:
`v_rename_symbol` and `v_format` are dry runs unless told otherwise, and
`v_edit_replace` requires the caller to pass back the text it expects to find, so
it refuses to write over a concurrent change. `--read-only` does not register them
at all.

Symbol renames include named struct initializer keys and preserve the `@` prefix
on escaped method calls. Formatting refuses source with parser errors and preserves
the original file.

To use it from an MCP client, point the client at the command:

```json
{
  "mcpServers": {
    "v": { "command": "v", "args": ["mcp", "serve"] }
  }
}
```

The server also publishes its model instructions, which describe the order to call
the tools in. Print them with `v mcp serve --instructions`.

### v skills

`v skills` installs the agent skills that ship with the compiler. A skill is a
directory with a `SKILL.md` entry point, the layout coding agents already read.

```shell
v skills list                    # the bundled catalog, and where each one stands
v skills add v-mcp               # install into .agents/skills/ of this project
v skills add v-mcp --global      # install into ~/.agents/skills for this user
v skills remove v-mcp            # uninstall
v skills path v-mcp              # where a skill is installed
v skills update                  # refresh unchanged installs from newer bundles
```

A project install is committed and shared with the team; a `--global` install
applies to every project on the machine. Installing a skill that is already there
is skipped rather than overwritten, so a local edit survives; `--force` restores
the bundled copy. `v skills list` marks unchanged installations from older bundles
as `stale`, and locally edited or unrecorded installations as `edited or unrecorded`.
Each status names the update command for that scope; global installations need
`v skills update --global`. A deleted installed file also counts as a local edit.

`v skills update` uses the recorded installation digest to refresh unchanged skills
from newer bundles. Locally edited or unrecorded installations are held back unless
`--force` is passed; unreadable files are treated as unknown and held back too.
Use `--dry-run` to preview updates. The provenance file `origin.json` must be a regular
file: installation refuses symlinks and other file types before replacing skill content.
`v.skills.content_digest` returns an error if any requested file cannot be read.

Installation stages all bundled files in a sibling directory before replacing an
existing skill. A staging failure preserves the installed copy; a failed replacement
attempt restores the previous directory. Existing files at the skill destination are
refused, including with `--force`.

The `v.skills.refresh_candidates` API returns separate lists of safe refreshes
and installations held back for local changes or missing provenance. The
`out_of_date` API only compares content and cannot distinguish these cases.

Skill names must contain only lowercase letters, digits and single hyphens, and
must match the bundled name. Installation stays within an immediate child of the
skills directory, including with `--force`; bundled file paths cannot escape that
skill and must refer to regular files. The `v-workflow` check script exits with a
nonzero status when any compilation, formatting or vet check fails. The bundled
`v-testing` runner uses the normal child reporter while preserving other `VFLAGS`
options, and treats an empty test selection as a failure.

The skills are read from the source tree at run time rather than embedded into the
binary, so a skill can be reviewed and diffed in the repository and adding one
needs no rebuild.

### v clean

A V build writes its executable next to the sources it was built from, named
after them. That is convenient for `v run file.v` and awkward for a project you
have been building in place, because the binaries pile up beside the code and
nothing else in the toolchain tracks them.

`v clean` removes the executables a default build would produce for the paths
you name:

```shell
v clean                 # the current directory
v clean ./cmd/mytool    # one project folder
v clean hello.v         # one source file
```

For a directory, `v clean` looks for the directory name. For a `.v` file, it uses the
file name without the extension. It does not look for a fallback `.out` suffix when
a child directory shares the project name. For a typical `v .` build, run `v clean .`
to remove the binary:

```shell
$ v clean .
removed `/home/me/mytool/mytool`
```

Anything else in the directory is left alone. `v clean` removes the one name
the compiler itself would have written and nothing more, so a stray executable
or a source file survives it.

Use `-n` to see what it would do first, and `-x` to have it print each removal
as a command:

```shell
$ v clean -n .
rm /home/me/mytool/mytool
```

A path whose executable name cannot be worked out with certainty is refused
instead of guessed, and the command exits 1, which matters because this command
deletes files.

`v clean` does not touch the build cache. That is `v wipe-cache`, kept separate
because it affects every project on the machine rather than the ones named
here.

### v env

`v env` prints the environment variables that steer the V compiler and its
tools. Every setting is reported on its own `NAME="value"` line, which makes
the output easy to read in a script:

```shell
v env
```

```
VEXE="/home/me/v/v"
VROOT="/home/me/v"
VOS="linux"
VARCH="amd64"
VVERSION="V 0.5.2 8e2b0f4c1a"
VMODULES="/home/me/.vmodules"
VTMP="/tmp/v_1000"
VFLAGS=""
CFLAGS=""
LDFLAGS=""
...
```

A variable that is not set reports the value V would use anyway, so `VMODULES`
and `VTMP` show their default paths instead of an empty string. That makes
`v env` the place to look when a build picks up a setting you did not expect,
or when you want to know which folder V writes temporary files to.

Ask for one setting to get just its value, with no quoting and no other lines,
which is what a shell substitution wants:

```shell
# install a module without hardcoding where that is
v install --path "$(v env VMODULES)"
```

Use `-json` to get the same values as a JSON object:

```shell
v env -json
```

`v env NAME` fails with an error naming the known settings if the name is not
one of them. For a bug report, use `v doctor` instead: it also shows compiler
versions, git state and C toolchain details.

C compiler failures are reported locally. To send a report with the primary
C diagnostic and toolchain metadata, set `V_C_ERROR_BUG_REPORT_URL` to a report
endpoint. `V_C_ERROR_BUG_REPORT_DISABLED=1` disables sending even when a URL is set.

If the only C compiler errors are missing headers ending in `.h`, `.hh`, `.hpp` or `.hxx`,
V prints a local dependency hint and skips reporting even when a URL is configured.
Install the development files that provide the named headers or correct your C compiler's
include path. The build still fails.

On Windows, V disables system loader dialogs for its child processes. A tool with a missing DLL
can therefore fail without blocking commands such as `v doctor` on a popup. The tool's exit status
is still reported normally; install or repair its dependencies to make it usable.

Note that `VOSARGS` replaces the whole command line of every `v` invocation, so
exporting it in a shell makes each later `v` call ignore its own arguments.

### v shader

You can use GPU shaders with V graphical apps. You write your shaders in an
[annotated GLSL dialect](https://github.com/vlang/v/blob/master/examples/sokol/02_cubes_glsl/cube_glsl.glsl)
and use `v shader` to compile them for all supported target platforms.

```shell
v shader /path/to/project/dir/or/file.v
```

Currently you need to
[include a header and declare a glue function](https://github.com/vlang/v/blob/master/examples/sokol/02_cubes_glsl/cube_glsl.v#L25-L28)
before using the shader in your code.

### v tool

VPM installs modules rather than binaries, so a CLI tool written in V has to be
run by path today: `v run ~/.vmodules/mytool`, or `v run ../mytool` for a checkout
beside the project. Both need a path you have to know and keep correct.

`v tool NAME` resolves `NAME` the way an import would, then builds and runs that module:

```shell
$ v tool greet
hello from the tool
```

Because it reuses the compiler's own module lookup, that finds a tool installed
with `v install` and equally a tool you have a checkout of next to the project,
without either path being written down anywhere.

With no argument, `v tool` lists the tool modules of the project and of the
global module folders, so the names do not have to be remembered:

```shell
$ v tool
myproject
mytool
```

A module is a tool when its root holds a `main.v`. A library module asked for
by name is refused rather than attempted, and a name that resolves to nothing is an
error.

Running a tool builds and starts the module, which means running code from a
module in the module search path. That is the same trust that `v install` already
places in a module you chose to install, but it is worth knowing before running a
name you did not install yourself.

### v unsafe-report

`v unsafe-report PATH...` counts the unsafe and C-interop surface of V sources,
per file and in total: `unsafe` blocks and functions, `C.` calls, `asm`
statements, `@[direct_array_access]` attributes, and `#include`/`#flag`/
`#pkgconfig` directives.

```shell
$ v unsafe-report vlib/v
unsafe surface report: 5631 file(s) scanned, 1003 with findings
...
```

Paths can be files or directories; directories are searched recursively for
`.v` and `.vsh` files, and hidden directories are skipped. The counts are
lexical, taken from the token stream, so the report also works on code that
does not compile. `-j` prints JSON, and `-f` exits with code 1 when anything is
reported, which is what a CI check wants. `-m N` caps the total number of
findings, and `-d unsafe,ffi,asm,daa,include` keeps the chosen categories at
zero; both exit with code 1 when violated. The report points a reviewer at the
files worth reading; it is not a proof that they are safe.

### Call tracing

Use `v -trace-calls run file.v` to print function entries to standard error.
`-trace-fns 'main.*'` restricts tracing to matching functions or modules.
Mark a function or method with `@[no_trace]` to omit its entry even when explicitly selected.
The attribute takes no arguments and does not change tracing of its callees, profiling, or coverage.
Low-level functions called by the tracing runtime must also exclude tracing to avoid recursion.
The runtime suppresses recursive entries while formatting its own output on targets with native
thread-local support, and preserves native errno across trace output, including write failures.

### Profiling

V has good support for profiling your programs: `v -profile profile.txt run file.v`.
That will produce a `profile.txt` file when the program exits, which you can then
analyze. If the output file is omitted, as in `v -profile run file.v`, the report
is written to standard output. `-prof` is an alias for `-profile`.

The compiler supports profiling with its C backend. Other backends reject
`-profile`. It also supports these compatibility selection options:

- `-profile-fns name1,name2` profiles only the named functions and functions
  called from them. Use the function names shown in profile output, such as
  `main__work`.
- `-profile-no-inline` omits functions marked `@[inline]` from the report.
- `-d no_profile_startup` excludes calls made during module initialization.

Use the selection options together with `-profile`.

Mark a function or method with `@[no_profile]` to omit its profiling instrumentation.
This also applies when `-profile-fns` names the function explicitly. Its callees retain their
normal profiling behavior: the attribute is not transitive. Low-level clock helpers used by the
profiler must all carry this attribute to avoid recursively reading the profiling clock.
The attribute takes no arguments and has no effect when profiling is disabled.

The generated profile file has lines with 5 columns:

1. How many times a function was called.
2. How much time in total a function took (in ms).
3. How much time a function took (in ms), on its own, without the calls inside it.
   Its nesting measurements use thread-local state when tcc is not used, but the aggregate
   counters remain unsynchronized, so multithreaded results are approximate.
4. How much time on average, a call to a function took (in ns).
5. The name of the v function.

You can sort on column 3 (exclusive time per function) using:
`sort -n -k3 profile.txt | tail`

You can also use stopwatches to measure just portions of your code explicitly:

```v
import time

fn main() {
	sw := time.new_stopwatch()
	println('Hello world')
	println('Greeting the world took: ${sw.elapsed().nanoseconds()}ns')
}
```

#### Profiling the compiler

The compiler is a V program too, so `-profile` works on it. `-profile` instruments the program that
is being *built*, and the report is written when that program exits. To profile the compiler, build
an instrumented copy of it under another name, and then use that copy to compile something:

```shell
v -cc gcc -profile compiler_profile.txt -o vprof cmd/v
./vprof -o v2 cmd/v
```

`compiler_profile.txt` is written when `./vprof` exits. Compiling the compiler itself, as above, is
a good workload, but any program works.

Do not use `v -profile compiler_profile.txt self` for this. `v self` replaces your `v` with the
instrumented build, and from then on every `v` command, even `v version`, rewrites the profile
file.

The compiler runs several of its stages on multiple threads, so build the instrumented copy with a
C compiler other than tcc, such as `-cc gcc` (used above) or `-cc clang`. With those, the profiler
measures the time a function took on its own (the third column) separately for each thread. With
tcc that measurement is shared by all threads, and the column then contains wrong values, including
negative ones. Whatever the C compiler is, the counters themselves are plain variables that are not
synchronized between threads, so the numbers for functions that several threads call at the same
time are approximate.

Some tips for reading the report of the compiler:

- Run `v -show-timings` on the same input first. It prints the time of each compiler stage, such as
  parse, check, transform, cgen and the C compiler, and the total, which tells you where to look.
- Functions where worker threads wait while they have nothing to do, such as
  `sync__Semaphore__wait` and `sync__Semaphore__timed_wait`, can rank high when you sort on the
  third column. That is idle time, not work.
- Every profiled call reads the clock twice, so for very short functions the numbers are mostly the
  cost of profiling.
- Compare profiles with the same input, compiler flags and C compiler. Read total time, call count
  and average time per call together: reducing the number of calls can itself be an optimization,
  which an average alone would miss. Unsynchronized counters limit comparisons of multithreaded
  code; use a matched benchmark to verify performance changes.

## Package management

A V *module* is a single folder with .v files inside. A V *package* can
contain one or more V modules. A V *package* should have a `v.mod` file
at its top folder, describing the contents of the package.

That `v.mod` file is also the package's relative module anchor. When V
compiles a file beside or below it, imports are resolved relative to the
folder containing `v.mod`.

V packages are installed normally in your `~/.vmodules` folder. That
location can be overridden by setting the env variable `VMODULES`.

`v install --local` installs into the project's own lookup root instead, i.e.
the folder holding its `v.mod`, so the package lands beside the project's own
modules and is imported by its name just like they are. That root is shared with
the modules the project writes itself, so VPM keeps a record of what it installed
there and only updates or removes those. A package an older V installed into the
project's `modules/` directory has no such record; after moving it up beside the
`v.mod`, `v install --local --adopt <module>` tells VPM it is one of its own.

### Package names and import paths

A package name can contain characters that are not valid in a V import
path, for example `-` or uppercase letters. Such names are normalized
when the package is installed: `-` becomes `_` and the name is
lowercased. A package named `my-mod` is therefore installed as
`~/.vmodules/my_mod` and imported with `import my_mod`. The same applies
to the publisher part of a VPM package name, so `Some-Publisher.repo` is
installed as `~/.vmodules/some_publisher/repo` and imported with
`import some_publisher.repo`.

`v install` prints a warning with the resulting import prefix whenever it
has to normalize a name. A package may contain only nested modules, so append
the nested module path when needed (for example, `import my_mod.json`). If you
publish a package, prefer a `name` in `v.mod` that is already a valid import
path.

### v mod why

A V project declares its dependencies by hand in the `dependencies` field of its
`v.mod`, and the compiler resolves imports against the module search path: the
project folder, `vlib`, and the global module folders. Nothing records which of
those a build actually reaches, so a `v.mod` quietly collects modules that no
longer have anything to do with the code.

`v mod why` answers that question. It prints the shortest chain of imports that brings a
module into the build, one module per line, starting at the project itself:

```shell
$ v mod why lib.http
app
app.net
lib
lib.http
```

Read from the bottom up, that chain says: the project imports `app.net`, which
imports `lib`, which imports `lib.http`. So if you want to know what breaks when
`lib.http` changes, you can see exactly what pulls it in.

The case worth acting on is a module that is installed but that nothing imports,
which `v mod why` words differently, the same way `go mod why` does:

```shell
$ v mod why oldlib
(main module does not need module `oldlib`)
```

A module that cannot be found in the module search path at all is an error, and
points at `v install`.

`v mod why` has to run inside a project folder, since it needs a `v.mod` in the
current directory or one of its parents. For the whole compiler environment
rather than just this project's modules, use `v doctor`. To install or remove a
module, use `v install` and `v remove`.

One limitation worth stating: `v mod why` reads the imports from the source
files of the project and of every module it reaches, rather than from the
compiler's own resolved build list. That is what lets it work without a build,
but it also means a file that a build constraint excludes can still contribute an
import edge. In practice that can only add a path to a chain, never remove a
real one.

### Package commands

You can use the V frontend to do package operations, just like you can
use it for compiling code, formatting code, vetting code etc.

```powershell
v [package_command] [param]
```

where a package command can be one of:

```
   install           Install a package from VPM.
   remove            Remove a package that was installed from VPM.
   search            Search for a package from VPM.
   update            Update an installed package from VPM.
   upgrade           Upgrade all the outdated packages.
   list              List all installed packages.
   outdated          Show installed packages that need updates.
```

You can install packages already created by someone else with [VPM](https://vpm.vlang.io/):

```powershell
v install [package]
```

**Example:**

```powershell
v install ui
```

Packages can be installed directly from git or mercurial repositories.

```powershell
v install [--once] [--git|--hg] [url]
```

**Example:**

```powershell
v install --git https://github.com/vlang/markdown
```

Sometimes you may want to install the dependencies **ONLY** if those are not installed:

```
v install --once [package]
```

Removing a package with v:

```powershell
v remove [package]
```

**Example:**

```powershell
v remove ui
```

Updating an installed package from [VPM](https://vpm.vlang.io/):

```powershell
v update [package]
```

**Example:**

```powershell
v update ui
```

Or you can update all your packages:

```powershell
v update
```

To see all the packages you have installed, you can use:

```powershell
v list
```

**Example:**

```powershell
> v list
Installed packages:
  markdown
  ui
```

To see all the packages that need updates:

```powershell
v outdated
```

**Example:**

```powershell
> v outdated
Package are up to date.
```

### Resolving package versions

Dependencies can use semantic version ranges, for example `vsl@^0.1.47` or
`nedpals.args@>=0.4.0 <0.6.0`. VPM selects tagged releases satisfying all requirements
for a repository and backtracks to older releases if their dependencies conflict.
Unchanged projects prefer locked commits. `v install --frozen` uses the lock without
writing it. Failed resolution reports the requirement chains before installing anything.

In projects using ranges, `v update` resolves within existing constraints.
`v update -p PACKAGE --precise REF` chooses one exact ref while checking every constraint.
`v update --latest` widens direct requirements to caret constraints for the newest resolvable
stable releases and rewrites `v.mod`. Other locked packages are preferred during targeted updates.
Bare-only projects retain default-branch installs and branch-based updates.

`v why PACKAGE` annotates each parent's version constraint; `v mod graph` prints versioned
manifest dependency edges. Both work offline. `v outdated` reports Current, Upgradable,
Resolvable and Latest for constrained projects: the installed version, the newest tag allowed
by the installed graph, a fresh complete resolution, and the newest stable tag respectively.
See [the VPM guide](../cmd/tools/vpm/README.md) for details.

### Locking dependency revisions

When `v install` resolves the dependencies of a project, i.e. when it runs
without packages in a folder holding a `v.mod`, or with `--local`, it records
what it installed in a `v.mod.lock` file next to that `v.mod`. Commit that file,
so that everyone working on the project, and its CI, builds against the same
sources. A plain `v install [package]` installs globally, and records nothing.
For each dependency, the lockfile records:

- `requested`: the dependency string as written in `v.mod`, e.g. `vsl@v0.1.50`
- `resolved`: the requested tag, or otherwise a pseudo-version made of the
  commit time and the short SHA, like `v0.0.0-20240102150405-0123456789ab`
- `revision`: the full SHA of the installed commit
- `url`: the source the package was cloned from
- `hash`: the SHA256 of the content of the package, without VCS metadata

Without a lock entry, `v install` updates an already installed dependency to its
latest revision. With one, it installs the locked revision instead, and puts an
installed checkout that moved away from it back on the lock, fetching the
revision first when needed. A dependency whose string in `v.mod`, or whose
source, no longer matches its entry is resolved anew, and its entry is replaced.
`v install --locked` fails instead of resolving anything anew, e.g. to check in
CI that the lockfile is complete and up to date.

`v install` also fails when the files of an installed dependency do not match the
recorded `hash`, even if its checkout is at the locked revision. Run `v install -f`
in the project directory to replace it with the locked content.

To move a locked dependency forward, run `v update [package]` or `v upgrade`
inside the project: the installed checkout moves to the latest revision of the
default branch of its source, and its lock entry is rewritten. Dependencies
requested at a tag stay at that tag. `v remove [package]` drops the entry of the
package from the lockfile.

Note that the global `VMODULES` folder holds a single checkout of each package,
shared by all projects. `v install` in a project switches the checkouts of its
dependencies to the revisions in its lockfile, and `v install` in another
project that locks other revisions of the same packages switches them back. Use
`v install --local` to give a project checkouts of its own.

### Publish package

1. Put a `v.mod` file inside the toplevel folder of your package (if you
   created your package with the command `v new mypackage` or `v init`
   you already have a `v.mod` file).

   ```sh
   v new mypackage
   Input your project description: My nice package.
   Input your project version: (0.0.0) 0.0.1
   Input your project license: (MIT)
   Initialising ...
   Complete!
   ```

   The prompts above appear only when running in a terminal; with a non-terminal
   stdin the defaults are used instead (see [Getting started](#getting-started)).

   Example `v.mod`:
   ```v ignore
   Module {
       name: 'mypackage'
       base_url: 'src'
       description: 'My nice package.'
       version: '0.0.1'
       license: 'MIT'
       dependencies: []
   }
   ```

   `base_url` is optional. When set, V resolves the package sources relative to
   that folder, next to the `v.mod` file.

   Prefer a string list for `dependencies`, such as `['ui', 'nedpals.args']`.
   Legacy entries such as `[ui: 0.1]`, `['ui': '0.1']`, and `[ui]` are also
   accepted for compatibility. Only the dependency names are retained; legacy
   version values are ignored.

   Minimal file structure:
   ```
   v.mod
   mypackage.v
   ```

   You can also add `subdirs: ['internal']` to `v.mod` to compile files from
   selected subdirectories as part of the same module. These paths are relative
   to the module source root, and files there should declare the same
   `module mypackage`. `v doc` documents them as part of that module too.
   Tests in these subdirectories can use sources from the module root and its other
   declared subdirectories, even if their own directory contains only test files.
   Each test file runs independently; other test files are not included as support sources.
   `v doc -m` also discovers modules whose sources are all in external `subdirs`.
   HTML source links use the common root of the nearest manifest and its declared
   source directories, including external `subdirs` and the `base_url` source folder.
   An unrelated enclosing Git checkout does not override this root. Without a
   manifest, a discovered Git root is used instead.

   `backend: 'fastc'` makes the project build with the [FastC backend](fastc.md)
   by default. It applies to every build, run, and test whose input file or
   folder belongs to that `v.mod`, the same as passing `-b fastc`, except that
   only a `-b` on the command line keeps the generated C as `<output>.c`. An explicit
   `-b` on the command line still wins, so `v -b c .` uses the C backend. Code
   given with `-e` or on standard input belongs to no project, and each target
   of `v test` uses the backend of its own `v.mod`. The accepted values are `c`,
   `fastc`, `arm64`, `amd64`, and `wasm`. The aliases `x64`, `x86_64`, and `x86-64`
   select `amd64`.

   The name of your package should be used with the `module` directive
   at the top of all files in your package. For `mypackage.v`:
   ```v
   module mypackage

   pub fn hello_world() {
       println('Hello World!')
   }
   ```

2. Create a git repository in the folder with the `v.mod` file
   (this is not required if you used `v new` or `v init`):
   ```sh
   git init
   git add .
   git commit -m "INIT"
   ````

3. Create a public repository on github.com.
4. Connect your local repository to the remote repository and push the changes.
5. Add your package to the public V package registry VPM:
   https://vpm.vlang.io/new

   You will have to login with your Github account to register the package.
   **Warning:** _Currently it is not possible to edit your entry after submitting.
   Check your package name and github url twice as this cannot be changed by you later._
6. The final package name is a combination of your github account and
   the package name you provided e.g. `mygithubname.mypackage`.

**Optional:** tag your V package with `vlang` and `vlang-package` on github.com
to allow for a better search experience.

# Advanced Topics

## Attributes

V has several attributes that modify the behavior of functions and structs.

`@[noalloc]` checks that a function's reachable code does not allocate, with an exception for
growing an existing mutable array parameter. `@[noalloc: strict]` also forbids that growth.
See [Allocation contracts](noalloc.md) for conservative checks and foreign function contracts.

FFI lifetime contracts (`@[nonnull]`, `@[noescape]`, `@[len_of]`, `@[returns_owned]`,
`@[returns_borrowed]`) declare pointer, length, and ownership expectations for foreign
and V functions. Schemas are validated and call sites are checked where arguments are
statically known. See [FFI lifetime contracts](ffi_lifetime.md).

`@[nosuspend]` checks that a function's reachable code does not suspend: no `spawn`, channel
operations, `select`, `lock`, or blocking calls such as `time.sleep` and `sync` waits.
See [Suspension contracts](nosuspend.md) for conservative checks and foreign function contracts.

An attribute is a compiler instruction specified inside `[]` right before a
function/struct/enum declaration and applies only to the following declaration.
Attributes with arguments support both `name: value` and call-style `name(value)` syntax.
Call-style attributes can also use named arguments.

On struct fields and enum values, `v fmt` preserves call-style attributes such as
`@[json(name: 'user_name')]`, even when the attribute has no schema. If the input already uses
separate attributes such as `@[json; json_name: 'user_name']`, the formatter keeps them separate.

The C backend emits `@[_constructor]` and `@[_destructor]` as GNU function attributes before the
function declarator, so definitions compile with GCC and Clang. When supported by the C compiler,
these hooks run before `main` and after it returns. They must not depend on V's runtime being
initialized. Both are builtin attributes and require no user-defined attribute schema.
MSVC ignores these attributes.

A flag enum's `all(mask)` evaluates the mask once and checks that every bit of the mask is set.

```v
// @[flag] enables Enum types to be used as bitfields

@[flag]
enum BitField {
	read
	write
	other
}

fn main() {
	assert 1 == int(BitField.read)
	assert 2 == int(BitField.write)
	mut bf := BitField.read
	assert bf.has(.read | .other) // test if *at least one* of the flags is set
	assert !bf.all(.read | .other) // test if *all* of the flags are set
	bf.set(.write | .other)
	assert bf.has(.read | .write | .other)
	assert bf.all(.read | .write | .other)
	bf.toggle(.other)
	assert bf == BitField.read | .write
	assert bf.all(.read | .write)
	assert !bf.has(.other)
	empty := BitField.zero()
	assert empty.is_empty()
	assert !empty.has(.read)
	assert !empty.has(.write)
	assert !empty.has(.other)
	mut full := empty
	full.set_all()
	assert int(full) == 7 // 0x01 + 0x02 + 0x04
	assert full == .read | .write | .other
	mut v := full
	v.clear(.read | .other)
	assert v == .write
	v.clear_all()
	assert v == empty
	assert BitField.read == BitField.from('read')!
	assert BitField.other == BitField.from('other')!
	assert BitField.write == BitField.from(2)!
	assert BitField.zero() == BitField.from('')!
}
```

Flag mutators require a mutable receiver in safe code. An `unsafe` block can mutate an
addressable flag value through an immutable reference or binding. Named constants and
expressions without addressable storage remain invalid receivers.

```v
// @[_allow_multiple_values] allows an enum to have multiple duplicate values.
// Use it carefully, only when you really need it.

@[_allow_multiple_values]
enum ButtonStyle {
	primary   = 1
	secondary = 2
	success   = 3

	blurple = 1
	grey    = 2
	gray    = 2
	green   = 3
}

fn main() {
	assert int(ButtonStyle.primary) == 1
	assert int(ButtonStyle.blurple) == 1

	assert int(ButtonStyle.secondary) == 2
	assert int(ButtonStyle.gray) == 2
	assert int(ButtonStyle.grey) == 2

	assert int(ButtonStyle.success) == 3
	assert int(ButtonStyle.green) == 3

	assert ButtonStyle.primary == ButtonStyle.blurple
	assert ButtonStyle.secondary == ButtonStyle.grey
	assert ButtonStyle.secondary == ButtonStyle.gray
	assert ButtonStyle.success == ButtonStyle.green
}
```

Struct field deprecations:

```v oksyntax
module abc

// Note that only *direct* accesses to Xyz.d in *other modules*, will produce deprecation notices/warnings:
pub struct Xyz {
pub mut:
	a int
	d int @[deprecated: 'use Xyz.a instead'; deprecated_after: '2999-03-01']
	// the tags above, will produce a notice, since the deprecation date is in the far future
}
```

Function/method deprecations:

Functions are deprecated before they are finally removed to give users time to migrate their code.
Adding a date is preferable in most cases. An immediate change, without a deprecation date, may be
used for functions that are found to be conceptually broken and obsoleted by much better
functionality. Other than that setting a date is advisable to grant users a grace period.

Deprecated functions cause warnings, which cause errors if built with `-prod`. To avoid immediate
CI breakage, it is advisable to set a future date, ahead of the date when the code is merged. This
gives people who actively developed V projects, the chance to see the deprecation notice at least
once and fix the uses. Setting a date in the next 30 days, assumes they would have compiled their
projects manually at least once, within that time. For small changes, this should be plenty
of time. For complex changes, this time may need to be longer.

Different V projects and maintainers may reasonably choose different deprecation policies.
Depending on the type and impact of the change, you may want to consult with them first, before
deprecating a function.


```v nofmt
// Calling this function will result in a deprecation warning
@[deprecated]
fn old_function() {}

// It can also display a custom deprecation message
@[deprecated: 'use new_function() instead']
fn legacy_function() {}

// Equivalent call-style syntax:
@[deprecated('use new_function() instead')]
fn legacy_function_call_style() {}

// You can also specify a date, after which the function will be
// considered deprecated. Before that date, calls to the function
// will be compiler notices - you will see them, but the compilation
// is not affected. After that date, calls will become warnings,
// so ordinary compiling will still work, but compiling with -prod
// will not (all warnings are treated like errors with -prod).
// 6 months after the deprecation date, calls will be hard
// compiler errors.

@[deprecated: 'use new_function2() instead']
@[deprecated_after: '2021-05-27']
fn legacy_function2() {}

// Equivalent call-style syntax:
@[deprecated(msg: 'use new_function2() instead', after: '2021-05-27')]
fn legacy_function2_call_style() {}
```

```v globals
// This function's calls will be inlined.
@[inline]
fn inlined_function() {
}

// This function's calls will NOT be inlined.
@[noinline]
fn function() {
}

// This function will NOT return to its callers.
// Such functions can be used at the end of or blocks,
// just like exit/1 or panic/1. Such functions can not
// have return types, and should end either in for{}, or
// by calling other `[noreturn]` functions.
@[noreturn]
fn forever() {
	for {}
}

// The following struct must be allocated on the heap. Therefore, it can only be used as a
// reference (`&Window`) or inside another reference (`&OuterStruct{ Window{...} }`).
// See section "Stack and Heap"
@[heap]
struct Window {
}

// Calls to following function must be in unsafe{} blocks.
// Note that the code in the body of `risky_business()` will still be
// checked, unless you also wrap it in `unsafe {}` blocks.
// This is useful, when you want to have an `[unsafe]` function that
// has checks before/after a certain unsafe operation, that will still
// benefit from V's safety features.
@[unsafe]
fn risky_business() {
	// code that will be checked, perhaps checking pre conditions
	unsafe {
		// code that *will not be* checked, like pointer arithmetic,
		// accessing union fields, calling other `[unsafe]` fns, etc...
		// Usually, it is a good idea to try minimizing code wrapped
		// in unsafe{} as much as possible.
		// See also [Memory-unsafe code](#memory-unsafe-code)
	}
	// code that will be checked, perhaps checking post conditions and/or
	// keeping invariants
}

// V's autofree engine will not take care of memory management in this function.
// You will have the responsibility to free memory manually yourself in it.
// Note: it is NOT related to the garbage collector. It will only make the
// -autofree mechanism, ignore the body of that function.
@[manualfree]
fn custom_allocations() {
}

// The memory pointed to by the pointer arguments of this function will not be
// freed by the garbage collector (if in use) before the function returns
// For C interop only.
@[keep_args_alive]
fn C.my_external_function(voidptr, int, voidptr) int

// A @[weak] tag tells the C compiler, that the next declaration will be weak, i.e. when linking,
// if there is another declaration of a symbol with the same name (a 'strong' one), it should be
// used instead, *without linker errors about duplicate symbols*.
// For C interop only.

@[weak]
__global abc = u64(1)

// Tell V, that the following global was defined on the C side,
// thus V will not initialise it, but will just give you access to it.
// For C interop only.

@[c_extern]
__global my_instance C.my_struct
struct C.my_struct {
	a int
	b f64
}

// Tell V that the following struct is defined with `typedef struct` in C.
// For C interop only.
@[typedef]
pub struct C.Foo {}

// Used to add a custom calling convention to a function, available calling convention: stdcall, fastcall and cdecl.
// This list also applies for type aliases (see below).
// For C interop only.
// V callback functions can use the same attribute. The C backend preserves it on
// function prototypes, definitions, and callback typedefs on 32-bit x86 targets.
// Targets with a single calling convention keep their native ABI.
@[callconv: 'stdcall']
fn C.DefWindowProc(hwnd int, msg int, lparam int, wparam int)

// Used to add a custom calling convention to a function type aliases.
// For C interop only.

@[callconv: 'fastcall']
type FastFn = fn (int) bool

// Calls to the following function, will have to use its return value somehow.
// Ignoring it, will emit warnings.
@[must_use]
fn f() int {
	return 42
}

fn g() {
	// just calling `f()` here, will produce a warning
	println(f()) // this is fine, because the return value was used as an argument
}

// Windows only (and obsolete; instead of it, use `-subsystem windows` when compiling)
// Without this attribute all graphical apps will have the following behavior on Windows:
// If run from a console or terminal; keep the terminal open so all (e)println statements can be viewed.
// If run from e.g. Explorer, by double-click; app is opened, but no terminal is opened, and no
// (e)println output can be seen.
// Use it to force-open a terminal to view output in, even if the app is started from Explorer.
// Valid before main() only.
@[console]
fn main() {
}
```

See [Compile-time functions](#compile-time-functions) for functions declared with
`comptime fn`.

## Metaprogramming

V can execute ordinary V code during compilation to prepare constants, generate lookup tables,
and validate data. Use `$name(args)` to call a function at compile time, or
`$comptime(expression)` to evaluate any other expression at compile time.
The compiler embeds the resulting value or reports a compilation error.

This section covers compile-time value evaluation. V also has
[compile-time reflection](#compile-time-reflection) and
[conditional compilation](#conditional-compilation) for inspecting types and selecting code.
A `comptime fn` can also return a type for use in a declaration.
See [Returning a type](meta.md#returning-a-type). The evaluator cannot generate syntax trees.

### Running the examples

The regular compiler evaluates compile-time expressions automatically. Each example is a
separate program unless it specifies multiple files. Save a program as `main.v` and run it with
the usual commands.

```sh
v run main.v
v -o program main.v
```

Evaluation registers declarations and evaluates the requested expression without running the
program's `init` functions or `main`.

### Explicit compile-time expressions

Prefix a call with `$` to run it during compilation: `$fibonacci(12)` is the same as
`$comptime(fibonacci(12))`. The called function needs no `comptime` keyword. It can use ordinary
control flow, including loops, recursion, and local mutation:

```v
fn fibonacci(n int) int {
	if n < 2 {
		return n
	}
	return fibonacci(n - 1) + fibonacci(n - 2)
}

const answer = $fibonacci(12)
const next_answer = $comptime(answer + 1)

fn main() {
	assert answer == 144
	assert next_answer == 145
	assert $fibonacci(10) == 55
}
```

Use `$comptime { ... }` to split a computation into steps. The last expression supplies the
value of the block. Local bindings are scoped to the block.

```v
fn main() {
	text := $comptime {
		n := 6 * 7
		n.str()
	}
	assert text == '42'
}
```

Constants and values created by the evaluated functions are available to the evaluator.
Runtime parameters and local variables are not available, even if initialized with literals.
A [static type query](#target-layouts-and-static-type-queries) can still use a runtime binding's
type without reading its value.

### Compile-time functions

A constant or enum initializer containing a call to a function declared with `comptime fn` is
evaluated during compilation. The keyword is useful for functions intended to prepare constants:

```v
comptime fn twice(n int) int {
	return n * 2
}

const answer = twice(21)

enum Size {
	large = twice(8)
}

fn main() {
	assert answer == 42
	assert int(Size.large) == 16
	assert twice(5) == 10 // An ordinary call in runtime code.
}
```

The keyword does not require every call to run during compilation. Use `$twice(5)`
to request evaluation at an individual call site outside a constant or enum initializer.
Initializers containing neither a `comptime fn` call nor an explicit request keep their normal
runtime behavior. Initializers that depend on C values have
[special rules](meta.md#functions-declared-with-comptime-fn).

### Conditional and short-circuit evaluation

For a constant or enum initializer that uses only V values, a `comptime fn` call or an explicit
`$name(...)` or `$comptime(...)` request triggers evaluation of the whole initializer. Normal
conditional and short-circuit rules apply, so an untaken branch does not execute its calls:

```v
comptime fn fail() bool {
	panic('this call must not execute')
}

const left = false && fail()
const right = true || fail()
const choice = if false { $fail() } else { true }

fn main() {
	assert !left
	assert right
	assert choice
}
```

All values needed to evaluate the initializer must be available during compilation. Skipping
execution does not bypass ordinary type checking of the original source. Inside a function,
`$comptime(...)` evaluates its requested expression; it does not make the whole function execute
during compilation.

### Compile-time validation

A `$comptime(...)` statement can call a function returning no value, at module scope or inside
a function. Its loops and assertions execute during compilation and add no runtime call:

```v
fn validate() {
	mut total := 0
	for i in 0 .. 4 {
		total += i
	}
	assert total == 6
}

$validate()

fn main() {
	$validate()
}
```

If the assertion fails, compilation fails at the request for evaluation.

### Computed array sizes and enum values

Computed integer constants are available early enough to determine fixed-array sizes, including
struct fields. Enum initializers can also use computed values, and following members increment
normally:

```v
fn power_of_two(n int) int {
	mut value := 1
	for _ in 0 .. n {
		value *= 2
	}
	return value
}

const capacity = $power_of_two(3)

struct Buffer {
	data [capacity]u8
}

enum Size {
	large = $power_of_two(4)
	next
}

fn main() {
	values := [capacity]int{}
	assert values.len == 8
	assert Buffer{}.data.len == 8
	assert int(Size.large) == 16
	assert int(Size.next) == 17
}
```

### Generating lookup tables

Nested loops and fixed-width bitwise operations can generate tables during compilation. This
example builds the 256-entry CRC32 table for the IEEE polynomial:

```v
fn crc32_table(poly u32) [256]u32 {
	mut table := [256]u32{}
	for i in 0 .. 256 {
		mut crc := u32(i)
		for _ in 0 .. 8 {
			crc = if crc & 1 == 1 { (crc >> 1) ^ poly } else { crc >> 1 }
		}
		table[i] = crc
	}
	return table
}

const ieee_table = $crc32_table(0xedb88320)

fn main() {
	assert ieee_table[0] == 0
	assert ieee_table[1] == 0x77073096
	assert ieee_table[255] == 0x2d02ef8d
}
```

The table-building loops finish during compilation. A generator used only for compile-time
evaluation is eligible for normal unused-code elimination.

### Constructing arrays, maps and structs

Compile-time functions can construct dynamic arrays, maps, structs, and nested combinations of
them. Use normal V statements to build the result:

```v
struct Record {
	items  []int
	counts map[string]int
}

fn selected_squares(n int) []int {
	mut values := []int{}
	for i in 0 .. n {
		if i == 1 {
			continue
		}
		if i == 5 {
			break
		}
		values << i * i
	}
	return values
}

fn build_record() Record {
	mut counts := map[string]int{}
	for word in ['red', 'blue', 'red'] {
		counts[word] += 1
	}
	return Record{
		items:  selected_squares(10)
		counts: counts
	}
}

const data = $build_record()

fn main() {
	assert data.items == [0, 4, 9, 16]
	assert data.counts == {
		'red':  2
		'blue': 1
	}
}
```

The result must be a value the compiler can represent in the generated program. Precomputed
aggregates follow the backend's normal literal storage, allocation, and initialization rules;
compile-time computation does not guarantee allocation-free runtime storage for every collection.

### Compile-time receiver methods

Receiver methods participate in evaluation, including methods that mutate objects created by
the evaluated function. Receiver methods can also be declared with `comptime fn`:

```v
struct Counter {
mut:
	value int
}

fn (mut c Counter) add(n int) {
	c.value += n
}

comptime fn (c Counter) read() int {
	return c.value
}

fn make_counter() Counter {
	mut c := Counter{ value: 2 }
	c.add(5)
	return c
}

const counter = $make_counter()
const total = counter.read()

fn main() {
	assert total == 7
}
```

### Compile-time closures

Closures can capture values created during evaluation and be called by the evaluated function:

```v
fn compute(n int) int {
	bias := 3
	add := fn [bias] (value int) int {
		return value + bias
	}
	return add(n)
}

const result = $compute(4)

fn main() {
	assert result == 7
}
```

Function values can be used during evaluation, but cannot escape as results embedded in the
generated program. Return the computed data instead.

### Compile-time generic functions

Generic functions can execute with concrete type arguments. Requests that depend on a concrete
generic type are evaluated when that type is available. `$if` uses the branch selected by the
type checker:

```v
fn last[T](items []T) T {
	return items[items.len - 1]
}

fn width[T]() int {
	return $comptime(int(sizeof(T)))
}

fn choose[T]() int {
	$if T is int {
		return $comptime(42)
	} $else {
		return $comptime(7)
	}
}

fn main() {
	assert $last[int]([2, 3, 5]) == 5
	assert $last[string](['V', 'meta']) == 'meta'
	assert width[u16]() == 2
	assert width[u64]() == 8
	assert choose[int]() == 42
	assert choose[string]() == 7
}
```

Checked branch selection also respects parameter types, local types, and smartcasts. Knowing
a runtime binding's type does not make its runtime value available to the evaluator.

### Options and results during compilation

Optional values (`?T`) can be embedded in both present and absent forms. An `or` block can also
handle an option during evaluation. Handle a fallible function's result (`!T`) inside the
compile-time expression before returning its payload:

```v
fn maybe(n int) ?int {
	if n < 0 {
		return none
	}
	return n * 2
}

fn checked(n int) !int {
	if n < 0 {
		return error('negative input')
	}
	return n * 3
}

const present = $maybe(4)
const absent = $maybe(-1)
const fallback = $comptime(maybe(-1) or { 9 })
const successful = $comptime(checked(4) or { 9 })
const recovered = $comptime(checked(-1) or { 9 })

fn main() {
	present_value := present or { 9 }
	absent_value := absent or { 9 }
	assert present_value == 8
	assert absent_value == 9
	assert fallback == 9
	assert successful == 12
	assert recovered == 9
}
```

### Compile-time custom errors

Pure V custom error methods, propagation with `!`, and recovery through `or` work inside an
evaluated computation. The handler can inspect `err.msg()` and `err.code()`:

```v
struct ProbeError {}

fn (e ProbeError) msg() string {
	return 'probe failed'
}

fn (e ProbeError) code() int {
	return 7
}

fn fail() !int {
	return ProbeError{}
}

fn propagate() !int {
	return fail()!
}

fn recover_value() int {
	propagate() or { return err.code() + err.msg().len }
	return -1
}

const recovered = $recover_value()

fn main() {
	assert recovered == 19
	assert recovered == recover_value()
}
```

This example handles the error before producing the integer result. Converting a type alias
that implements `IError` to an interface is currently unsupported by the evaluator.

### Calling imported functions at compile time

Imported pure V functions can participate, including imports with aliases. A public function
can call private helpers within its own module; access from the caller still follows ordinary
visibility and constructor rules.

Create a project with these three files. In `v.mod`:

```text
Module {
	name: 'meta_example'
}
```

In `helper/helper.v`:

```v okfmt
module helper

fn square(n int) int {
	return n * n
}

pub fn fold(n int) int {
	mut total := 0
	for i in 1 .. n + 1 {
		total += square(i)
	}
	return total
}
```

In `main.v`:

```v okfmt
module main

import helper as source

const total = $comptime(source.fold(6))

fn main() {
	assert total == 91
}
```

Run `v run .` from the project directory. Calling an imported function that reaches an
unsupported runtime operation fails compilation; it does not become a runtime initializer.

### Target layouts and static type queries

Supported layout queries such as `sizeof(voidptr)` use the target selected by `-os` and `-arch`.
Evaluation also uses the selected target's source files and conditional branches.

A type query can use a runtime binding's statically checked type without reading its value.
This also applies to implicit array `it` bindings and channel receive variables:

```v
const pointer_bytes = $comptime(sizeof(voidptr))
const scalar_bytes = $comptime(sizeof(u16))

fn width(value string) int {
	return $comptime(int(sizeof(value)))
}

fn main() {
	assert pointer_bytes == sizeof(voidptr)
	assert scalar_bytes == 2
	assert width('') == int(sizeof(string))
	values := [u16(1), 2]
	assert values.all($comptime(int(sizeof(it))) == int(sizeof(u16)))
}
```

Portable C output (`-os cross`) has no fixed target layout, so meta layout queries are rejected
there. Layouts that depend on the selected C compiler are also rejected, including empty
aggregates and aggregates containing empty fields.

### Enum identity in compile-time type checks

Enum types and their aliases retain their identity during generic type-group tests:

```v
enum Colour {
	red
}

type Hue = Colour

fn is_enum[T](value T) bool {
	$if T is $enum {
		return true
	} $else {
		return false
	}
}

const colour_is_enum = $is_enum(Colour.red)
const alias_is_enum = $is_enum(Hue(Colour.red))
const integer_is_enum = $is_enum(7)

fn main() {
	assert colour_is_enum
	assert alias_is_enum
	assert !integer_is_enum
}
```

### Compile-time numeric behavior

Numeric evaluation follows V's runtime operator and conversion rules, including wrapping of
`i8`, `u8`, `i16` and `u16` arithmetic in its own type, mixed widths and signs, typed shifts,
unsigned division and comparisons, and `f32` rounding:

```v
fn wide(a u8, b u8) int {
	return int(a) + int(b)
}

fn narrow(a u8, b u8) u8 {
	return a + b
}

fn single_precision(a f32, b f32) f32 {
	return a + b
}

const wide_sum = $wide(250, 10)
const narrow_sum = $narrow(250, 10)
const high = u64(0x8000000000000000)
const high_half = $comptime(high / 2)
const rounded = $single_precision(16777216.0, 1.0)

fn main() {
	assert wide_sum == 260
	assert narrow_sum == 4
	assert $comptime(high > 1)
	assert high_half == u64(4611686018427387904)
	assert wide_sum == wide(250, 10)
	assert narrow_sum == narrow(250, 10)
	assert rounded == single_precision(16777216.0, 1.0)
	assert rounded == f32(16777216.0)
}
```

Comparing compile-time and runtime results is useful when testing algorithms that depend on
numeric widths, shifts, or floating-point rounding. Compile-time evaluation with
`-check-overflow` is rejected because the evaluator cannot yet panic on overflow.

### Compile-time strings and custom conversion

Scalar and rune conversions, ordinary string interpolation, and pure V custom `str` methods
can execute during compilation:

```v
struct Label {
	name string
}

fn (label Label) str() string {
	return 'tag: ' + label.name
}

fn render() string {
	label := Label{ name: 'V' }
	return label.str()
}

fn describe(n int) string {
	return 'value: ${n}'
}

const text = $render()
const description = $describe(7)
const rune_text = $comptime(`界`.str())

fn main() {
	assert text == 'tag: V'
	assert description == 'value: 7'
	assert rune_text == '界'
}
```

The evaluator also supports [formatted interpolation and aggregate
conversion](meta.md#strings-and-formatting), including arrays, maps, and structs.

### Compile-time diagnostics and limits

Meta expressions remain subject to ordinary type, generic, visibility, and constructor checks.
Successful evaluation cannot hide invalid arguments, inaccessible declarations, or invalid
function bodies. Evaluation failures report the source location that requested evaluation.

Runtime inputs are rejected. This example fails even when `add_one` is called with a literal:

```v failcompile
fn add_one(value int) int {
	return $comptime(value + 1)
}

fn main() {
	println(add_one(7))
}
```

Instead, put `$add_one(7)` at the call site and let `add_one` return `value + 1`.
The function's parameter is then created by the evaluator from the supplied compile-time input.

A local variable in runtime code is also unavailable, even with a literal initializer:

```v failcompile
fn main() {
	value := 7
	println($comptime(value + 1))
}
```

Panics, failed assertions, division by zero, invalid indexing or slicing, and exceeded evaluation
limits are compilation errors. For example:

```v failcompile
fn divide(n int) int {
	return 10 / n
}

const invalid = $divide(0)

fn main() {
	println(invalid)
}
```

Evaluation has a default budget of **1,000,000 steps per expression** and a maximum recursive
call depth of **64 frames**. Increase the step budget for larger computations with `-meta-limit`:

```sh
v -meta-limit 5000000 main.v
```

The evaluator supports pure V computation. It rejects access to mutable globals, operating-system
builtins and host I/O, and native C calls. Native pointers, function values, and other objects
that exist only inside the evaluator cannot escape as results in the generated program.

For a focused reference and commands for checking the standalone examples, see
[Compile-time execution](meta.md).

## Conditional compilation

The goal of this feature, is to tell V to *not compile* a function, and all its calls, in the final
executable, if a provided custom flag is not passed.

V will still type check the function and all its calls, *even* if they will not be present in the
final executable, due to the passed -d flags.

Use `if` inside the attribute, as in `@[if trace_logs ?]`. Reserve `$if` for compile-time blocks.

In order to see it in action, run the following example with `v run example.v` once,
and then a second time with `v -d trace_logs run example.v`:
```v
@[if trace_logs ?]
fn elog(s string) {
	eprintln(s)
}

fn main() {
	elog('some expression: ${2 + 2}') // such calls will not be done *at all*, if `-d trace_logs` is not passed
	println('hi')
	elog('finish')
}
```

Conditional compilation, based on custom flags, can also be used to produce slightly different
executables, which share the majority of the same code, but where some of the logic, is needed
only some of the time, for example a network server/client program can be written like so:
```v ignore
fn act_as_client() { ... }
fn act_as_server() { ... }
fn main() {
	$if as_client ? {
		act_as_client()
	}
	$if as_server ? {
		act_as_server()
	}
}
```
To generate a `client.exe` executable do: `v -d as_client -o client.exe .`
To generate a `server.exe` executable do: `v -d as_server -o server.exe .`

### Compile time pseudo variables

V also gives your code access to a set of pseudo string variables,
that are substituted at compile time:

- `@FN` => replaced with the name of the current V function.
- `@METHOD` => replaced with ReceiverType.MethodName.
- `@MOD` => replaced with the name of the current V module.
- `@STRUCT` => replaced with the name of the current V struct.
- `@FILE` => replaced with the absolute path of the V source file.
- `@DIR` => replaced with the absolute path of the *folder*, where the V source file is.
- `@LINE` => replaced with the V line number where it appears (as a string).
- `@FILE_LINE` => like `@FILE:@LINE`, but the file part is a relative path.
- `@LOCATION` => file, line and name of the current module + function or method;
  suitable for logging.
- `@COLUMN` => replaced with the column where it appears (as a string).
- `@VEXE` => replaced with the path to the V compiler.
- `@VEXEROOT`  => will be substituted with the *folder*,
  where the V executable is (as a string).
- `@VHASH`  => replaced with the shortened commit hash of the V compiler (as a string).
- `@VCURRENTHASH` => Similar to `@VHASH`, but changes when the compiler is
  recompiled on a different commit (after local modifications, or after
  using git bisect etc).
- `@VMOD_FILE` => replaced with the contents of the nearest v.mod file (as a string).
- `@VMODHASH` => is replaced by the shortened commit hash, derived from the .git directory
  next to the nearest v.mod file (as a string).
- `@VMODROOT` => will be substituted with the *folder*,
  where the nearest v.mod file is (as a string).
- `@BUILD_DATE` => replaced with the build date, for example '2024-09-13' .
- `@BUILD_TIME` => replaced with the build time, for example '12:32:07' .
- `@BUILD_TIMESTAMP` => replaced with the build timestamp, for example '1726219885' .
- `@OS` => replaced with the OS type, for example 'linux' .
- `@CCOMPILER` => replaced with the C compiler type, for example 'gcc' .
- `@BACKEND` => replaced with current language backend, for example 'c' or 'golang' .
- `@PLATFORM` => replaced with the platform type, for example 'amd64' .

Note: `@BUILD_DATE`, `@BUILD_TIME`, `@BUILD_TIMESTAMP` represent times in the UTC timezone.
By default, they are based on the current time of the compilation/build. They can be overridden
by setting the environment variable `SOURCE_DATE_EPOCH`. That is also useful while making
releases, since you can use the equivalent of this in your build system/script:
`export SOURCE_DATE_EPOCH=$(git log -1 --pretty=%ct) ;` , and then use `@BUILD_DATE` etc.,
inside your program, when you for example print your version information to users.
See also https://reproducible-builds.org/docs/source-date-epoch/ .

The compile time pseudo variables allow you to do the following
example, which is useful while debugging/logging/tracing your code:

```v
eprintln(@LOCATION)
```

Another example, is if you want to embed the version/name from v.mod *inside* your executable:

```v ignore
import v.vmod

vm := vmod.decode( @VMOD_FILE )!
eprintln('${vm.name} ${vm.version}\n${vm.description}')
```

A program that prints its own source code (a quine):
```v
print($embed_file(@FILE).to_string())
```

> [!NOTE]
> you can have arbitrary source code in the file, without problems, since the full file
> will be embedded into the executable, produced by compiling it. Also note that printing
> is done with `print` and not `println`, to not add another new line, missing in the
> source code.

A program that prints the time when it was built:
```v
import time

println('This program, was compiled at ${time.unix(@BUILD_TIMESTAMP.i64()).format_ss_milli()} .')
```

### Compile time reflection

`$` is used as a prefix for compile time (also referred to as 'comptime') operations.

`$comptime(expression)` executes ordinary V functions during compilation and embeds their results.
It is available in the regular compiler without an additional flag. See
[Compile-time execution](meta.md) for examples, supported values, evaluation limits, and the
distinction from the reflection operations below.

Having built-in JSON support is nice, but V also allows you to create efficient
serializers for any data format. V has compile time `if` and `for` constructs:

#### <h4 id="comptime-type-metadata">Type metadata</h4>

Comptime type expressions expose metadata through fields like `.idx`, `.typ`,
`.unaliased_typ`, `.indirections`, `.key_type`, `.value_type`, `.element_type`,
`.pointee_type`, `.payload_type`, and `.variant_types`.

A generic type's `.pointee_type` can appear on either side of a `$if` type comparison
or as the subject of a `$match`. It removes one pointer level. The pointee of
`&&int` is `&int`, the pointee of `&?int` is `?int`, and the pointee of `?&int`
is `int`.

```v
fn zero_payload[T](x ?T) T {
	return $zero(typeof(x).payload_type)
}

fn main() {
	value := ?int(123)
	assert zero_payload(value) == 0
	assert typeof[map[string]int]().key_type == typeof[string]().idx
	assert typeof[?&int]().payload_type == typeof[&int]().idx
}
```

`$zero(Type)` returns the zero value for a comptime type expression.
`$new(Type)` returns a pointer to a new zero value.

#### <h4 id="comptime-fields">.fields</h4>

You can iterate over struct fields using `.fields`, it also works with generic types
(e.g. `T.fields`) and generic arguments (e.g. `param.fields` where `fn gen[T](param T) {`).

Each field's `.attrs` is an array of strings, deprecated in favour of the typed
`.attributes` view (see `.attributes` below). Inside the reflection loop, you can use
`for attr in field.attrs` or `for index, attr in field.attrs` to process these strings at runtime,
including calls such as `attr.split_any(':')`. The index has type `int`.

```v
struct User {
	name string
	age  int
}

fn main() {
	$for field in User.fields {
		$if field.typ is string {
			println('${field.name} is of type string')
		}
	}
}

// Output:
// name is of type string
```

A `$if` in a reflection loop is decided at compile time, separately for each item. Its
condition can compare the loop variable's metadata with literals (`==`, `!=`, `<`, `>`, `<=`,
`>=`, `in`), check types with `is`, test names with `.starts_with()`, `.ends_with()`,
`.contains()` and `.len`, and combine those with `&&`, `||` and `!`.
Pure string method chains on literal or substituted reflection strings also support
`all_before`, `all_after`, `all_before_last`, `all_after_last`, `trim`, `trim_left`,
`trim_right`, `trim_space`, `trim_string_left`, `trim_string_right`, `replace`,
`to_lower`, `to_upper`, and `count`, when every argument is a compile-time-known string.
These scalar operations also fold in ordinary expressions and constant initializers. Operands
may be literals, reflection strings, constants, or immutable locals initialized from them.
Static string slices (`text[start..end]`) and `.len` also fold. Mutable locals stay runtime;
using one in a compile-time condition is an error.

`$for` can iterate `split`, `split_any`, or `fields` of a compile-time-known string. Each
iteration binds its variable to a string literal in its own scope. The compiler unrolls the
body without allocating an array or parsing the string at runtime:

```v
fn main() {
	path := 'GET /users/:id/posts'.all_after(' ').trim_left('/')
	$for segment in path.split('/') {
		$if !segment.starts_with(':') {
			println(segment)
		}
	}
}
```

A source containing runtime operands or unsupported operations is an error. String arrays
from these calls are folded only as `$for` sources. A condition that cannot be decided at
compile time is reported as an error:

```v
struct User {
	name string
	age  int
}

fn main() {
	$for field in User.fields {
		// The string operation is evaluated separately for each reflected field.
		$if field.name.to_upper() == 'AGE' {
			println('${field.name} is the age')
		}
	}
}

// Output:
// age is the age
```

#### <h4 id="comptime-values">.values</h4>

You can read [Enum](#enums) values and their attributes.

```v
@[attribute: 'value']
struct RED {}

@[attribute: 'value']
struct BLUE {}

enum Color {
	red   @[RED]  // first attribute
	blue  @[BLUE] // second attribute
}

fn main() {
	$for e in Color.values {
		println(e.name)
		println(e.attrs)
	}
}

// Output:
// red
// ['RED']
// blue
// ['BLUE']
```

The `e.value` member contains the enum's actual value, including values initialized from C
constants. These C-derived values remain symbolic until C compilation, so they can be used
in runtime expressions but cannot be evaluated in a `$if` condition by the V compiler.
This also applies to copied members and implicit successors. The source enum may be declared
after an enum that copies its members. An explicit initializer with a value known to V restores
compile-time evaluation for that member and its successors.
Symbolic arithmetic preserves integer storage widths and V operator grouping, including logical
right shifts and zero results for negative or out-of-range shift counts. Powers and `comptime fn`
calls in enum initializers must be evaluable by V at compile time; they cannot depend on
C constants. Known calls are evaluated even when used beside a C constant in symbolic arithmetic.
These helpers use [compile-time execution](meta.md#functions-declared-with-comptime-fn), so their
bodies can use ordinary control flow. Imported helpers resolve their constants and types in their
declaration file and module; their arguments are evaluated in the calling enum's context.
Integer-to-enum cast warnings require every member's
numeric value to be known to V; they are omitted for enums containing C-derived members.

#### <h4 id="comptime-attrs">.attributes</h4>

You can read the attributes of functions, structs, enums, interfaces, sum types, and
[type aliases](#type-aliases). An alias without attributes of its own has the attributes of
its target. For an alias of another alias, the first declaration with attributes is used:

```v
@[deprecated: 'use Point']
struct Pair {}

type Coordinates = Pair

fn main() {
	$for attr in Coordinates.attributes {
		println('${attr.name}: ${attr.arg}')
	}
}

// Output:
// deprecated: use Point
```

A nested `$for attr in field.attributes` iterates only the current field's attributes.
Generic calls inside an attribute `$if` branch are instantiated only for matching attributes.
Fields without attributes do not instantiate calls in that loop.

```v
@[attribute]
struct COLOR {}

@[COLOR]
struct Foo {
	a int
}

fn main() {
	$for e in Foo.attributes {
		println(e)
	}
}

// Output:
// VAttribute{
//    name: 'COLOR'
//    has_arg: false
//    arg: ''
//    kind: plain
// }
```

#### <h4 id="comptime-variants">.variants</h4>

You can read variant types from [Sum type](#sum-types).

```v
type MySum = int | string

fn main() {
	$for v in MySum.variants {
		$if v.typ is int {
			println('has int type')
		} $else $if v.typ is string {
			println('has string type')
		}
	}
}

// Output:
// has int type
// has string type
```

Within a variant loop, `if value is variant` narrows expressions to the current payload type.
Conjunctions and nested guards retain all active refinements. A mutable guard keeps the original
sum storage available for reassignment. Each iteration infers its own local collection types;
conditions using enclosing reflection metadata are checked after that metadata is substituted.
Numeric comparisons with `variant.typ` use the same type index as `value.type_idx()`.
Optional and result variants expose their wrapped type's metadata index, preserving pointer depth.
Conditions using local metadata values are checked after unrolling, when their values are available.
Matches retain their arm refinements while loop metadata is checked.
Declaration guards such as `if payload := value` bind the unwrapped payload in their success branch.
Exiting option guards also unwrap payloads for later statements in the same block.
Each guard applies to the option layer visible before it.
Type checks in loop conditions, assertions, and exiting guards preserve the optional payload type.

#### <h4 id="comptime-methods">.methods</h4>

You can retrieve information about struct methods.
Reflected method calls execute the ordinary method body, including calls into imported
modules and generic helper functions.

```v
struct Foo {
}

fn (f Foo) test() int {
	return 123
}

fn (f Foo) test2() string {
	return 'foo'
}

fn main() {
	foo := Foo{}
	$for m in Foo.methods {
		$if m.return_type is int {
			print('${m.name} returns int: ')
			println(foo.$method())
		} $else $if m.return_type is string {
			print('${m.name} returns string: ')
			println(foo.$method())
		}
	}
}

// Output:
// test returns int: 123
// test2 returns string: foo
```

#### <h4 id="comptime-method-params">.params</h4>

You can retrieve information about struct method params.

Generic comptime method calls enforce the same mutable pointer parameter requirements
as calls through a concrete receiver type, including calls forwarded through generic functions
and methods. An explicit `mut param &T` requires a mutable `&T` variable, rather than a
`mut param T` value parameter.

A reflected method call can pass explicit arguments followed by `...args` to supply the remaining
parameters. The spread can be empty when the method has no remaining parameters. Explicit arguments
before the spread still follow the method's `mut` parameter requirements.

Trailing parameters declared as `?T` can be omitted from a reflected method call.
An alias of an option type still requires an explicit argument.

Inside a `.methods` reflection loop, `method.args` is a runtime array of `FunctionParam` records.
Runtime loops over slices such as `method.args[1..]` retain each parameter's `name` and `typ`.

Runtime dispatch can select calls with different arities using `method.args.len` or
`method.params.len` guards, including guards combined with runtime conditions. In these branches,
calls incompatible with the current method's arity are omitted. Compatible calls still enforce
mutable parameter requirements. Methods with an implicit veb context accept an explicit context
before their declared route arguments; that inserted context is absent from `method.args` metadata.

```v
struct Test {
}

fn (t Test) foo(arg1 int, arg2 string) {
}

fn main() {
	$for m in Test.methods {
		$for param in m.params {
			println('${typeof(param.typ).name}: ${param.name}')
		}
	}
}

// Output:
// int: arg1
// string: arg2
```

See [`examples/compiletime/reflection.v`](/examples/compiletime/reflection.v)
for a more complete example.

### Compile time code

#### `$if` condition

```v
fn main() {
	// Support for multiple conditions in one branch
	$if ios || android {
		println('Running on a mobile device!')
	}
	$if linux && x64 {
		println('64-bit Linux.')
	}
	// Usage as expression
	os := $if windows { 'Windows' } $else { 'UNIX' }
	println('Using ${os}')
	// $else-$if branches
	$if tinyc {
		println('tinyc')
	} $else $if clang {
		println('clang')
	} $else $if gcc {
		println('gcc')
	} $else {
		println('different compiler')
	}
	$if test {
		println('testing')
	}
	// v -cg ...
	$if debug {
		println('debugging')
	}
	// v -prod ...
	$if prod {
		println('production build')
	}
	// v -d option ...
	$if option ? {
		println('custom option')
	}
}
```

If you want an `if` to be evaluated at compile time it must be prefixed with a `$` sign.
Right now it can be used to detect an OS, compiler, platform or compilation options.
`$if debug` is a special option like `$if windows` or `$if x32`, it's enabled if the program
is compiled with `v -g` or `v -cg`.
If you're using a custom ifdef, then you do need `$if option ? {}` and compile with`v -d option`.
Full list of builtin options:

| OS                             | Compilers        | Platforms                     | Other                                         |
|--------------------------------|------------------|-------------------------------|-----------------------------------------------|
| `windows`, `linux`, `macos`    | `gcc`, `tinyc`   | `amd64`, `arm64`, `aarch64`   | `debug`, `prod`, `test`                       |
| `darwin`, `ios`, `bsd`         | `clang`, `mingw` | `i386`, `arm32`               | `js`, `glibc`, `prealloc`                     |
| `freebsd`, `openbsd`, `netbsd` | `msvc`           | `rv64`, `rv32`, `s390x`       | `no_bounds_checking`, `freestanding`          |
| `android`, `mach`, `dragonfly` | `cplusplus`      | `ppc64le`                     | `no_segfault_handler`, `no_backtrace`         |
| `gnu`, `hpux`, `haiku`, `qnx`  |                  | `x64`, `x32`                  | `no_main`, `fast_math`, `apk`, `threads`      |
| `solaris`, `termux`            |                  | `little_endian`, `big_endian` | `js_node`, `js_browser`, `js_freestanding`    |
| `serenity`, `vinix`, `plan9`   |                  |                               | `interpreter`, `es5`, `profile`, `wasm32`     |
|                                |                  |                               | `wasm32_emscripten`, `wasm32_wasi`            |
|                                |                  |                               | `native`, `autofree`                          |

`glibc` and `musl` describe the C library the generated program is linked against.
On a native Linux build that V compiles and links itself, V infers the host libc.
That host inference is deliberately not carried into C-only or object output, generated C
projects, portable `-os cross` output, or a foreign target, because another toolchain may
link those artifacts. Pass `-glibc` or `-musl` when that target libc is known; `-cc
musl-gcc` also implies `-musl`. The latter enables optional checks such as `$if musl ? {`.

#### `$embed_file`

```v ignore
import os
fn main() {
	embedded_file := $embed_file('v.png')
	os.write_file('exported.png', embedded_file.to_string())!
}
```

V can embed arbitrary files into the executable with the `$embed_file(<path>)`
compile time call. Paths can be absolute or relative to the source file.

Paths could also use the compile time pseudo variables `@VEXEROOT`,
`@VMODROOT`, `@DIR`, `$d` and `$env`.

```v ignore
logo := $embed_file('@VEXEROOT/examples/assets/logo.png')
```

The whole content of the file is embedded in `-prod` and `-freestanding` builds
and in portable `-os cross` C output. Android and `wasm32` builds also embed the bytes
even without `-prod`. A typical hosted development build stores just the
file's path and the file is loaded from that path *the first time* your program calls
`embedded_file.data()` at runtime. This keeps rebuilds cheap and lets you change
the file in an external editor without recompiling your program.
`embedded_file.len` is the size of the file when the program was compiled, until
the file is loaded. After that it is the size of what was loaded.

When loading from disk, the program first checks the resource path returned by
`os.resource_abs_path(embedded_file.path)`. If there is no file there, it tries
the absolute path recorded at build time. It panics if
neither path points to a file. Use `-prod` for anything you distribute.

Embedding a file inside your executable, will increase its size, but
it will make it more self contained and thus easier to distribute.
When the bytes are embedded, `embedded_file.data()` performs no file I/O
and always returns the same data.
If a build requires embedding the bytes, a missing or unreadable file is a compile-time error.

With `-prod`, a large embedded file is stored through the assembler's `.incbin`
directive: V writes the bytes to a file, assembles a small `.S` source that
includes it, and links the resulting object next to the generated C, so the C
compiler never has to parse the bytes as an array initializer. That happens when
the build links natively with GCC, Clang or MinGW, or with TCC targeting the
host on systems other than macOS and Windows when a GCC or Clang compatible
compiler is installed.
On ELF targets, the payload object marks its stack as non-executable.
Generated C or object output (`-o file.c`, `-o file.o`, `-generate-c-project`),
MSVC, iOS and WebAssembly targets, and a Windows target built on another OS keep
the array form. TCC builds on macOS and Windows, and TCC builds targeting another
OS or architecture, also keep it.
`-keepc`, an explicit `-b c`, and `-dump-c-flags` also keep the array form so
their retained output does not depend on temporary object files. `-d no_incbin`
selects it everywhere.

`$embed_file` supports compression of the embedded file when compiling with `-prod`.
The supported compression types are `zlib` and `gzip`.

```v ignore
import os
fn main() {
	embedded_file := $embed_file('x.css', .zlib) // compressed using zlib
	os.write_file('exported.css', embedded_file.to_string())!
}
```

Note: compressing binary assets like png or zip files, usually will not gain you much,
and in some cases may even take more space in the final executable, since they are
already compressed.

Compression is applied only when it makes the file smaller: an already compressed
or tiny file is stored as it is. `EmbedFileData.compression()` reports what was
stored (`'none'`, `'zlib'` or `'gzip'`).

`$embed_file` returns
[EmbedFileData](https://modules.vlang.io/v.embed_file.html#EmbedFileData)
which could be used to obtain the file contents as `string` or `[]u8`.
Its `.data()` method also accepts immutable values and constants, returning a byte pointer.

Use the returned value: discarding `$embed_file` as a statement is an error, including
when it is the fallback value of an unused `or` expression with nested `or` blocks.
Passing it as a call argument consumes the value, even when the call has an `or` block.

#### `$embed_dir` and `$embed_files`

`$embed_dir(<path>)` embeds a whole directory, recursively, and returns an
[EmbeddedFS](https://modules.vlang.io/v.embed_file.html#EmbeddedFS), a read-only
filesystem of the embedded files:

```v ignore
import io.fs
import v.embed_file

const assets = $embed_dir('assets')

fn main() {
	logo := fs.read_file(assets, 'images/logo.png')!
	println(logo.len)
	for entry in fs.read_dir(assets, 'images')! {
		println(entry.name())
	}
}
```

`$embed_files(<pattern>...)` embeds the files matching one or more glob patterns
instead. `*`, `?` and `[...]` match within one path element, like `path.match`,
and a whole `**` element matches any number of elements. A pattern that names a
directory matches everything below it. The filesystem is rooted at the common
literal prefix of the patterns.

```v ignore
const web = $embed_files('web/**/*.html', 'web/**/*.css')
```

Paths are relative to the source file, and support the same `@VEXEROOT`,
`@VMODROOT`, `@DIR`, `$d` and `$env` compile time parts as `$embed_file`.

Names starting with `.` or `_` are skipped, including their subdirectories. Pass
`all` to include them: `$embed_dir('assets', all)`. Symbolic links and other
non-regular files are skipped.

Both forms follow the same rules as `$embed_file`. Android and `wasm32` builds
embed the bytes even without `-prod`. The file list is fixed at build time.
When the bytes are embedded, `EmbeddedFS.live()` returns the same static filesystem.

Builds that store absolute paths read the contents from disk on first use.
In these builds, `EmbeddedFS.live()` returns a view that rescans the source directory
on every use with the same patterns and hidden-file rules, so added and removed
files appear too.

`EmbeddedFS` implements the `io.fs` interfaces (`FS`, `ReadFileFS`, `ReadDirFS`,
`StatFS` and `SubFS`), so every `io.fs` helper works with it.

`io.fs` also has `dir(path)`, which adapts a host directory to the same
interfaces, so one program can read a directory in development and an embedded
tree in production. `http.file_server` serves either over HTTP, and a `veb` app
can mount one with `handle_static_fs` or `mount_static_fs_at`:

```v ignore
import io.fs
import net.http
import v.embed_file

const web = $embed_dir('web/dist')

fn main() {
	mut server := http.Server{
		handler: http.file_server(web, http.FileServerOptions{
			spa: true
		})
	}
	server.listen_and_serve()
}
```

`http.file_server` handles `index.html`, optional directory listings, SPA
fallback, `ETag`/`If-None-Match`, `Cache-Control`, byte ranges and
pre-compressed siblings (`foo.gz`, `foo.zst`, `foo.br`).

#### `$tmpl` for embedding and parsing V template files

V has a simple template language for text and html templates, and they can easily
be embedded via `$tmpl('path/to/template.txt')`:
the path can also come from a compile-time string expression like concatenation,
`os.path_separator`, or `os.join_path(...)`.

Inside a template interpolation, braces in string and rune literals are part of the literal.
For example, `` ${'abc'.contains_u8(`{`)} `` renders `false`.

```v ignore
fn build() string {
	name := 'Peter'
	age := 25
	numbers := [1, 2, 3]
	return $tmpl('1.txt')
}

fn main() {
	println(build())
}
```

1.txt:

```
name: @name

age: @age

numbers: @numbers

@for number in numbers
  @number
@end
```

output:

```
name: Peter

age: 25

numbers: [1, 2, 3]

1
2
3
```

See more [details](https://github.com/vlang/v/blob/master/vlib/v/TEMPLATES.md)

#### `$html` for escaped HTML templates

`$html('path/to/template.html')` renders a template and returns a trusted
`html.Html` value. `Html` is a nominal struct, not a `string` alias: a plain `string`
cannot be passed where `html.Html` is expected. Use `h.str()` to get the underlying
string, and `html.raw(s)` to construct a trusted value. `${expr}` interpolations are
HTML-escaped. `$html` has one value syntax: `@{expr}` is veb's spelling and is
rejected with a diagnostic — write `${expr}` instead. To emit trusted markup, mark it
explicitly with `html.raw(...)`:

```v ignore
import x.templating.html

fn render(name string) html.Html {
	return $html('page.html', name)
}

fn main() {
	println(render('<b>'))
}
```

page.html:

```html
@params name string
<h1>${name}</h1>
```

output:

```html
<h1>&lt;b&gt;</h1>
```

To emit a literal `${...}`, write `$${...}`: `$$` is a literal dollar, and the
following `{...}` is plain text. A `$` not followed by `{` is already literal (`$5`).
HTML comments in `.html` templates, including multi-line comments, are literal:
`${...}` and `@{...}` inside `<!-- ... -->` are not interpolated. In `.html`
templates, `@(...)` and a bare `@name` are rejected like `@{...}`; write `@@` for a
literal `@`. A `.txt`/`.svg` file passed to `$html` is compiled in simple text mode:
`${...}` is still escaped, but `@html(...)` is literal and the `@` diagnostics above
do not run. `@endif` and `@endfor` are accepted as aliases of `@end`.
`@js`/`@css` are `$tmpl`/veb conveniences, not `$html` directives: write
`<script src="...">` / `<link rel="stylesheet" href="...">` explicitly. `@import`
inside `<style>` is plain CSS.
The module must be imported; it can be aliased (`import x.templating.html as thtml`),
and the generated call uses that alias. Template bodies and `@params` are compiled
in the caller's file, so they see the caller's imports too: a template that uses
`html.raw`/`html.Html` needs the caller to import the module as `html` (or to use
the same alias consistently). For a template shared by callers with different
aliases, pass trusted values as params and keep one alias for the `html.Html`
parameter type, or use a wrapper module. `$html` is a fixed spelling — there is no
`$thtml.html`. `$html` is compile-time only: the path must be a string literal, a
`const`/local with a known compile-time value, or a `+` of those. `$html` keeps
HTML literal: veb's tag sugar (`.class {`, `#id {`, `span.class {`) is not active
there. `$html` and `@html` name the template file exactly, extension included
(`$html('page.html')`, `@html('card.html', item)`); nothing is appended, and a missing
extension is reported with the intended name as a hint. Both resolve the path relative
to the calling file (`$html`) or the including template (`@html`), then try that
directory's `templates/` subdirectory, the nearest `templates/` root, and the nearest
`v.mod` root. The veb `%key`
translation shorthand is not expanded; use `${veb.tr(...)}` explicitly if you need
it. `$tmpl` keeps its raw semantics.
`x.templating.html` and `encoding.html` both bind the default alias `html`; import
one of them with `as` when a file needs both.

#### Typed templates: `@params` and `@html`

Every `$html` template becomes a function. An `$html` template whose first non-comment,
non-blank line is `@params` declares its parameter list; without `@params` the template
is a zero-argument function and cannot see the caller's locals. Passing arguments to a
template without `@params` is a compile-time error. The `@params` line is not rendered.
Only one `@params` line is allowed; a second one is a compile-time error. A leading HTML
comment may precede it; a trailing `//` comment on the `@params` line is ignored:

```html
@params name string, count int
<h1>${name}</h1><p>${count}</p>
```

```v ignore
import x.templating.html

out := $html('page.html', '<b>', 3)
// <h1>&lt;b&gt;</h1><p>3</p>
```

A `$html` template is emitted as a private function once per calling
file, so calling it several times does not duplicate code. The parameters use
ordinary V syntax on a single line, including a trailing `@[params]` struct for
named slots. Multi-line `@params` declarations and `/* ... */` block comments are
not supported:

```html
@params page &Page, layout Layout
<main>${layout.content}</main>
@if sidebar := layout.sidebar
<aside>${sidebar}</aside>
@end
```

```v ignore
@[params]
struct Layout {
	title   string
	content html.Html
	sidebar ?html.Html
}

$html('layout.html', page, title: page.title, content: html.raw('<b>body</b>'))
```

Nested typed partials use `@html`:

```html
@params items []Card
<ul>
@for item in items
@html('card.html', item)
@end
</ul>
```

A partial without `@params` is called with no arguments; to pass arguments it must
declare `@params`. `$html` has no `@include`: that directive is a textual paste that
reads the caller's locals, so `$html` rejects it. Use `@html(...)` for typed partials;
`@include` remains available in `$tmpl`/`$veb.html`. `@html`
resolves the path relative to the including template, with a fallback to the nearest
`templates/` root, and is available in `$html` templates only. `@html` calls are
line-based; a call spanning multiple lines is not supported. A nested `$html`/`$tmpl` call
inside a template body (including `${...}`) is not supported: V does not parse a `$`
intrinsic inside string interpolation, so the compiler reports it and asks for
`@html`. `$tmpl` and `$veb.html` keep their untyped behavior; inside a `$tmpl` body use
`@include`.

An optional `?html.Html` is trusted when present and renders as an empty string when
it is `none`, so `${layout.sidebar}` needs no `@if` guard. A `?string` is escaped, and
a `none` of any type renders as an empty string.

`${...}` inside `<script>` or `<style>` is HTML-escaped, not JS/CSS-string-escaped,
so do not use it to build a JS/CSS string literal. Interpolate an already-safe literal
with `${html.raw(js_literal)}` (the value is trusted and emitted verbatim), or build
the script/style outside the template. `html.Html` and `veb.RawHtml` are distinct
trust types: `$veb.html` trusts only `veb.RawHtml`, so an `html.raw(...)` value passed
to `$veb.html` is escaped; convert explicitly when mixing the two primitives.

#### `$env`

```v
module main

fn main() {
	compile_time_env := $env('ENV_VAR')
	println(compile_time_env)
}
```

V can bring in values at compile time from environment variables.
`$env('ENV_VAR')` can also be used in top-level `#flag` and `#include` statements:
`#flag linux -I $env('JAVA_HOME')/include`.
In a `#flag`, spaces in an environment value stay within one compiler argument.
V expands each `$env` in the directive once, including inside a quoted path.

#### `$d`

V can bring in values at compile time from `-d ident=value` flag defines, passed on
the command line to the compiler. You can also pass `-d ident`, which will have the
same meaning as passing `-d ident=true`.

The `-ownership` compiler mode supplies `ownership` as a target-visible custom option.
This enables `$if ownership ? {}` branches and includes `*_d_ownership.v` files.

To get the value in your code, use: `$d('ident', default)`, where `default`
can be `false` for booleans, `0` or `123` for i64 numbers, `0.0` or `113.0`
for f64 numbers, `'a string'` for strings.

When a flag is not provided via the command line, `$d()` will return the `default`
value provided as the *second* argument.

```v
module main

const my_i64 = $d('my_i64', 1024)

fn main() {
	compile_time_value := $d('my_string', 'V')
	println(compile_time_value)
	println(my_i64)
}
```

Running the above with `v run .` will output:
```
V
1024
```

Running the above with `v -d my_i64=4096 -d my_string="V rocks" run .` will output:
```
V rocks
4096
```

Here is an example of how to use the default values, which have to be *pure* literals:
```v
fn main() {
	val_str := $d('id_str', 'value') // can be changed by providing `-d id_str="my id"`
	val_f64 := $d('id_f64', 42.0) // can be changed by providing `-d id_f64=84.0`
	val_i64 := $d('id_i64', 56) // can be changed by providing `-d id_i64=123`
	val_bool := $d('id_bool', false) // can be changed by providing `-d id_bool=true`
	val_char := $d('id_char', `f`) // can be changed by providing `-d id_char=v`
	println(val_str)
	println(val_f64)
	println(val_i64)
	println(val_bool)
	println(rune(val_char))
}
```

`$d('ident','value')` can also be used in top-level statements like `#flag` and `#include`:
`#flag linux -I $d('my_include','/usr')/include`. The default value for `$d` when used in these
statements should be literal `string`s.

`$d('ident', false)` can also be used inside `$if $d('ident', false) {` statements,
granting you the ability to selectively turn on/off certain sections of code, at compile
time, without modifying your source code, or keeping different versions of it.

#### `$compile_error` and `$compile_warn`

These two comptime functions are very useful for displaying custom errors/warnings during
compile time.

Top-level compile errors and warnings in imported modules are evaluated even when none of their
functions is called.

Both receive as their only argument a string literal that contains the message to display:

```v failcompile nofmt
// x.v
module main

$if linux {
    $compile_error('Linux is not supported')
}

fn main() {
}

$ v run x.v
x.v:4:5: error: Linux is not supported
    2 |
    3 | $if linux {
    4 |     $compile_error('Linux is not supported')
      |     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    5 | }
    6 |
```

### Compile time types

Compile time types group multiple types into a general higher-level type. This is useful in
functions with generic parameters, where the input type must have a specific property, for example
the `.len` attribute in arrays.

V supports the following compile time types:

- `$alias` => matches [Type aliases](#type-aliases).
- `$array` => matches [Arrays](#arrays) and [Fixed Size Arrays](#fixed-size-arrays).
- `$array_dynamic` => matches [Arrays](#arrays), but not [Fixed Size Arrays](#fixed-size-arrays).
- `$array_fixed` => matches [Fixed Size Arrays](#fixed-size-arrays), but not [Arrays](#arrays)
- `$enum` => matches [Enums](#enums).
- `$float` => matches `f32`, `f64` and float literals.
- `$function` => matches [Function Types](#function-types).
- `$int` => matches `int`, `i8`, `i16`, `i32`, `i64`, `u8`, `u16`, `u32`, `u64`, `uint`
  and integer literals.
- `$interface` => matches [Interfaces](#interfaces).
- `$map` => matches [Maps](#maps).
- `$option` => matches [Option Types](#optionresult-types-and-error-handling).
- `$shared` => matches [Shared Types](#shared-objects).
- `$struct` => matches [Structs](#structs).
- `$sumtype` => matches [Sum Types](#sum-types).
- `$string` => matches [Strings](#strings).
- `$pointer` => matches [Reference Types](#references).
- `$voidptr` => matches C's `void*`.

### Environment specific files

If a file has an environment-specific suffix, it will only be compiled for that environment.

- `.js.v` => will be used only by the JS backend. These files can contain JS. code.
- `.c.v` => will be used only by the C backend. These files can contain C. code.
- `.native.v` => will be used only by V's native backend.
- `_nix.c.v` => will be used only on Unix systems (non Windows).
- `_bsd.c.v` => will be used only on macOS, FreeBSD, OpenBSD, NetBSD, and DragonFly.
- `_${os}.c.v` => will be used only on the specific `os` system.
  For example, `_windows.c.v` will be used only when compiling on Windows, or with `-os windows`.
- `_default.c.v` => will be used only if there is NOT a more specific platform file.
  For example, if you have both `file_linux.c.v` and `file_default.c.v`,
  and you are compiling for linux, then only `file_linux.c.v` will be used,
  and `file_default.c.v` will be ignored.
  BSD-specific files are ordered from most to least specific as
  `_${os}.c.v`, `_bsd.c.v`, `_nix.c.v`, then `_default.c.v`.

Here is a more complete example:

`main.v`:

```v ignore
module main
fn main() { println(message) }
```

`main_default.c.v`:

```v ignore
module main
const message = 'Hello world'
```

`main_linux.c.v`:

```v ignore
module main
const message = 'Hello linux'
```

`main_windows.c.v`:

```v ignore
module main
const message = 'Hello windows'
```

With the example above:

- when you compile for Windows, you will get `Hello windows`
- when you compile for Linux, you will get `Hello linux`
- when you compile for any other platform, you will get the
  non specific `Hello world` message.

- `_d_customflag.v` => will be used *only* if you pass `-d customflag` to V.
  That corresponds to `$if customflag ? {}`, but for a whole file, not just a
  single block. `customflag` should be a snake_case identifier, it can not
  contain arbitrary characters (only lower case latin letters + numbers + `_`).
  > **Note**
  >
  > A combinatorial `_d_customflag_linux.c.v` postfix will not work.
  > If you do need a custom flag file, that has platform dependent code, use the
  > postfix `_d_customflag.v`, and then use platform dependent compile time
  > conditional blocks inside it, i.e. `$if linux {}` etc.

- `_notd_customflag.v` => similar to _d_customflag.v, but will be used
  *only* if you do NOT pass `-d customflag` to V.

See also [Cross Compilation](#cross-compilation).

## Debugger

To use the native *V debugger*, add the `$dbg` statement to your source, where you
want the debugger to be invoked.

```v
fn main() {
	a := 1
	$dbg;
}
```

Running this V code, you will get the debugger REPL break when the execution
reaches the `$dbg` statement.

```
$ v run example.v
Break on [main] main in example.v:3
example.v:3 vdbg>
```

At this point, execution is halted, and the debugger is now available.

To see the available commands, type
?, h or help. (Completion for commands works - Non-Windows only)

```
example.v:3 vdbg> ?
vdbg commands:
  anon?                 check if the current context is anon
  bt                    prints a backtrace
  c, continue           continue debugging
  generic?              check if the current context is generic
  heap                  show heap memory usage
  h, help, ?            show this help
  l, list [lines]       show some lines from current break (default: 3)
  mem, memory           show memory usage
  method?               check if the current context is a method
  m, mod                show current module name
  p, print <var>        prints an variable
  q, quit               exits debugging session in the code
  scope                 show the vars in the current scope
  u, unwatch <var>      unwatches a variable
  w, watch <var>        watches a variable
```

Lets try the `scope` command, to inspect the current scope context.

```
example.v:3 vdbg> scope
a = 1 (int)
```

Cool! We have the variable name, its value and its type name.

What about printing only a variable, not the whole scope?

Just type `p a`.

To watch a variable by its name, use:

`w a` (where `a` is the variable name)

To stop watching the variable (`unwatch` it), use `u a`.

Lets see more one example:

```
fn main() {
	for i := 0; i < 4; i++ {
		$dbg
	}
}
```

Running again, we'll get:
`Break on [main] main in example.v:3`

If we want to read the source code context, we can use the `l` or `list` command.

```
example.v:3 vdbg> l
0001  fn main() {
0002    for i := 0; i < 4; i++ {
0003>           $dbg
0004    }
0005  }
```

The default is read 3 lines before and 3 lines after, but you can
pass a parameter to the command to read more lines, like `l 5`.

Now, lets watch the variable changing on this loop.

```
example.v:3 vdbg> w i
i = 0 (int)
```

To continue to the next breakpoint, type `c` or `continue` command.

```
example.v:3 vdbg> c
Break on [main] main in example.v:3
i = 1 (int)
```

`i` and it's value is automatically printed, because it is in the watch list.

To repeat the last command issued, in this case the `c` command,
just hit the *enter* key.

```
example.v:3 vdbg>
Break on [main] main in example.v:3
i = 2 (int)
example.v:3 vdbg>
Break on [main] main in example.v:3
i = 3 (int)
example.v:3 vdbg>
```

You can also see memory usage with `mem` or `memory` command, and
check if the current context is an anon function (`anon?`), a method (`method?`)
or a generic method (`generic?`) and clear the terminal window (`clear`).

## Call stack

You can also show the current call stack with `v.debug`.

To enable this feature, add the `-d callstack` switch when building or running
your code:

```v
import v.debug

fn test(i int) {
	if i > 9 {
		debug.dump_callstack()
	}
}

fn do_something() {
	for i := 0; i <= 10; i++ {
		test(i)
	}
}

fn main() {
	do_something()
}
```

```
$ v -d callstack run example.v
Backtrace:
--------------------------------------------------
example.v:16   | > main.main
example.v:11   |  > main.do_something
example.v:5    |   > main.test
--------------------------------------------------
```

The locations identify the active V call sites. Calls that have returned are removed,
and each thread keeps its own stack. Evaluating a nested call in an argument records
that argument's call site without adding a second frame for the same caller.

## Trace

Another feature of `v.debug` is the possibility to add hook functions
before and after each function call.

To enable this feature, add the `-d trace` switch when building or running
your code:

```v
import v.debug

fn main() {
	hook1 := debug.add_before_call(fn (fn_name string) {
		println('> before ${fn_name}')
	})
	hook2 := debug.add_after_call(fn (fn_name string) {
		println('> after ${fn_name}')
	})
	anon := fn () {
		println('call')
	}
	anon()

	// optionally you can remove the hooks:
	debug.remove_before_call(hook1)
	debug.remove_after_call(hook2)
	anon()
}
```

```
$ v -d trace run example.v
> before anon
call
> after anon
call
```

## Memory-unsafe code

Sometimes for efficiency you may want to write low-level code that can potentially
corrupt memory or be vulnerable to security exploits. V supports writing such code,
but not by default.

V requires that any potentially memory-unsafe operations are marked intentionally.
Marking them also indicates to anyone reading the code that there could be
memory-safety violations if there was a mistake.

Examples of potentially memory-unsafe operations are:

* Pointer arithmetic
* Pointer indexing
* Conversion to pointer from an incompatible type
* Calling certain C functions, e.g. `free`, `strlen` and `strncmp`.

To mark potentially memory-unsafe operations, enclose them in an `unsafe` block:

```v wip
// allocate 2 uninitialized bytes & return a reference to them
mut p := unsafe { malloc(2) }
p[0] = `h` // Error: pointer indexing is only allowed in `unsafe` blocks
unsafe {
    p[0] = `h` // OK
    p[1] = `i`
}
p++ // Error: pointer arithmetic is only allowed in `unsafe` blocks
unsafe {
    p++ // OK
}
assert *p == `i`
```

Unlike in C, fixed arrays do not decay to pointers. For pointer arithmetic over a fixed array,
take the address of an element (or cast the array's address) inside `unsafe`.
Subtracting two pointers gives the distance in elements:

```v
values := [3, 5, 7]!
p := unsafe { &values[0] + 2 }
assert unsafe { *p } == 7
assert unsafe { p - &values[0] } == 2
q := unsafe { &int(&values) + 1 }
assert unsafe { *q } == 5
assert unsafe { q[-1] } == 3 // The preceding element still belongs to values.
```

Best practice is to avoid putting memory-safe expressions inside an `unsafe` block,
so that the reason for using `unsafe` is as clear as possible. Generally any code
you think is memory-safe should not be inside an `unsafe` block, so the compiler
can verify it.

`v vet -u` reports `unsafe { ... }` blocks that the compiler accepts without `unsafe`:
each candidate block is unwrapped and checked again, and only a check that adds no
diagnostic counts as unnecessary. `v vet -u -fix` removes those blocks and reformats
the file, keeping the result only if it still checks like the original.

If you suspect your program does violate memory-safety, you have a head start on
finding the cause: look at the `unsafe` blocks (and how they interact with
surrounding code).

### Checked unsafe mode

`v -checked-unsafe ...` keeps the runtime bounds checks that `unsafe` blocks and
`@[direct_array_access]` functions normally skip. Array, fixed array and string
indexing inside `unsafe` still validates its index, so an out-of-bounds access
panics instead of reading or writing adjacent memory. The mode is off by
default, changes no semantics of valid accesses, and is meant for tests, fuzzing
and hardening builds. It composes with `-gc none` and with sanitizer flags
(`-cflags -fsanitize=address`), overrides `-no-bounds-checking`, and does not
affect `C.` calls, except for the native backend checks described below.

With the C backend and `-gc none`, the mode also checks manual memory
management: V allocations are tracked, so double frees, invalid frees and
use-after-free accesses panic instead of corrupting memory, and indexing also
validates the final address against the tracked allocation, so a corrupted or
torn array or string header cannot turn the length check into an out-of-bounds
access. The native backends (`-b amd64`, `-b arm64`) also use the checked
allocator, and validate pointer accesses (`p[i]`, `*p`, `p.field`) against it,
so an out-of-bounds or use-after-free pointer access panics instead of touching
adjacent or stale memory. Native Boehm support is currently macOS arm64 only;
only builds with an actual garbage collector, `-prealloc` or `-freestanding`
drop the checked allocator and keep the index bounds checks only.

Explicit `C.malloc` and `C.free` calls keep using the C heap and are not
tracked. Free such memory with `C.free`: passing it to V's `free` panics, unless
the program is built with `-d checked_unsafe_allow_foreign_free`.

Both the C and native backends validate pointer field accesses (`p.field`)
against the tracked allocation, so reading or writing a field after `free`
panics instead of touching stale memory.

The native backends also check the buffer arguments of well-known C calls:
`memcpy`, `memmove`, `memset`, `memcmp`, `strncpy`, `snprintf`, `vsnprintf`,
`read`, `pread`, `write`, `pwrite`, `recv`, `recvfrom`, `send`, `sendto`,
`fread`, `fwrite`, `fgets`, `getcwd` and `readlink`.

Indirect calls on the native backends must target an executable segment of a
loaded module or a closure thunk page, and not a null or very low address, a V
allocation, a V global, or the interior of a V function body. This accepts
closures, C functions and functions found at run time with `dl.sym`, while
rejecting unmapped addresses, data segments and other non-executable memory.
Checked builds track up to 1024 closure pages. Registering another page beyond
that limit stops the program with a diagnostic.

The checks are best effort: C libraries stay unchecked and a pointer read back
from memory has lost its origin.

> [!NOTE]
> This is work in progress.

### Static analysis lint

Run `v -static-analysis -check main.v` to check the primary source file.
This optional pass tracks simple integer constants and warns about division or
remainder by literal zero and negative constant shift counts. It leaves autofree
insertion and generated code unchanged. The pass is off by default. Use
`-static-analysis=no` to disable it explicitly.

## Structs with reference fields

Structs with references require explicitly setting the initial value to a
reference value unless the struct already defines its own initial value.

Zero-value references, or nil pointers, will **NOT** be supported in the future,
for now data structures such as Linked Lists or Binary Trees that rely on reference
fields that can use the value `0`, understanding that it is unsafe, and that it can
cause a panic.

A null reference has to be written as `unsafe { nil }`: outside `unsafe`, the compiler
rejects direct `nil`, `0`, `voidptr(0)`, `C.NULL` and compile-time zero constants
where a non-option reference is expected.
An explicit pointer cast also requires `unsafe` for a null reference.
For example, the compiler rejects `&Node(nil)` and accepts `&Node(unsafe { nil })`.
The same rule applies to explicitly typed global initializers when globals are enabled.
Raw `voidptr` targets, C declarations, `.c.v` files and translated code retain their
C interop rules. Comparisons with null values and optional references remain accepted.

A function that returns a reference must not return a null one, because its callers
expect a valid value. The compiler rejects a function that is not `@[unsafe]` and returns
`unsafe { nil }`, a `nil` inside an `unsafe` block, or a null cast such as `&Node(0)`
as a non-option reference. Return `?&T` with `none` instead, or mark the function
`@[unsafe]` so that its callers have to check the result inside `unsafe`.
`voidptr`, `&u8`, `&char` and C struct (`&C.T`) results are not affected.
Dereferencing such a null value, like `*unsafe { nil }`, is an error too.

```v
struct Item {
	id int
}

fn find(items []&Item, id int) ?&Item {
	for item in items {
		if item.id == id {
			return item
		}
	}
	return none
}

@[unsafe]
fn find_or_nil(items []&Item, id int) &Item {
	return find(items, id) or { unsafe { nil } }
}

items := [&Item{
	id: 1
}]
assert find(items, 2) == none
assert isnil(unsafe { find_or_nil(items, 2) })
```

```v
struct Node {
	a &Node
	b &Node = unsafe { nil } // Auto-initialized to nil, use with caution!
}

// Reference fields must be initialized unless an initial value is declared.
// Nil is OK but use with caution, it's a nil pointer.
foo := Node{
	a: unsafe { nil }
}
bar := Node{
	a: &foo
}
baz := Node{
	a: unsafe { nil }
	b: unsafe { nil }
}
qux := Node{
	a: &foo
	b: &bar
}
println(baz)
println(qux)
```

## sizeof and __offsetof

* `sizeof(Type)` gives the size of a type in bytes.
* `sizeof(value)` gives the size of the value's V type, including when its storage moves to
  the heap.
  Value expressions such as `sizeof(values[0])` and `sizeof(record.field)` use the visible
  local or parameter, including when it shadows a module constant. `sizeof` does not run
  a fixed-array initializer used as its operand.
* `__offsetof(Struct, field_name)` gives the offset in bytes of a struct field.

```v
struct Foo {
	a i32
	b i32
}

assert sizeof(Foo) == 8
assert __offsetof(Foo, a) == 0
assert __offsetof(Foo, b) == 4
```

## Limited operator overloading

Operator overloading defines the behavior of certain binary operators for certain types.
Types in different modules can define their own operators even when their type names match.

```v
struct Vec {
	x int
	y int
}

fn (a Vec) str() string {
	return '{${a.x}, ${a.y}}'
}

fn (a Vec) + (b Vec) Vec {
	return Vec{a.x + b.x, a.y + b.y}
}

fn (a Vec) - (b Vec) Vec {
	return Vec{a.x - b.x, a.y - b.y}
}

fn main() {
	a := Vec{2, 3}
	b := Vec{4, 5}
	mut c := Vec{1, 2}

	println(a + b) // "{6, 8}"
	println(a - b) // "{-2, -2}"
	c += a
	//^^ autogenerated from + overload
	println(c) // "{3, 5}"
}
```

> Operator overloading goes against V's philosophy of simplicity and predictability.
> But since scientific and graphical applications are among V's domains,
> operator overloading is an important feature to have in order to improve readability:
>
> `a.add(b).add(c.mul(d))` is a lot less readable than `a + b + c * d`.

Operator overloading is possible for the following binary operators:
`+, -, *, **, /, %, <, ==`.

Indexing can be overloaded too:

```v oksyntax
struct Buffer {
mut:
	data []int
}

fn (b Buffer) [] (index int) int {
	return b.data[index]
}

fn (mut b Buffer) []= (index int, value int) {
	b.data[index] = value
}
```

Custom types can also opt into multidimensional and slice syntax by taking
`SliceIndex` or `[]SliceIndex`:

```v
struct Tensor {}

fn (t Tensor) [] (parts []SliceIndex) Tensor {
	return t
}

fn main() {
	t := Tensor{}
	_ = t[1..3, ..]
	_ = t[2, 4..8]
}
```

### Implicitly generated overloads

- `==` is automatically generated by the compiler, but can be overridden.

- `!=`, `>`, `<=` and `>=` are automatically generated when `==` and `<` are defined.
  They cannot be explicitly overridden.
- Assignment operators (`*=`, `**=`, `+=`, `/=`, etc) are automatically generated when the
  corresponding operators are defined and the operands are of the same type.
  They cannot be explicitly overridden.

### Restriction

To improve safety and maintainability, operator overloading is limited.

#### Type restrictions

- Overloads of `<` and `==` must return `bool`. A type alias for `bool` is invalid here.
- Enums and interfaces cannot overload operators, but an alias of an enum can.
- Both arguments must have the same type (just like with all operators in V).
- Overloaded operators have to return the same type as the argument
  (the exceptions are `<` and `==`).
- `[]` and `[]=` overloads are only allowed on structs and type aliases.
- `[]` must take exactly one parameter and return a value.
- `[]=` must take exactly a parameter and a value, use a `mut` receiver, and return nothing.
- Use `SliceIndex` or `[]SliceIndex` for slice syntax like `tensor[1..3]`
  or multidimensional syntax like `tensor[1, ..]`.

#### Other restrictions

- Arguments cannot be changed inside overloads.
- Calling other functions inside operator functions is not allowed (**planned**).

## Performance tuning

When compiled with `-prod`, V's generated C code usually performs well. However, in specialized
scenarios, additional compiler flags and attributes can further optimize the executable for
performance, memory usage, or size.

> [!NOTE]
> These are *rarely* needed, and should not be used unless you
> *profile your code*, and then see that there are significant benefits for them.
> To cite GCC's documentation: "Programmers are notoriously bad at predicting
> how their programs actually perform".

| Tuning Operation         | Benefits                        | Drawbacks                                         |
|--------------------------|---------------------------------|---------------------------------------------------|
| `@[inline]`              | Performance                     | Increased executable size                         |
| `@[direct_array_access]` | Performance                     | Safety risks                                      |
| `@[packed]`              | Memory usage                    | Potential performance loss                        |
| `@[minify]`              | Performance, Memory usage       | May break binary serialization/reflection         |
| `_likely_/_unlikely_`    | Performance                     | Risk of negative performance impact               |
| `-fast-math`             | Performance                     | Risk of incorrect mathematical operations results |
| `-d no_segfault_handler` | Compile time, Size              | Loss of segfault trace                            |
| `-cflags -march=native`  | Performance                     | Risk of reduced CPU compatibility                 |
| `-compress`              | Size                            | Harder to debug, extra dependency `upx`           |
| `PGO`                    | Performance, Size               | Usage complexity                                  |

### Tuning operations details

#### `@[inline]`

You can tag functions with `@[inline]`, so the C compiler will try to inline them, which in some
cases, may be beneficial for performance, but may impact the size of your executable.

**When to Use**

- Functions that are called frequently in performance-critical loops.

**When to Avoid**

- Large functions, as it might cause code bloat and actually decrease performance.
- Large functions in `if` expressions - may have negative impact on instructions cache.

#### `@[direct_array_access]`

In functions tagged with `@[direct_array_access]` the compiler will translate array operations
directly into C array operations - omitting bounds checking. This may save a lot of time in a
function that iterates over an array but at the cost of making the function unsafe - unless the
boundaries will be checked by the user.

Element stores remain valid when the right-hand side grows the array.

**When to Use**

- In tight loops that access array elements, where bounds have been manually verified or you are
sure that the access index will be valid.

**When to Avoid**

- Everywhere else.

#### `@[packed]`

The `@[packed]` attribute can be applied to a structure to create an unaligned memory layout,
which decreases the overall memory footprint of the structure. Using the `@[packed]` attribute
may negatively impact performance or even be prohibited on certain CPU architectures.

**When to Use**

- When memory usage is more critical than performance, e.g., in embedded systems.

**When to Avoid**

- On CPU architectures that do not support unaligned memory access or when high-speed memory access
is needed.

#### `@[aligned]`

The `@[aligned]` attribute can be applied to a structure or union to specify a minimum alignment
(in bytes) for variables of that type. Using the `@[aligned]` attribute you can only *increase*
the default alignment. Use `@[packed]` if you want to *decrease* it. The alignment of any struct
or union, should be at least a perfect multiple of the lowest common multiple of the alignments of
all of the members of the struct or union.
Heap-allocated fixed arrays of aligned structs, including fixed-array aliases, keep that alignment.
An aligned local struct also keeps its alignment when the compiler moves it to the heap,
including when using MSVC.

Example:
```v
// Each u16 in the `data` field below, takes 2 bytes, and we have 3 of them = 6 bytes.
// The smallest power of 2, bigger than 6 is 8, i.e. with `@[aligned]`, the alignment
// for the entire struct U16s, will be 8:
@[aligned]
struct U16s {
	data [3]u16
}
```
**When to Use**

- Only if the instances of your types, will be used in performance critical sections, or with
specialised machine instructions, that do require a specific alignment to work.

**When to Avoid**

- On CPU architectures, that do not support unaligned memory access. If you are not working on
performance critical algorithms, you do not really need it, since the proper minimum alignment
is CPU specific, and the compiler already usually will choose a good default for you.

> [!NOTE]
> You can leave out the alignment factor, i.e. use just `@[aligned]`, in which case the compiler
> will align a type to the maximum useful alignment for the target machine you are compiling for,
> i.e. the alignment will be the largest alignment which is ever used for any data type on the
> target machine. Doing this can often make copy operations more efficient, because the compiler
> can choose whatever instructions copy the biggest chunks of memory, when performing copies to or
> from the variables which have types that you have aligned this way.

See also ["What Every Programmer Should Know About Memory", by Ulrich Drepper](https://people.freebsd.org/~lstewart/articles/cpumemory.pdf) .

#### `@[size: N]` and `@[offset: N]`

Use `@[size: N]` on a struct to set its exact size in bytes. Use `@[offset: N]` after a
field to set its byte position from the start of the struct. You can use either attribute
independently. Gaps are padding and do not add fields to reflection or struct literals.

```v
@[size: 16]
struct Header {
	kind u8
	id   u32 @[offset: 8]
}

assert sizeof(Header) == 16
assert __offsetof(Header, id) == 8
```

Use decimal integers from 0 to 2147483647. Fields stay in declaration order and
cannot overlap. An unspecified offset follows the normal alignment rules. Use `@[packed]`
for unaligned fields. The size must fit all fields and be a multiple of the struct alignment,
including any increase from `@[aligned: N]`. Without `@[size]`, V rounds the end of the last
field up to that alignment.

The C, ARM64 and AMD64 backends support explicit layout for non-empty, non-generic V structs
containing only booleans, characters, runes, integers, and floating-point numbers.
Use fixed-width integers for layouts shared between targets since `int` and `uint` vary in size.

#### `@[minify]`

The `@[minify]` attribute can be added to a struct, allowing the compiler to reorder the fields in
a way that minimizes internal gaps while maintaining alignment. Using the `@[minify]` attribute may
cause issues with binary serialization or reflection. Be mindful of these potential side effects
when using this attribute.

**When to Use**

- When you want to minimize memory usage and you're not using binary serialization or reflection.

**When to Avoid**

- When using binary serialization or reflection, as it may cause unexpected behavior.

#### `_likely_/_unlikely_`

`if _likely_(bool expression) {` - hints to the C compiler, that the passed boolean expression is
very likely to be true, so it can generate assembly code, with less chance of branch misprediction.
In the JS backend, that does nothing.

`if _unlikely_(bool expression) {` is similar to `_likely_(x)`, but it hints that the boolean
expression is highly improbable. In the JS backend, that does nothing.

**When to Use**

- In conditional statements where one branch is clearly more frequently executed than the other.

**When to Avoid**

- When the prediction can be wrong, as it might cause a performance penalty due to branch
misprediction.

#### `-fast-math`

This flag enables optimizations that disregard strict compliance with the IEEE standard for
floating-point arithmetic. While this could lead to faster code, it may produce incorrect or
less accurate mathematical results.

The full specter of math operations that `-fast-math` affects can be found
[here](https://clang.llvm.org/docs/UsersManual.html#cmdoption-ffast-math).

**When to Use**

- In applications where performance is more critical than precision, like certain graphics
rendering tasks.

**When to Avoid**

- In applications requiring strict mathematical accuracy, such as scientific simulations or
financial calculations.

#### `-d no_segfault_handler`

Using this flag omits the segfault handler, reducing the executable size and potentially improving
compile time. However, in the case of a segmentation fault, the output will not contain stack trace
information, making debugging more challenging. A stack overflow (for example from unbounded
recursion) is then also no longer reported as `V panic: stack overflow`.

On Windows, V reserves exception handling stack space for the main thread and threads
started with `spawn`. An overflow-only vectored handler writes `V panic: stack overflow` to
stderr and terminates the process with a nonzero exit code, even with `-d no_backtrace`.
Other exceptions continue to their existing handlers.
Address, Thread, Memory, and HWAddress sanitizer builds leave stack overflow handling to
the sanitizer runtime.

On macOS, signal handlers installed before V starts retain precedence, including TCC's
backtrace handlers. V reports stack overflows when the signal still has its default disposition;
compile with `-cc clang` to use this reporter without TCC's earlier handlers.

**When to Use**

- In small, well-tested utilities where a stack trace is not essential for debugging.

**When to Avoid**

- In large-scale, complex applications where robust debugging is required.

#### `-cflags -march=native`

This flag directs the C compiler to generate instructions optimized for the host CPU. This can
improve performance but will produce an executable incompatible with other/older CPUs.

**When to Use**

- When the software is intended to run only on the build machine or in a controlled environment
with identical hardware.

**When to Avoid**

- When distributing the software to users with potentially older CPUs.

#### `-compress`

This flag executes `upx` to compress the resultant executable, reducing its size by around 50%-70%.
The executable will be uncompressed at runtime, so it will take a bit more time to start.
It will also take extra RAM initially, as the compressed version of the app will be loaded into
memory, and then expanded to another chunk of memory.
Debugging such an application can be a bit harder, if you do not account for it.
Some antivirus programs also use heuristics, that trigger more often for compressed applications.

**When to Use**

- For really tiny environments, where the size of the executable on the file system,
or when deploying is important (docker containers, rescue disks etc).

**When to Avoid**

- When you need to debug the application
- When the app's startup time is extremely important (where 1-2ms can be meaningful for you)
- When you can not afford to allocate more memory during application startup
- When you are deploying an app to users with antivirus software that could misidentify your
app as malicious, just because it decompresses its code at runtime.

#### PGO (Profile-Guided Optimization)

PGO allows the compiler to optimize code based on its behavior during sample runs. This can improve
performance and reduce the size of the output executable, but it adds complexity to the build
process.

**When to Use**

- For performance-critical applications where the added build complexity is justifiable.

**When to Avoid**

- For small, short-lived, or rapidly-changing projects where the added build complexity isn't
justified.

**PGO with Clang**

This is an example bash script you can use to optimize your CLI V program without user interactions.
In most cases, you will need to change this script to make it suitable for your particular program.

```bash
#!/usr/bin/env bash

# Get the full path to the current directory
CUR_DIR=$(pwd)

# Remove existing PGO data
rm -f *.profraw
rm -f default.profdata

# Initial build with PGO instrumentation
v -cc clang -prod -cflags -fprofile-generate -o pgo_gen .

# Run the instrumented executable 10 times
for i in {1..10}; do
    ./pgo_gen
done

# Merge the collected data
llvm-profdata merge -o default.profdata *.profraw

# Compile the optimized version using the PGO data
v -cc clang -prod -cflags "-fprofile-use=${CUR_DIR}/default.profdata" -o optimized_program .

# Remove PGO data and instrumented executable
rm *.profraw
rm pgo_gen
```

## Atomics

V has no special support for atomics yet, nevertheless it's possible to treat variables as atomics
by [calling C](#v-and-c) functions from V. The standard C11 atomic functions like `atomic_store()`
are usually defined with the help of macros and C compiler magic to provide a kind of
*overloaded C functions*.
Since V does not support overloading functions by intention there are wrapper functions defined in
C headers named `atomic.h` that are part of the V compiler infrastructure.

There are dedicated wrappers for all unsigned integer types and for pointers.
(`u8` is not fully supported on Windows) &ndash; the function names include the type name
as suffix. e.g. `C.atomic_load_ptr()` or `C.atomic_fetch_add_u64()`.

To use these functions the C header for the used OS has to be included and the functions
that are intended to be used have to be declared. Example:

```v globals
$if windows {
	#include "@VEXEROOT/thirdparty/stdatomic/win/atomic.h"
} $else {
	#include "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"
}

// declare functions we want to use - V does not parse the C header
fn C.atomic_store_u32(&u32, u32)
fn C.atomic_load_u32(&u32) u32
fn C.atomic_compare_exchange_weak_u32(&u32, &u32, u32) bool
fn C.atomic_compare_exchange_strong_u32(&u32, &u32, u32) bool

const num_iterations = 10000000

// see section "Global Variables" below
__global (
	atom u32 // ordinary variable but used as atomic
)

fn change() int {
	mut races_won_by_change := 0
	for {
		mut cmp := u32(17) // addressable value to compare with and to store the found value
		// atomic version of `if atom == 17 { atom = 23 races_won_by_change++ } else { cmp = atom }`
		if C.atomic_compare_exchange_strong_u32(&atom, &cmp, 23) {
			races_won_by_change++
		} else {
			if cmp == 31 {
				break
			}
			cmp = 17 // re-assign because overwritten with value of atom
		}
	}
	return races_won_by_change
}

fn main() {
	C.atomic_store_u32(&atom, 17)
	t := spawn change()
	mut races_won_by_main := 0
	mut cmp17 := u32(17)
	mut cmp23 := u32(23)
	for i in 0 .. num_iterations {
		// atomic version of `if atom == 17 { atom = 23 races_won_by_main++ }`
		if C.atomic_compare_exchange_strong_u32(&atom, &cmp17, 23) {
			races_won_by_main++
		} else {
			cmp17 = 17
		}
		desir := if i == num_iterations - 1 { u32(31) } else { u32(17) }
		// atomic version of `for atom != 23 {} atom = desir`
		for !C.atomic_compare_exchange_weak_u32(&atom, &cmp23, desir) {
			cmp23 = 23
		}
	}
	races_won_by_change := t.wait()
	atom_new := C.atomic_load_u32(&atom)
	println('atom: ${atom_new}, #exchanges: ${races_won_by_main + races_won_by_change}')
	// prints `atom: 31, #exchanges: 10000000`)
	println('races won by\n- `main()`: ${races_won_by_main}\n- `change()`: ${races_won_by_change}')
}
```

In this example both `main()` and the spawned thread `change()` try to replace a value of `17`
in the global `atom` with a value of `23`. The replacement in the opposite direction is
done exactly 10000000 times. The last replacement will be with `31` which makes the spawned
thread finish.

It is not predictable how many replacements occur in which thread, but the sum will always
be 10000000. (With the non-atomic commands from the comments the value will be higher or the program
will hang &ndash; dependent on the compiler optimization used.)

## Global Variables

By default V does not allow global variables. However, in low-level applications they have their
place so their usage can be enabled with the compiler flag `-enable-globals`.
Declarations of global variables must be surrounded with a `__global ( ... )`
specification &ndash; as in the example [above](#atomics).

An initializer for global variables must be explicitly converted to the
desired target type. If no initializer is given a default initialization is done.
Option and result globals can also be declared by type, such as `__global current ?int`
and `__global status !int`, and assigned or reassigned later.
Global map references can be initialized with empty or populated map literals, such as
`&map[string]bool{}` or `&{'enabled': true}`. The referenced map is allocated and initialized
before the declaring module's `init()` function runs. A global array initializer can
use `index` in its `init:` expression, as in `[]int{len: 2, init: index + 10}`.
Use `const` after `__global` (or inside the `__global ( ... )` block) when the symbol
must stay a true C-level constant. Non-extern const globals currently require an explicit
initializer that can be emitted directly in C global scope.
Some objects like semaphores and mutexes require an explicit initialization *in place*, i.e.
not with a value returned from a function call but with a method call by reference.
A separate `init()` function can be used for this purpose &ndash; it will be called before `main()`:

```v globals
import sync

__global (
	sem   sync.Semaphore // needs initialization in `init()`
	mtx   sync.RwMutex // needs initialization in `init()`
	f1    = f64(34.0625) // explicitly initialized
	shmap shared map[string]f64 // initialized as empty `shared` map
	f2    f64 // initialized to `0.0`
)

fn init() {
	sem.init(0)
	mtx.init()
}
```

Be aware that in multi threaded applications the access to global variables is subject
to race conditions. There are several approaches to deal with these:

- use `shared` types for the variable declarations and use `lock` blocks for access.
  This is most appropriate for larger objects like structs, arrays or maps.
- handle primitive data types as "atomics" using special C-functions (see [above](#atomics)).
- use explicit synchronization primitives like mutexes to control access. The compiler
  cannot really help in this case, so you have to know what you are doing.
- don't care &ndash; this approach is possible but makes only sense if the exact values
  of global variables do not really matter. An example can be found in the `rand` module
  where global variables are used to generate (non cryptographic) pseudo random numbers.
  In this case data races lead to random numbers in different threads becoming somewhat
  correlated, which is acceptable considering the performance penalty that using
  synchronization primitives would represent.

A global declared in the current module keeps its own type when another module
declares a constant with the same name.

### Shadowing a global

A local variable may not reuse the name of a global. A global's bare name is visible
everywhere, including in modules that never import the one declaring it, so the two
names are not as far apart as they look.

Where the global belongs to another module, the local does not merely shadow it, it
loses: the declaration is ignored and every use of that name, including the ones that
look like reads of the local, means the global. The code then does something other
than it reads, with nothing to point at.

V rejects it:

```
error: variable `devices` shadows a global variable
```

The fix is to rename the local, giving it a name that says what it holds:

```v ignore
__global (
	devices []&Device
)

fn mount_dev(root &Node) bool {
	// Was `devices`, which silently meant the global above.
	dev_dir := get_node(root, '/dev') or { return false }
	dev_dir.parent = root
	return true
}
```

The check covers every source-level local binding: declaration targets, function and
lambda parameters, `for` variables, `if` guards, `select` receive declarations, and
compile-time `\$for` variables. Each name is checked, so both targets of
`value, devices := make_pair()` are covered. A name that shadows nothing, and `_`, are
left alone.

Only code the project owns is checked, which for a directory build means the whole
project, not just the file named on the command line. An installed dependency is left
alone: its author cannot see the globals your program declares, so a local of theirs
that happens to collide will not stop your build.

## Static Variables

V also supports *static variables*, which are like *global variables*, but
available only *inside* a single unsafe function (you can look at them as
namespaced globals). Taking the address of a static variable preserves its storage
across calls.

Note: their use is discouraged too, for reasons similar to why globals
are discouraged. The feature is supported to enable translating existing
low-level C code into V code, using `v translate`.

Note: the function in which you use a static variable, has to be marked
with @[unsafe]. Also unlike using globals, using static variables, do not
require you to pass the flag `-enable-globals`, because they can only be
read/changed inside a single function, which has full control over the
state stored in them.

Here is a small example of how static variables can be used:
```v
@[unsafe]
fn counter() int {
	mut static x := 42
	// Note: x is initialised to 42, just _once_.
	x++
	return x
}

fn f() int {
	return unsafe { counter() }
}

println(f()) // prints 43
println(f()) // prints 44
println(f()) // prints 45
```

## Cross compilation

Cross compilation is supported for Windows, Linux and FreeBSD.

Cross-compiled executables run without Boehm GC, except for Linux amd64 executables built
on macOS, for which V compiles its bundled collector. For every other target, an explicit
Boehm `-gc` mode is rejected, and the default prints a warning. Build natively for the target
to keep the collector.

To cross compile your project simply run:

```shell
v -os windows .
```

or

```shell
v -os linux .
```

or

```shell
v -os freebsd .
```

On macOS, `-os linux` with the default C compiler or Clang uses the bundled amd64 Linux
sysroot. V automatically enables `$if cross_compile ?` for this toolchain so modules such as
`db.pg` select the bundled Linux headers and compatibility sources.

> [!NOTE]
> Cross-compiling a Windows binary on a Linux or macOS machine requires the GNU C compiler for
> MinGW-w64 (targeting Win64) to first be installed. Without `-arch` and `-cc`, `-os windows`
> builds an amd64 executable with `x86_64-w64-mingw32-gcc`, also on an arm64 machine.

For Ubuntu/Debian-based distributions:

```shell
sudo apt install gcc-mingw-w64-x86-64
```

For Arch based distributions:

```shell
sudo pacman -S mingw-w64-gcc
```

For macOS with Homebrew:

```shell
brew install mingw-w64
```

(Cross compiling for macOS is temporarily not possible.)

If you don't have any C dependencies, that's all you need to do. This works even
when compiling GUI apps using the `ui` module or graphical apps using `gg`.

If you need a custom cross compiler, pass `-cc <compiler>` for one build, or set
`VCROSS_COMPILER_NAME` in your environment.
Example:

```shell
v -os linux -cc cosmocc .
```

For Emscripten, use `v -os wasm32_emscripten -cc emcc -o app.js .`.
The generated launcher keeps its requested basename. Deploy its companion `.wasm` file
and any generated data or worker files alongside it. An `.html` output also keeps the
generated JavaScript file beside the HTML launcher.

You will need to install Clang, LLD linker, and download a zip file with
libraries and include files for Windows and Linux. V will provide you with a link.

### Portable C output (`-os cross`)

`-os cross` is not a platform. It asks for *portable* C,
i.e. C that is not tied to one architecture or C compiler, so that a single
generated file can be compiled on Unix-like systems such as Linux, macOS and
FreeBSD. It still names some files of the V checkout that generated it (see
below). Windows is not covered: files written for one OS, such as `x_nix.c.v`
and `x_windows.c.v`, contribute only the generating host's variant, so Windows
needs a file of its own; V's Windows snapshot is generated with `-cross` (below).
It is how V's own bootstrap snapshot `vc/v.c` is produced, and it only makes
sense with `-o file.c`:

```shell
v -os cross -o /tmp/v.c cmd/v
cc -o v_from_c /tmp/v.c -lm -lpthread
```

The `-cross` flag asks for the same output, but as a modifier that combines with
an explicit target, which is how the Windows bootstrap snapshot is produced:

```shell
v -cross -os windows -cc msvc -o /tmp/v_win.c cmd/v
```

Either spelling also turns on the `cross` and `no_backtrace` custom defines, so
that the `$if cross ?` guards in the standard library select their portable path
instead of a platform syscall.

In this mode V does not decide a target-dependent `$if` while generating. It
keeps every branch and emits the condition as a C preprocessor guard, leaving
the choice to whichever C compiler builds the file:

```v okfmt
$if linux {
	linux_only()
} $else {
	everywhere_else()
}
```

becomes

```c
#if (defined(__linux__) && !defined(__ANDROID__))
linux_only();
#else
everywhere_else();
#endif
```

Conditions that do not depend on the target - `$if prealloc`, `$if debug`, `-d`
values - are still resolved while generating, exactly as in an ordinary build.
`#include`s written inside a `$if`, or carrying a target prefix such as
`#include linux <sys/timerfd.h>`, are guarded the same way.

A quoted `#include` or an `#insert` in V source is not copied into the output.
The local headers and C sources of your program, and those of the V modules it
imports (for example `vlib/os/fd_poll.h` or `vlib/net/afunix.h`), are referenced
by their absolute path on the machine that generated the file. The machine that compiles it needs
those files at the same paths, and a link also needs the native objects and
library flags, which `-generate-c-project` exports. V's published `vc/v.c` and
`vc/v_win.c` are generated this way, then rewritten by `cmd/tools/gen_vc` to
paths relative to a V checkout, and `make` compiles them inside one. `vc/v_win.c`
requires checkout headers. The headers needed by `vc/v.c` depend on the target. With
8-byte pointers it supplies its own libc declarations by default and skips helpers such
as `vlib/os/fd_poll.h`; on 64-bit Linux it compiles without a V checkout.

What is *not* portable, and is therefore decided while generating, for the host
V runs on:

* A `$if` used as an *expression*. Its branches may have different types - for
  example `closure_thunk` in `vlib/builtin/closure` is a differently sized fixed
  array per architecture - which no guard around an expression can express. Where
  such a value has to follow the target, select it with statement-level `$if`s
  in a function used under `$if cross ?`, as `vlib/builtin` does for `min_int`,
  `max_int` and the closure thunks.
* A `$if` at file scope holding *declarations*. A function, type, constant or
  global cannot be wrapped in `#if` by the backend, so only the host's branch is
  emitted. Directives (`#include`, `#flag`) written at file scope *are* kept
  from every branch and guarded, which is what makes the headers portable.
* [Environment specific files](#environment-specific-files). A module split into
  `x_linux.c.v` and `x_darwin.c.v` contributes only the generating host's
  variant, so generate the portable C on the platform whose variants are the
  portable ones.
* The literal ranges. They are checked for the generating target, so an `int`
  literal that only fits 64 bits is accepted, and truncated when the output is
  compiled for a 32-bit target. Use `i64` for such values.

The pointer width itself is left to the C compiler. V's `int` is spelled
`__v_int`, a typedef of `i64` or `i32` that the output defines from the
compiler's target, and the map callbacks for `int` and pointer keys and the
default thread stack size follow that width as well.

The compiler's own snapshot (`v -cross cmd/v`, which `vc/v.c` is) writes the libc
declarations it needs itself, with the layouts of 64-bit targets. On 32-bit
targets the C libraries disagree on those layouts (glibc and musl differ in
`time_t`, `off_t` and `struct stat`), so the snapshot also carries a variant that
includes the system headers. The C compiler picks it on 32-bit targets; compile
with `-D__V_HEADERLESS_LIBC=0` to use it on a 64-bit one too.

## Compiling for iOS

V can target iOS when run on macOS. The Xcode command line tools must be
installed (`xcode-select --install`); V uses `xcrun` to locate the iOS SDK
and configures the C compiler automatically.

To build for a real device (arm64):

```shell
v -os ios hello.v
```

To build for the iOS Simulator (x86_64 / arm64):

```shell
v -os ios -simulator hello.v
```

Under the hood, V invokes `xcrun --sdk iphoneos --show-sdk-path` (or
`iphonesimulator` with `-simulator`), passes `-isysroot` and the appropriate
`-arch` flags to clang, and adds `-miphoneos-version-min` /
`-miphonesimulator-version-min` plus `-fobjc-arc` so that the generated C is
compiled as Objective-C.

The output is a Mach-O executable — enough to run from a jailbroken device or
via a debugger, but to deploy to a stock iPhone you also need to bundle the
binary into an `.app`, code-sign it, and install it through Apple's tooling.
A typical workflow:

```shell
# 1. Generate iOS-targeted C from V. The `-os ios` flag is required so
#    `$if ios { ... }` branches and iOS-specific files are included.
v -os ios -gc none -o build/main.c .

# 2. Compile for the device with Xcode's clang and link the frameworks
#    your app uses (UIKit, Foundation, AVFoundation, ...)
sdk="$(xcrun --sdk iphoneos --show-sdk-path)"
xcrun --sdk iphoneos clang \
    -x objective-c \
    -fobjc-arc \
    -arch arm64 \
    -isysroot "$sdk" \
    -miphoneos-version-min=15.0 \
    -framework Foundation \
    -framework UIKit \
    -lobjc \
    build/main.c \
    -o build/MyApp.app/MyApp

# 3. Drop an Info.plist next to the binary, then code-sign with your
#    development identity (see `security find-identity -v -p codesigning`)
codesign --force --sign "Apple Development: you@example.com (TEAMID)" \
    --entitlements entitlements.plist \
    build/MyApp.app

# 4. Install and launch on a connected device
udid="$(xcrun devicectl list devices | awk '/connected/ {print $NF; exit}')"
xcrun devicectl device install app    --device "$udid" build/MyApp.app
xcrun devicectl device process launch --device "$udid" com.example.myapp
```

The device must be unlocked, trusted, and have Developer Mode enabled
(`Settings → Privacy & Security → Developer Mode` on iOS 16+). A free
Apple ID added in Xcode → Settings → Accounts is sufficient for signing
development builds.

Inside V code you can guard iOS-specific paths with `$if ios { ... }`, and
add framework dependencies the same way you would with any Objective-C
library, e.g.:

```v ignore
#flag -framework UIKit
#flag -framework Foundation
```

## Debugging

### C Backend binaries (Default)

To debug issues in the generated binary (flag: `-b c`), you can pass these flags:

- `-g` - produces a less optimized executable with more debug information in it.
  Generated C uses `#line` directives so debuggers and panic stacktraces resolve
  positions to the original .v files. It is usually better to pass -g, unless
  you are writing low-level code, in which case use the next option `-cg`.
- `-cg` - produces a less optimized executable with more debug information in it.
  The executable will use C source line numbers in this case. It is frequently
  used in combination with `-keepc`, so that you can inspect the generated
  C program in case of panic, or so that your debugger (`gdb`, `lldb` etc.)
  can show you the generated C source code. The C backend retains its per-build
  `.<executable>.v3cc.*` directory beside the executable so the source paths in
  the debug information remain available. You can remove this directory after debugging.
- `-showcc` - prints the C command that is used to build the program.
- `-show-c-output` - prints the output, that your C compiler produced
  while compiling your program.
- `-keepc` - do not delete the generated C source code file after a successful
  compilation. Also keep using the same file path, so it is more stable,
  and easier to keep opened in an editor/IDE.

Test builds (`v test` and `v file_test.v`) discard generated C after compilation,
even with an explicit backend such as `-b c`. Use `-keepc` or `-o file.c` to retain it;
`-cg` also retains its build directory for C source debugging.

On macOS, debug builds keep their `.dSYM` bundle beside the final executable.

For best debugging experience if you are writing a low-level wrapper for an existing
C library, you can pass several of these flags at the same time:
`v -keepc -cg -showcc yourprogram.v`, then just run your debugger (gdb/lldb) or IDE
on the produced executable `yourprogram`.

If you just want to inspect the generated C code,
without further compilation, you can also use the `-o` flag (e.g. `-o file.c`).
This will make V produce the `file.c` then stop.

If you want to see the generated C source code for *just* a single C function,
for example `main`, you can use: `-printfn main -o file.c`.

To debug the V executable itself you need to compile from src with
`./v -g -keepc -o ./vnew cmd/v` (never overwrite `./v`).

You can debug tests with for example `v -g -keepc prog_test.v`. The `-keepc` flag is needed,
so that the executable is not deleted, after it was created and ran.

To see a detailed list of all flags that V supports,
use `v help`, `v help build` and `v help build-c`.

**Commandline Debugging**

1. compile your binary with debugging info `v -g hello.v`
2. debug with [lldb](https://lldb.llvm.org) or [GDB](https://www.gnu.org/software/gdb/)
   e.g. `lldb hello`

[Troubleshooting (debugging) executables created with V in GDB](https://github.com/vlang/v/wiki/Troubleshooting-(debugging)-executables-created-with-V-in-GDB)

**Visual debugging Setup:**

* [CodeLite](codelite.md)
* [Visual Studio Code](vscode.md)

### Panics and stack traces

A panic prints its message, the .v file and line of the `panic()` call, and a stack trace
of the functions that led to it, innermost first:

```text
V panic: boom 3
     at: p.v:3 in main.inner()
 v hash: afbcf1d
    pid: 0x2d72
    tid: 0x2d72

inner()
middle()
main()
(build with `-g` to see the .v line of every frame)
```

Without `-g`, the executable has no line information, so only the `panic()` call has a .v
line. `-prod` executables leave it out as well, so they do not contain source paths. Build
with `-g` to see the .v line of every frame, like in Go:

```text
inner()
	/home/user/p.v:3
middle()
	/home/user/p.v:9
main()
	/home/user/p.v:15
```

On macOS the lines come from `atos`, which can not read the debug information of TinyCC,
so use `-cc clang -g` there. On Linux they come from `addr2line`. Panics that the runtime
raises, like an array index out of range, show the .v line of your code only in such a
stack trace.

### Native Backend binaries

`v self` builds the compiler with only the C backend by default. Selecting another backend,
such as `v -b arm64 file.v`, automatically builds and runs a full compiler in the tool cache.
Later requests reuse it until its compiler or source dependencies change. `VTOOLS_NO_CACHE=1`
builds a temporary full compiler for each request instead. To include optional backends in `v`
itself, use `v -compile-backend arm64 self` or `v -all-backends self`.

On ARM64 macOS, `v -b arm64 self` uses the native backend to build the full V CLI.
Use `v -b arm64 self -o varmv` to keep the current compiler and try the new one with
`./varmv -b arm64 run examples/hello_world.v` from the repository root.

Use `v -native file.v` or `v -b native file.v` to select the native backend for the target
architecture. Without `-arch`, the target defaults to the compiler's host architecture.
Pass `-arch amd64` to select `-b amd64` (`-b x64`), or `-arch arm64` to select `-b arm64`.
The architecture option can appear before or after the native backend option.
For Linux PPC64LE, use the C backend with `-os linux -arch ppc64le`.
There is no native `-b ppc64le` backend.
Explicit backend selection remains available, with the same platform requirements: macOS
ARM64, Linux AMD64, and Linux ARM64 support executables. For example,
`v -b native -arch arm64 hello_world.v` on Linux emits an ARM64 ELF executable.
Cross linking uses `aarch64-linux-gnu-gcc` or `aarch64-linux-musl-gcc` when available;
use `-cc` to select another Linux ARM64 toolchain, including its startup files and libc.
Linux ARM64 linking honors libraries and objects declared through source `#flag` directives.
Environment `CFLAGS` are applied before explicit `-cflags` options.
The launcher builds an optional compiler for the host before compiling the target.
It applies the target's `CFLAGS` and `LDFLAGS` when compiling and linking the target.
Exported V functions and their dependencies remain available to linked C code.
`@[export]` functions take their arguments and return their result with the C
calling convention, including floating-point ones; variadic exports and
exports passing or returning C aggregates by value are not supported by the
AMD64 backend.
Object output (`-o hello_world.o`) works without a target linker, including from an AMD64 host.
For a Linux AMD64 ELF object, use `v -b amd64 -o hello_world.o hello_world.v`.

The native backends do not link a garbage collector yet, so they always build as if `-gc none`
was passed. For AMD64, `-prod` enables SSA optimization, scalar register
allocation, and optimized C helpers. Very large AMD64 modules may skip the global SSA pass to
bound compiler memory. The ARM64 backend retains its existing optimization behavior.
ARM64 executable linking is silent by default; use `-stats` to display compiler stage timings.
Pass `-show-regalloc-stats` to print register allocation totals.
ARM64 reports live intervals, integer and floating-point register assignments, stack slots,
evictions, folded values and saved pairs. Add `-v` for a breakdown by function on ARM64.
AMD64 reports totals for functions, candidates, assignments, stack values and callee-saved
registers. Its allocator only runs in `-prod` builds.
ARM64 floating-point comparisons with NaN return false for `==`, `<`, `<=`, `>` and `>=`,
and true for `!=`.
ARM64 builds reject native source files included with `#include`, `#insert`, `#preinclude`, or
`#postinclude`, because its linker cannot link those sources yet. Use the C backend for them.
ARM64 knows a fixed set of platform C constants. For macOS ARM64 executables and
standalone objects, it can also ask the C toolchain for constants from the build's
C includes and flags. Use the C backend if a constant still cannot be resolved.
The supported set includes the memory-order and pthread compatibility constants used by
V's synchronization runtime.
The supported signal and terminal constants also include `C.SIGSTOP` and `C.BRKINT`.
The AMD64 backend is experimental. Calls without a native implementation fail compilation
or linking rather than producing placeholder implementations.
It requires a Linux AMD64 host. Passing or returning C structs and arrays by value is
currently unsupported and produces a diagnostic; pass pointers to C aggregates instead.

The AMD64 backend emits ELF object code and uses the host C toolchain to link a Linux
executable. `-b x64`, `-b x86_64`, and `-b x86-64` remain aliases for `-b amd64`.
To compile and run hello world on Linux AMD64:

```sh
v -b amd64 -o hello_world examples/hello_world.v
./hello_world
```

Stored C function values support integer and pointer arguments with 64-bit integer, pointer,
or void returns. Taking the address of a variadic C function, one with floating-point arguments
or returns, or one returning a narrower integer produces a diagnostic. Direct C calls retain
their scalar calling convention. Calling a function pointer read from a C struct field uses the
C calling convention, including floating-point arguments and results.
C callbacks passed to or returned from C functions support 64-bit integer and pointer
arguments, and 64-bit integer, pointer, or void returns. Unsupported callback conventions,
including floating-point, narrow integer, aggregate, and variadic signatures, produce a diagnostic.
Storing a V function into a C function-pointer field is checked as a C callback.

Native 128-bit integers support the arithmetic, bitwise and shift operators, comparisons,
compound assignments such as `+=` and `<<=`, `++` and `--`, range iteration, and casts to and
from the other integer, floating-point and pointer types. Literals may use all 128 bits.
Signed scalar widening sign-extends for both `i128` and `u128`; unsigned scalar widening
zero-extends.
Signed `i128 >>` preserves the sign; `u128 >>` and `>>>` fill with zeroes. As in the C backend,
a shift count of 128 or more, or a negative count, shifts every bit out.
Array and string indices and slice bounds must use scalar integers.

ARM64 variable shifts return zero for negative counts or counts at or above the operand width.

Currently there is no debugging support for binaries created by the native backends.

### Javascript Backend

`v -b js` compiles supported programs to JavaScript, and `v -b ts`
(`typescript` works too) to TypeScript with explicit type annotations:

```sh
v -b js hello.v -o hello.js
node hello.js
```

The ECMAScript target is selected with `-es <version>`: `5`, `2015` to
`2022`, or `latest` (the default). `es5`, `es2015` ... spellings are also
accepted, and `es6` means 2015. ES5 output uses `var` instead of
`let`/`const`, function expressions instead of arrow functions and index
loops instead of `for...of`; ES2015 and later keep the modern syntax:

```sh
v -b js -es 5 hello.v -o hello.js
```

The flag only affects JS/TS output (other backends accept and ignore it).
`**` and `Array.includes` require ES2016, `Object.values` requires ES2017.
ES5 output can still need polyfills for builtins implemented with
Map/Set/Promise, and raw `JS.eval` payloads are never downgraded.

Functions over ints, floats, bools and strings are supported, with
synthesized JSDoc blocks (off under `-prod` or `-d no_jsdoc`) and verbatim
`JS.eval` payloads. Source maps are generated by default; pass
`-d no_sourcemap` to disable them, and `-d js_debug` (`-d ts_debug` for
TypeScript) to run under node with `--inspect-brk`. Generics, sum types,
interfaces, methods and C interop are not supported yet; unsupported
constructs emit `undefined` with a `js:`/`ts:` warning.

The JS and TS backends declare storage for referenced module globals before calling
`init()`. An importing module can read and assign a public global such as `counter.count`
through the module name or an import alias. Integer division with these globals
truncates toward zero for both `/` and `/=`.
Scalar globals can use their zero value or a literal initializer. A `rune` global
without an initializer starts at `rune(0)`. Assigning
an unsupported interface conversion produces a warning and stores `undefined`.

For all supported options check the latest help:
`v help build-js` and `v help build-ts`

## V and C

The basic mapping between C and V types is described in
[C and V Type Interoperability](https://github.com/vlang/v/blob/master/doc/c_and_v_type_interoperability.md).

### Calling C from V

V currently does not have a parser for C code. That means that even
though it allows you to `#include` existing C header and source files,
it will not know anything about the declarations in them. The `#include`
statement will only appear in the generated C code, to be used by the
C compiler backend itself.

**Example of #include**
```v oksyntax
#include <stdio.h>
```
After this statement, V will *not* know anything about the functions and
structs declared in `stdio.h`, but if you try to compile the .v file,
it will add the include in the generated C code, so that if that header file
is missing, you will get a C error (you will not in this specific case, if you
have a proper C compiler setup, since `<stdio.h>` is part of the
standard C library).

To overcome that limitation (that V does not have a C parser), V needs you to
redeclare the C functions and structs, on the V side, in your `.c.v` files.
V functions can share names such as `mktemp` and `truncate` with C library functions.
Use the `C.` prefix to refer to the C function.
Note that such redeclarations only need to have enough details about the
functions/structs that you want to use.
Note also that they *do not have* to be complete, unlike the ones in the .h files.

Compatible `fn C.` redeclarations in different modules retain each module's own return type.
For example, declaring a C pointer return as `&u8` in one module and `voidptr` in another
keeps pointer arithmetic in the first module independent of import order. Calls without a local
or imported declaration use the builtin declaration when one is available.

A C function receiving the address of a local can change its value. Subsequent expressions
read that value even when the V binding was declared without `mut`.

Parameter names in `C.` function declarations may start with uppercase letters, as in C headers.
The lowercase naming rule still applies to parameters of ordinary V functions.
On Darwin ARM64, an `f32` passed as an unnamed argument to a C variadic function
is promoted to `f64`.

Fields of a C struct returned by value can be accessed directly on the call, for example
`C.get_point(5).row`, without first assigning the result to a variable.


An escaped C field name such as `@type` also matches a binding declared with the plain name `type`.
An exact escaped V field takes precedence, including fields promoted from embedded structs.
The C keyword fallback follows the C field's owning embed for both its type and its storage.

**C. struct redeclarations**
For example, if a struct has 3 fields on the C side, but you want to only
refer to 1 of them, you can declare it like this:

**Example of C struct redeclaration**

On macOS, an `#include` or `#import` of `<Cocoa/Cocoa.h>`, `<AppKit/AppKit.h>` or
`<AppKit/NSFont.h>` makes an opaque `C.NSFont` declaration refer to Cocoa's Objective-C class.

```v oksyntax
struct C.NameOfTheStruct {
	a_field int
}
```
Another feature, that is very frequently needed for C interoperability,
is the `@[typedef]` attribute. It is used for marking `C.` structs,
that are defined with `typedef struct SomeName { ..... } TypeName;` in the C headers.

For that case, you will have to write something like this in your .c.v file:
```v oksyntax
@[typedef]
pub struct C.TypeName {
}
```
Note that the name of the `C.` struct in V, is the one *after* the `struct SomeName {...}`.
This attribute is also required for anonymous C typedefs such as
`typedef struct { int x; } Foo;`. V does not infer typedef declarations by scanning
headers included with `#include` or `#insert`. Native header dependency tracking
and declaration ownership belong to the C compiler. A build whose own code
includes or inserts a C header or source that is not shipped with V, uses
`#pkgconfig`, or whose C flags name native files or include directories outside
the V installation, bypasses the V module-object and whole-program caches, and
`v crun` or a `.vsh` script rebuilds it on every run. System headers
(`#include <...>`) and declaration-only headers shipped with V keep the caches
enabled. A module shipped with V that compiles a C source, or the implementation
of a single-header library, into the program (as `gg`, `sokol`, `compress.szip`
and `compress.zstd` do) makes the build bypass the caches too, but `v crun` still
reuses its executable while none of its inputs change.
If a header needs Objective-C syntax, select the language with `#flag -x objective-c`;
V does not infer the language from header contents.

**Passing C structs by value**

A V `struct Foo` and a C `struct Foo` are distinct types, even when their fields match.
For a C function that takes or returns a struct by value, redeclare the native type with
`struct C.Foo`. If the header defines a typedef, also use `@[typedef]`.
A public type alias can expose it under a V module name:

```v oksyntax
module native

#include "native.h"

@[typedef]
pub struct C.CallbackInfo {
pub:
	callback fn (voidptr) = unsafe { nil }
	userdata voidptr
}

pub type CallbackInfo = C.CallbackInfo

fn C.request(info C.CallbackInfo)

// request passes the native callback-info value to C.
pub fn request(info CallbackInfo) {
	C.request(info)
}
```

Callers can then use `native.CallbackInfo{callback: on_ready, userdata: data}`.
The alias preserves the native type's identity; casting a separately declared V struct
to its own V type does not convert it to the native C type.
Use the exact C field names in the redeclaration and initializer, including camel case.
Apply the same rule to nested structs, structs passed to callbacks, and returned structs.
For example, a WebGPU binding needs native declarations for `WGPURequestAdapterCallbackInfo`,
`WGPUStringView`, and `WGPUFuture`, rather than separate V structs with those names.
Keep the field types consistent with the header too: C `size_t` corresponds to V `uint`,
while C `int` corresponds to V `i32`.

Declare an anonymous member of a C struct, such as `struct { int channels; } playback;`,
as an anonymous struct field: `playback struct { channels i32 }`. V gives that field the
header's own type, so a copy of the member (`p := cfg.playback`), an assignment back to it,
and a `struct { ... }` literal for it all compile, and a copy keeps the members that the
V declaration leaves out. A named V struct is a different type from the header's anonymous
one, so do not use it for such a member.

**C. function redeclarations**
The situation is similar for `C.` functions. If you are going to call just 1 function in a
library, but its .h header declares dozens of them, you will only need to declare that single
function, for example:

**Example of C function redeclaration**
```v oksyntax
fn C.name_of_the_C_function(param1 i32, const_param2 &char, param3 f32) f64
```
... and then later, you will be able to call the same way you would V function:
```v oksyntax
f := C.name_of_the_C_function(123, c'here is some C style string', 1.23)
dump(f)
```

A fixed-array parameter in a `C.` declaration follows C's pointer adjustment:
`fn C.load_matrix(values [16]f32)` accepts a matching `&f32` or `voidptr`, including
a dynamic array's `.data`. Ordinary V fixed-array parameters still require array values.
Typed pointers must use the C element representation. For a C `int` array declared as
`fn C.sum(values [2]int) int`, use `i32` storage such as `values := [i32(10), 20]` and
pass `&values[0]`; V's platform-width `int` storage is incompatible on 64-bit targets.

When a matching `fn C.` declaration calls a V function exported in the same program,
pass a V `[N]int` value directly. The export wrapper keeps the V element width for both
fixed-array literals and variables. Scalar `int` parameters still use C `int`.

Safe C calls also check explicitly sized numeric pointer types. An `&i32` cannot be passed
where `&i64` is declared: create an `i64` value and pass its address. The pointed-to values
must have the same storage width and integer or floating-point representation.
Platform-sized C ABI spellings, same-width integer signedness and character-pointer
compatibility retain their existing rules, as do `voidptr`, explicit casts and unsafe calls.
Pointer constants such as `C.NULL` and `C.INVALID_HANDLE_VALUE` retain their pointer type
in assignments and comparisons. Converting `C.NULL` to a typed `&T` reference now
requires `unsafe`, like `voidptr(0)` does.

Ordinary V identifiers such as `near`, `far`, `pascal`, `cdecl`, `min`, and `max` can also be
used when compiling for Windows. The C backend escapes these names to avoid Windows header
macros, including in functions, local variables, and struct fields. Explicit `C.` references
retain their original C names.
TinyCC also supports explicitly aligned local structs on Windows through its `alloca` intrinsic.
V identifiers named `alloca` are escaped so they cannot shadow this intrinsic.

C globals can be exposed on the V side too. Use `@[c_extern] __global name C.Type`
when you want to redeclare an external symbol explicitly, or
`@[c_extern] __global const name C.Type` for an external `extern const` symbol.
Externally owned globals, including fixed arrays, retain the initial values supplied by native code.
V does not allocate their storage or apply V default initializers to them.
When the type already comes from the V context, direct references like
`buffer = C.buffer` and `[4]u8(C.buffer)` can be used as well.

**Example of using a C function from stdio, by redeclaring it on the V side**
```v
#include <stdio.h>

// int dprintf(int fd, const char *format, ...)
fn C.dprintf(fd int, const_format &char, ...voidptr) int

value := 12345
x := C.dprintf(0, c'Hello world, value: %d\n', value)
dump(x)
```

If your C backend compiler is properly setup, you should see something like this, when you try
to run it:
```console
#0 10:42:32 /v/examples> v run a.v
Hello world, value: 12345
[a.v:8] x: 26
#0 10:42:33 /v/examples>
```

Note, that the C function redeclarations look very similar to the V ones, with some differences:
1) They lack a body (they are defined on the C side) .
2) Their names start with `C.` .
3) Their names can have capital letters (unlike V ones, that are required to use snake_case) .

Note also the second parameter `const char *format`, which was redeclared as `const_format &char` .
The `const_` prefix in that redeclaration may seem arbitrary, but it is important, if you want
to compile your code with `-cstrict` or thirdparty C static analysis tools. V currently does not
have another way to express that this parameter is a const (this will probably change in V 1.0).

The `const_` convention also applies to C callback function types and aliases. For example,
`type NativeCallback = fn (const_buf &u8, len int) int` retains the const buffer qualifier.
When you pass a V function by name to a `fn C.` callback parameter, V adapts its parameter
and return types to the C ABI.

For some C functions, that use variadics (`...`) as parameters, V supports a special syntax for
the parameters - `...voidptr`, that is not available for ordinary V functions (V's variadics are
*required* to have the same exact type). Usually those are functions of the printf/scanf family
i.e for `printf`, `fprintf`, `scanf`, `sscanf`, etc, and other formatting/parsing/logging
functions.

**Example**

```v
#flag freebsd -I/usr/local/include -L/usr/local/lib

// Use the system SQLite when there is one; otherwise build the amalgamation that
// `v vlib/db/sqlite/install_thirdparty_sqlite.vsh` downloads, like `db.sqlite` does.
$if $pkgconfig('sqlite3') {
	#pkgconfig sqlite3
} $else $if darwin {
	#flag -lsqlite3
} $else {
	#flag -I @VEXEROOT/thirdparty/sqlite
	$if tinyc {
		#flag -DSQLITE_DISABLE_INTRINSIC
	}
	$if windows {
		#flag @VEXEROOT/thirdparty/sqlite/sqlite3.o
	} $else {
		#flag @VEXEROOT/thirdparty/sqlite/sqlite3.c
		#flag -lm
	}
}

#include "sqlite3.h" # Run: v vlib/db/sqlite/install_thirdparty_sqlite.vsh
// See also the example from https://www.sqlite.org/quickstart.html
pub struct C.sqlite3 {
}

pub struct C.sqlite3_stmt {
}

type FnSqlite3Callback = fn (voidptr, int, &&char, &&char) int

fn C.sqlite3_open(&char, &&C.sqlite3) int

fn C.sqlite3_close(&C.sqlite3) int

fn C.sqlite3_column_int(stmt &C.sqlite3_stmt, n int) int

// ... you can also just define the type of parameter and leave out the C. prefix

fn C.sqlite3_prepare_v2(&C.sqlite3, &char, int, &&C.sqlite3_stmt, &&char) int

fn C.sqlite3_step(&C.sqlite3_stmt)

fn C.sqlite3_finalize(&C.sqlite3_stmt)

fn C.sqlite3_exec(db &C.sqlite3, query &char, cb FnSqlite3Callback, cb_arg voidptr, emsg &&char) int

fn C.sqlite3_free(voidptr)

fn my_callback(arg voidptr, howmany int, cvalues &&char, cnames &&char) int {
	unsafe {
		for i in 0 .. howmany {
			print('| ${cstring_to_vstring(cnames[i])}: ${cstring_to_vstring(cvalues[i]):20} ')
		}
	}
	println('|')
	return 0
}

fn main() {
	db := &C.sqlite3(unsafe { nil }) // this means `sqlite3* db = 0`
	// passing a string literal to a C function call results in a C string, not a V string
	C.sqlite3_open(c'users.db', &db)
	// C.sqlite3_open(db_path.str, &db)
	query := 'select count(*) from users'
	stmt := &C.sqlite3_stmt(unsafe { nil })
	// Note: You can also use the `.str` field of a V string,
	// to get its C style zero terminated representation
	C.sqlite3_prepare_v2(db, &char(query.str), -1, &stmt, 0)
	C.sqlite3_step(stmt)
	nr_users := C.sqlite3_column_int(stmt, 0)
	C.sqlite3_finalize(stmt)
	println('There are ${nr_users} users in the database.')

	error_msg := &char(unsafe { nil })
	query_all_users := 'select * from users'
	rc := C.sqlite3_exec(db, &char(query_all_users.str), my_callback, voidptr(7), &error_msg)
	if rc != C.SQLITE_OK {
		eprintln(unsafe { cstring_to_vstring(error_msg) })
		C.sqlite3_free(error_msg)
	}
	C.sqlite3_close(db)
}
```

### Calling V from C

Since V can compile to C, calling V code from C is very easy, once you know how.

Use `v -o file.c your_file.v` to generate a C file, corresponding to the V code.

Use `v -o file.o your_file.v` to generate an object file for a later link. Production object
builds keep machine code instead of automatically enabling LTO. On Windows, `-cc msvc` stages
a `.obj` file and moves it to the requested output path, including a `.o` path.

More details in [call_v_from_c example](../examples/call_v_from_c).

### Passing C compilation flags

Use `-dump-c-flags file.txt` to inspect the selected C compiler's flags, one argument per line;
value-taking flags stay on the line of their value, like `-I "/path"`.
Use `-dump-c-flags -` for standard output. Monolithic bundled TCC builds share this flag plan
with their actual command, including `-cstrict` warning options.
On macOS, both the dump and TCC command resolve framework flags to their framework link files.

Add `#flag` directives to the top of your V files to provide C compilation flags like:

- `-I` for adding C include files search paths
- `-l` for adding C library names that you want to get linked
- `-L` for adding C library files search paths
- `-D` for setting compile time variables

You can pass a local source file with `#flag "@VMODROOT/my_test_cshim.c"`.
Lowercase `.c` sources compile as C; uppercase `.C`, `.cc`, and `.cpp` sources compile as C++.
An explicit `#flag -x c` or `#flag -x c++`, including the joined forms `-xc` and `-xc++`,
overrides the filename's language until `#flag -x none` restores inference from the filename.
Both spellings also select the matching native compilation standard and runtime libraries,
including when a `.o` flag compiles an adjacent source into the object cache.

Native C sources and object files from `#flag` are linked before the libraries from
all modules, including imported modules. Library flags retain their relative order.
Explicit `-x` language settings remain attached to native inputs when they are reordered.
The final language setting also applies to sources passed later through `-ldflags`.

You can also use `#flag` directives, to link to static C libraries, which
will be added last (note the .a suffix):
```v oksyntax
#flag /path/to/ffi.a
```
When a module links a library by a path ending in `.a`, `.so`, `.dylib`, or `.lib`,
V emits prototypes for its `fn C.` declarations if the module includes no C headers.
When the module includes a header, the header supplies those declarations instead.

If you need to reverse the order (prepend the library in the libs section of the
C compilation line, before other libs), use:
```v oksyntax
#flag /path/to/ffi.a@START_LIBS
#flag -lffi@START_LIBS
```

You can (optionally) use different flags for different targets.
Every OS listed in [Compile time code](#compile-time-code) is supported as flags.

> [!NOTE]
> Each flag must go on its own line (for now)

```v oksyntax
#flag linux -lsdl2
#flag linux -Ivig
#flag linux -DCIMGUI_DEFINE_ENUMS_AND_STRUCTS=1
#flag linux -DIMGUI_DISABLE_OBSOLETE_FUNCTIONS=1
#flag linux -DIMGUI_IMPL_API=
```

In the console build command, you can use:

* `-cc` to change the default C backend compiler.
* `-cflags` to pass custom flags to the backend C compiler (passed before other C options).
* `-ldflags` to pass custom flags to the backend C linker (passed after every other C option).
* `-parallel-cc` to compile generated C units concurrently with a compatible C compiler.
* For example: `-cc gcc-9 -cflags -fsanitize=thread`.

Parallel C builds keep the signal-handler runtime and its saved signal actions in one unit.
Module-cache builds keep that runtime in the program prefix; cached objects use its declarations.
Exports in builds without a V `main` also share one guarded runtime initializer across
cached modules, including the backtrace stubs used on musl systems.
Native headers that cannot safely share state across units use a single compilation unit.
When `-parallel-cc` falls back for an opaque native include such as `#include "x.h"`,
V prints a warning naming the include, even without `-showcc`. A `#flag -I` search path
does not establish whether the header contains shared state. Use `-silent` to suppress
the fallback warning.
The Windows stack overflow reporter supports parallel C compilation.

To select C23 with a compiler that supports it, use
`v -cc gcc -cflags '-std=gnu23' program.v`. Generated C uses the standard boolean keywords
in C23 and supplies compatibility definitions for older C dialects.

You can define a `VFLAGS` environment variable in your terminal to store your `-cc`
and `-cflags` settings, rather than including them in the build command each time.

### #pkgconfig

Add `#pkgconfig` directives to tell the compiler which modules should be used for compiling
and linking using the pkg-config files provided by the respective dependencies.

Resolving the directive runs the `pkg-config` command, so that command has to be installed and has
to succeed. When it fails — it is not installed, the package is unknown, a dependency does not
resolve — the default C generator contributes no flag at all for that directive, and reports
nothing. If the flags it would have supplied are needed and come from nowhere else, the build then
fails further along, on a header the compiler cannot find or on a symbol the linker cannot resolve.

A `#pkgconfig` directive is therefore best guarded, so that the program still names its flags when
resolution fails. This is what the standard library modules that bind an external library do.

If no flags are passed it will add `--cflags` and `--libs` to pkgconfig (not to V).
In other words, both lines below do the same:

```v oksyntax
#pkgconfig r_core
#pkgconfig --cflags --libs r_core
```

The `.pc` files are looked up in pkg-config's own default paths, the user can add extra paths by
using the `PKG_CONFIG_PATH` environment variable. Multiple modules can be passed.

To check the existence of a pkg-config use `$pkgconfig('pkg')` as a compile time "if" condition to
check if a pkg-config exists. If it exists the branch will be created. Use `$else` or `$else $if`
to handle other cases.

```v ignore
$if $pkgconfig('mysqlclient') {
	#pkgconfig mysqlclient
} $else $if $pkgconfig('mariadb') {
	#pkgconfig mariadb
}
```

The condition runs the same command, so it reports every package as absent when `pkg-config` is
missing. That is what makes it a usable guard: when the command cannot run, or the probe for a
package fails, the `$else` branch is taken and can supply fallback flags.

`vlib/db/sqlite/sqlite.c.v` guards its directive that way, naming the flags itself when `sqlite3`
does not resolve (abridged here, it has a `windows` branch too):

```v ignore
$if $pkgconfig('sqlite3') {
	#pkgconfig sqlite3
	#include "sqlite3.h"
} $else $if darwin {
	// macOS ships libsqlite3, so do not require a separately downloaded amalgamation.
	#flag darwin -lsqlite3
} $else {
	#flag -I@VEXEROOT/thirdparty/sqlite
	#include "sqlite3.h"
	#flag @VEXEROOT/thirdparty/sqlite/sqlite3.c
}
```

When a directive names several packages, probe them all. A guard on one of them still enters the
directive when another is the one missing, and loses the flags there.

### Including C code

You can also include C code directly in your V module.
For example, let's say that your C code is located in a folder named 'c' inside your module folder.
Then:

* Put a v.mod file inside the toplevel folder of your module (if you
  created your module with `v new` you already have v.mod file). For example:

```v ignore
Module {
	name: 'mymodule',
	description: 'My nice module wraps a simple C library.',
	version: '0.0.1'
	dependencies: []
}
```

* Add these lines to the top of your module:

```v oksyntax
#flag -I @VMODROOT/c
#flag @VMODROOT/c/implementation.o
#include "header.h"
```

> [!NOTE]
> @VMODROOT will be replaced by V with the *nearest parent folder,
> where there is a v.mod file*.
> Any .v file beside or below the folder where the v.mod file is,
> can use `#flag @VMODROOT/abc` to refer to this folder.
> The @VMODROOT folder is also *prepended* to the module lookup path,
> so you can *import* other modules under your @VMODROOT, by just naming them.

The instructions above will make V look for an compiled .o file in
your module `folder/c/implementation.o`.
If V finds it, the .o file will get linked to the main executable, that used the module.
If it does not find it, V assumes that there is a `@VMODROOT/c/implementation.c` file,
and tries to compile it to a .o file, then will use that.

This allows you to have C code, that is contained in a V module, so that its distribution is easier.
You can see a complete minimal example for using C code in a V wrapper module here:
[project_with_c_code](https://github.com/vlang/v/tree/master/vlib/v/tests/project_with_c_code).
Another example, demonstrating passing structs from C to V and back again:
[interoperate between C to V to C](https://github.com/vlang/v/tree/master/vlib/v/tests/project_with_c_code_2).

V functions in the `main` module named `near`, `far`, `pascal`, or `cdecl` use reserved C names
to avoid macros defined by Windows headers. Direct calls and function values use the same names.
These remain distinct from V functions named `main__near`, `main__far`, `main__pascal`,
or `main__cdecl`.
Declarations in the `C` namespace retain their C names.

### C types

V methods declared on a C struct can be called through imported fields and local copies of that
struct. The method retains the visibility of its declaring V module.
Calls see methods from directly imported modules by their full module path.
If a V alias of that C struct declares the same method, calls on the alias use its own method.

C-backed struct aliases can also initialize constants, including when compiling with MSVC.
A public V alias of a C struct can be initialized from another module without making the
underlying C declaration public. Private alias names retain their usual visibility restrictions.

Ordinary zero terminated C strings can be converted to V strings with
`unsafe { &char(cstring).vstring() }` or if you know their length already with
`unsafe { &char(cstring).vstring_with_len(len) }`.

> [!NOTE]
> The `.vstring()` and `.vstring_with_len()` methods do NOT create a copy of the `cstring`,
> so you should NOT free it after calling the method `.vstring()`.
> If you need to make a copy of the C string (some libc APIs like `getenv` pretty much require that,
> since they return pointers to internal libc memory), you can use `cstring_to_vstring(cstring)`.

On Windows, C APIs often return so called `wide` strings (UTF-16 encoding).
These can be converted to V strings with `string_from_wide(&u16(cwidestring))` .

V has these types for easier interoperability with C:

- `voidptr` for C's `void*`,
- `&u8` for C's `byte*` and
- `&char` for C's `char*`.
- `&&char` for C's `char**`

To cast a `voidptr` to a V reference, use `user := &User(user_void_ptr)`.
The cast uses the stored pointer value even when the `voidptr` local's address escapes
and its storage moves to the heap. Taking `&user_void_ptr` still addresses that pointer slot.

Passing `unsafe { nil }` to a pointer parameter passes a null pointer, including pointers to
handles that alias `voidptr`.
Reference results of generic calls also pass the pointer value to `voidptr` parameters.
For example, `isnil(identity[&User](unsafe { nil }))` tests the returned pointer for null.
A mutable block that yields `&T` can pass that pointer to a `mut T` parameter,
including generic functions and functions from imported modules.
Passing a `voidptr` as a `mut T` argument also forwards its pointer to the original storage.
It does not copy or dereference the pointee before calling the function, so the callee can
check a null raw pointer before accessing it. A `mut voidptr` parameter instead receives
the caller's pointer slot and can replace its stored pointer value.

`voidptr` can also be dereferenced into a V struct through casting: `user := User(user_void_ptr)`.

[an example of a module that calls C code from V](https://github.com/vlang/v/blob/master/vlib/v/tests/project_with_c_code/mod1/wrapper.c.v)

### C Declarations

C identifiers are accessed with the `C` prefix similarly to how module-specific
identifiers are accessed. Functions must be redeclared in V before they can be used.
Any C types may be used behind the `C` prefix, but types must be redeclared in V in
order to access type members.
An unreferenced `struct C.Name` declaration does not emit a C struct definition. Include its owning
C header when using a header-defined struct.
Using a C struct in `sizeof` or `__offsetof` references its layout,
even without a value of that type.
Generated optional wrappers, callback aliases, and fixed-array declarations also keep
the C struct layouts they require.

To redeclare complex types, such as in the following C code:

```c
struct SomeCStruct {
	uint8_t implTraits;
	uint16_t memPoolData;
	union {
		struct {
			void* data;
			size_t size;
		};

		DataView view;
	};
};
```

members of sub-data-structures may be directly declared in the containing struct as below:

```v
pub struct C.DataView {}

pub struct C.SomeCStruct {
	implTraits  u8
	memPoolData u16
	// These members are part of sub data structures that can't currently be represented in V.
	// Declaring them directly like this is sufficient for access.
	// union {
	// struct {
	data voidptr
	size uint
	// }
	view C.DataView
	// }
}
```

The existence of the data members is made known to V, and they may be used without
re-creating the original structure exactly.

Alternatively, you may [embed](#embedded-structs) the sub-data-structures to maintain
a parallel code structure.

### Export to shared library

By default all V functions have the following naming scheme in C: `[module name]__[fn_name]`.

For example, `fn foo() {}` in module `bar` will result in `bar__foo()`.

To use a custom export name, use the `@[export]` attribute:

```
@[export: 'my_custom_c_name']
fn foo() {
}
```

When the same module declares a matching `C.` function, the C backend uses that declaration
for the export wrapper's ABI. A declaration in the exported V function's source file takes
precedence over declarations in other files, regardless of declaration order. Otherwise the
first matching declaration in that module is used. This lets an export state its exact native
ABI beside its implementation while other files retain broader C-call declarations.

The same `@[export]` attribute exposes a `__global` variable from a shared library,
including builds that hide other symbols by default.

When compiling a Windows DLL with `-shared`, V generates a default `DllMain`
that calls `_vinit_caller()` on `DLL_PROCESS_ATTACH` and `_vcleanup_caller()`
on `DLL_PROCESS_DETACH` when the DLL is explicitly unloaded (`reserved == NULL`).
Cleanup releases TinyCC's fiber-local storage keys before the DLL's callbacks become invalid.
At process termination, Windows releases the process resources without running this teardown.

If you export your own `DllMain`, V will not generate the default one. Call
`C._vinit_caller()` and `C._vcleanup_caller()` from your entry point to keep
the standard V runtime setup and teardown:

```v oksyntax
pub type C.BOOL = int
pub type C.DWORD = u32
pub type C.HINSTANCE = voidptr
pub type C.LPVOID = voidptr

fn C._vinit_caller()
fn C._vcleanup_caller()

@[export: 'DllMain']
pub fn dll_main(hinst C.HINSTANCE, reason C.DWORD, reserved C.LPVOID) C.BOOL {
	_ = hinst
	if reason == C.DWORD(1) {
		C._vinit_caller()
	} else if reason == C.DWORD(0) && reserved == unsafe { nil } {
		C._vcleanup_caller()
	}
	return C.BOOL(1)
}
```

In the example above, `C.DWORD(1)` is `DLL_PROCESS_ATTACH` and `C.DWORD(0)`
is `DLL_PROCESS_DETACH`.

### Translating C to V

Files marked `@[translated]` retain C storage rules: global declarations and writes through
pointers do not require additional flags or `unsafe` blocks. These rules apply only to those files.
Pointer-returning calls can also receive field assignments.
Bodyless function declarations in translated files name C functions, including libc functions
such as `ceil` and `memcpy`. Calls and function values preserve those C names. Functions with
V bodies still receive collision-avoiding names when needed. A bodyless declaration of a function
that the same module defines with a V body is a forward declaration of that V function.
Pointers to `char`, `i8`, and `u8` of the same pointer depth are interchangeable in translated
assignments, returns, function arguments, and other typed values. Ordinary V files retain their
pointer type checks; calls to C functions also accept these character pointers.

In translated files, fixed arrays decay to pointers to their elements, including when compared
with pointers. Nested array literals retain their full array type in these comparisons.
Their generated C uses nested brace initializers, supported by GCC, Clang, and TinyCC.

Files marked `@[translated]` retain C scalar conversions between numbers, enums, and booleans.
These scalars can be mixed in arithmetic expressions and compound assignments. Integral scalars
can be used in bitwise expressions. Scalar values and pointers, including function pointers,
can serve as conditions. Ordinary V files retain V's type and condition checks, even when
compiled together with translated files.
Conversions to translated `int` use the target C `int` width at assignments, calls, and returns.
Mixed numeric compound assignments use C arithmetic conversions before storing their result.
This includes `rune` as an unsigned 32-bit integer and enums with their declared backing types.

Files marked `@[translated] module ...` also accept expression conditions generated by C2V,
including nested `if` expressions and subtraction of a negative operand. Postfix pointer
updates followed by a dereference assignment on the next line end the current statement,
including compound assignments.
Other arithmetic continues across the newline. A translated `sizeof` recognizes constant
operands even when their declarations appear later in the module.
Only source files selected for the target and compile-time defines contribute declarations.
Lowercase type aliases declared in the same file remain type operands of `sizeof`.
Translated local C variables can be updated without an explicit `mut` declaration.

Code generated by other compilers often needs only V's naming rules relaxed, without the C
semantics above. Mark such a module with `@[generated]` instead:

```v
@[generated]
module main

struct _zbr_ty_Point {
	xPos int
}

fn _zbr_ty_Point.new(xPos int) _zbr_ty_Point {
	return _zbr_ty_Point{
		xPos: xPos
	}
}

fn camelCase(p _zbr_ty_Point) int {
	_value := p.xPos
	return _value + 1
}

fn main() {
	println(camelCase(_zbr_ty_Point.new(41)))
}
```

The attribute has to be put on an explicit `module` line, `module main` included, and it
applies only to the file it is in, so mark every generated file of a module. In such a file,
names of functions, methods, variables, parameters, constants, fields and globals can use
camelCase and start with `_`, and type names do not have to start with a capital letter. Only
type names can start with an uppercase letter, because V relies on that to tell `Type{}` and
`Type(x)` apart from values.

A few names stay invalid, because the generated C code needs them: no name can contain `__`,
type names cannot end with `_`, and other names cannot start with `_` and an uppercase letter,
or consist of `_`, lowercase letters and digits like `_t1`. A type cannot share its name with a
function or constant of its module or with a builtin function, and interfaces cannot have the
fields `_typ` and `_object`. Keywords stay reserved, module names keep the usual rules, and
everything else, including type checks and mutability, works exactly as in ordinary V files.
Casts like `t(x)` to a type whose name starts in lower case work inside its module.

V can translate your C code to human readable V code, and generating V wrappers
on top of C libraries.

C2V currently uses Clang's AST to generate V, so to translate a C file to V
you need to have Clang installed on your machine.
On first use, `v translate` downloads and compiles C2V automatically.

Let's create a simple program `test.c` first:

```c
#include "stdio.h"

int main() {
	for (int i = 0; i < 10; i++) {
		printf("hello world\n");
	}
        return 0;
}
```

Run `v translate test.c`, and V will generate `test.v`:

```v
fn main() {
	for i := 0; i < 10; i++ {
		println('hello world')
	}
}
```

To generate a wrapper on top of a C library use this command:

```bash
v translate wrapper c_code/libsodium/src/libsodium
```

This will generate a directory `libsodium` with a V module.

Example of a C2V generated libsodium wrapper:

https://github.com/vlang/libsodium

<br>

When should you translate C code and when should you simply call C code from V?

If you have well-written, well-tested C code,
then of course you can always simply call this C code from V.

Translating it to V gives you several advantages:

- If you plan to develop that code base, you now have everything in one language,
  which is much safer and easier to develop in than C.
- Cross-compilation becomes a lot easier. You don't have to worry about it at all.
- No more build flags and include files either.

### Working around C issues

In some cases, C interop can be extremely difficult.
One of these such cases is when headers conflict with each other.
For example, V needs to include the Windows header libraries in order for your V binaries to work
seamlessly across all platforms.

However, since the Windows header libraries use extremely generic names such as `Rectangle`,
this will cause a conflict if you wish to use C code that also has a name defined as `Rectangle`.

V defaults to `WIN32_LEAN_AND_MEAN` for its built-in Windows headers, including those loaded
through the garbage collector. This excludes optional headers such as OLE and multimedia headers.
Include any required optional Windows headers explicitly, or use `#flag windows -DWIN32_FULL`
to request the full Windows header surface. A configuration preinclude can also define `WIN32_FULL`.

For very specific cases like this, V has `#preinclude` and `#postinclude` directives.

These directives allow things to be configured *before* V adds in its built in libraries,
and *after* all of the V code generation has completed (and thus all of the prototypes,
declarations and definitions are already present).

Example usage:
```v ignore
// This will include before built in libraries are used.
#preinclude "pre_include.h"

// This will include after built in libraries are used.
#include "include.h"

// This will include after all of the V code generation is complete,
// including the one for the main function of the project
#postinclude "post_include.h"
```

An example of what might be included in `pre_include.h`
can be [found here](https://github.com/irishgreencitrus/raylib.v/blob/main/include/pre.h)

The `#postinclude` directive on the other hand is useful for allowing the integration
of frameworks like SDL3 or Sokol, that insist on having callbacks in your code, instead
of behaving like ordinary libraries, and allowing you to decide when to call them.

NOTE: these are advanced features, and will not be necessary outside of very specific cases
with C interop. Other than those, using them could cause more issues than it solves.

Consider using them as a last resort!

## Other V Features

### Inline assembly

<!-- ignore because it doesn't pass fmt test (why?) -->

```v ignore
a := 100
b := 20
mut c := 0
asm amd64 {
    mov rax, a
    add rax, b
    mov c, rax
    ; =r (c) as c // output
    ; r (a) as a // input
      r (b) as b
}
println('a: ${a}') // 100
println('b: ${b}') // 20
println('c: ${c}') // 120
```

Structured `amd64` and `x86` blocks validate the `lock` prefix. The prefix and its instruction
must be on the same source line. It may precede `add`, `adc`, `and`, `btc`, `btr`, `bts`,
`cmpxchg`, `cmpxchg8b`, `cmpxchg16b`, `dec`, `inc`, `neg`, `not`, `or`, `sbb`, `sub`, `xor`,
`xadd`, or `xchg`. The `b`, `w`, `l`, and `q` size suffixes are also recognized, for example
`addq` and `cmpxchgq`. Without a permitted same-line instruction, the parser reports
`The lock prefix cannot be used on this instruction`. A same-line `lock:` remains valid as a
label; a newline inside a comment also separates the prefix, instruction, or label colon.

The C backend lowers `rv64` and `riscv64` blocks when building for `-arch riscv64`.
Structured RISC-V assembly keeps destination-first operand order and lowers `[base]` and
`[base + displacement]` to GNU memory operands. Floating-point registers such as `f1` retain
their register names; quote a forward numeric label as `'1f'` to distinguish it from a register.

The C backend also lowers structured assembly for `arm32`, `ppc64`, `ppc64le`, `s390x`,
`loongarch64` and `sparc64`. Use the matching `-arch` target or guard the block with a
compile-time condition such as `$if arm32 { ... }`. When the block targets another supported
architecture, the diagnostic suggests the matching `-arch` option.

The C backend also supports raw GNU assembly templates. In a `raw` block, V passes each
double-quoted template string through unchanged and still checks the output, input, and clobber
lists. Operands can use GNU's named form or V's `constraint (expression) as alias` form:

```v ignore
mut value := i32(40)
increment := i32(2)
asm amd64 raw {
    "addl %[increment], %[value]\n\t"
    ; [value] "+r" (value)
    ; [increment] "r" (increment)
    ; cc
}
assert value == 42
```

The operands are `i32` because `addl` is a 32-bit instruction: a plain `int` is 64 bits wide on a
64-bit target, so the C compiler would substitute a 64-bit register, which the GNU assembler
rejects for an `l`-suffixed instruction.

Raw templates are the right level for hand-written kernels that need GNU assembler features such
as local labels or explicit operand modifiers. A label made with `%=` gets a unique numeric suffix
for each inline-assembly statement, so prefer names such as `.Lloop%=` for loops in reusable
functions. Numeric local labels such as `1:` with `1b` (backward) and `1f` (forward) references are
also useful for short branches. Do not use an ordinary global-looking label in a raw block unless
it is deliberately exported: two instantiations of a function can otherwise define the same
assembler symbol. In x86 and arm64 raw blocks, the compiler warns about such a label inside a
function unless it is an unquoted numeric label, uses `%=`, or is exported with `.globl`,
`.global`, or `.weak`. Quoted symbol definitions are checked too: `"1":` is an ordinary symbol,
not a numeric local label.

The 32-bit PowerPC C target (`-arch ppc`) supports `asm ppc raw`, including named
operands, clobbers and assembly at module scope. Use GNU PowerPC assembler syntax
inside the templates; the C compiler must support the target. Structured PowerPC
assembly without `raw` is not supported. With the C backend, empty blocks and empty
templates with only a `memory` clobber are allowed without `raw`, even when building
for another target. Other backends reject these PowerPC blocks during parsing.
For example:

```v ignore
mut ticks := u32(0)
asm volatile ppc raw {
    "mftb %[ticks]"
    ; [ticks] "=r" (ticks)
}
```

In x86 raw blocks that use AT&T syntax, the compiler also checks that the size suffix of a common
instruction, such as `movl` or `incq`, matches the width of a register or of a variable named with
`%[name]`, and reports an error for a mismatch, as the GNU assembler does. It does not check an
instruction with a prefix in the same statement, such as `lock addl` or `wait movl`, or with an
encoding suffix such as the `.s` of `movl.s`, or an operand given by position, such as `%1`, or a
named operand bound to a constant, a literal or another expression, such as a field `s.x` or an
element `a[0]`. It does not check an operand bound with `A` either: clang prints a narrow one as
`eax` in an i386 block and as `rax` in an amd64 block, where GCC prints a register of the operand's
own width. Use an operand modifier such as `%k[name]` to select a narrower view of a named operand,
or change the suffix. A prefix on a line of its own, or before a `;`, is a statement of its own, and
the instruction after it is checked.

Inside a function, a block with at least one `;` section is also checked for undeclared writes. A
block with no sections is emitted as basic asm, which cannot declare anything. The compiler knows
the destination of common instructions such as `mov`, `add` and `pop`, and the registers that `mul`,
`div` and `cqo` write implicitly, and the count in `rcx` that a `rep` prefix uses with a string
instruction such as `movsb`. It reports such a write to a general-purpose register from `rax` to
`r15` other than `rsp`, unless an operand binds the register or the clobbers list it. An operand
with several register letters, such as `=cS`, counts as binding each of them, although the compiler
picks one. A write to one of the APX registers `r16` to `r31` is not reported. In an i386 block a
64-bit clobber name such as `rax` does not count: clang ignores it there, and so does the check. An
operand narrower than the `rax`:`rdx` pair whose constraint holds `A`, such as `=A`, `=Ar` or `0A`,
does not reserve both registers, and the check does not know which one, if either, holds it. When no
other operand's constraint names `rax` or `rdx` (`a`, `d`, `A` or a braced register name) and the
clobbers name neither, a write to either register is reported for such an output, and for such an
input bound to a variable; otherwise both registers count as declared. The report names no fix, as
the right register depends on what the template reads, such as `eax` for `cltd` or `mul`. The check
counts an `a` or `d` beside the `A`, as in `=Ad`, as declaring that register, although the compiler
may place the operand in the other one. Counting registers as declared does not prove that they are:
a compiler may place two narrow `A` outputs, or an `A` input and an `a` or `d` input with the same
value, in one register. The compiler reports a common flag-setting instruction such as `addq`,
unless the clobbers list `cc` or `flags`, or a flag output such as `"=@ccz"` declares the flags.
Other instructions, such as `xchg` or `adc`, and the `rsi` and `rdi` pointers that a string
instruction moves, are not checked, so no report does not prove that a template declares everything.
This check reads the template in order, without knowing that a template never returns, and a
template with a jump or a loop is not checked.

A write between a `push` of a whole register and the `pop` that restores it is not reported, nor one
between `push %%rbp`, `mov %%rsp, %%rbp` and the `leave`, or `mov %%rbp, %%rsp` and `pop %%rbp`,
that end the frame, nor a flag-setting instruction between `pushf` and `popf`, or the i386 `pushfd`
and `popfd` that LLVM accepts. Frames may nest, pushes and pops of other whole-width operands move
the stack, and a `call` to a function named by a plain symbol leaves it as it was, when nothing the
template pushed is still on the stack. A template that touches the stack in any other way is not
checked for writes or flags at all: a push or pop of another width, or of an operand reference whose
width the check does not know, such as one bound to a field, a pop into `%%rsp` or a stack address,
any other instruction that names `%%rsp`, or `%%rbp` inside a frame, `enter`, `pusha`, `popa`, a
16-bit `leavew`, a `leave` outside a frame, any form of `ret`, a far jump, call or return, `iret`,
`uiret`, `eretu`, `erets`, `sysenter`, `sysret`, `sysexit`, `xbegin`, a 16-bit `callw`, a `call` to
a label of the template, as in `call 1f; 1: pop %%rbx` or `call getpc@PLT; getpc:`, or to a
target that is not a plain symbol name, such as `*%%rcx` or `.+5`, and a `call` while a value the
template pushed is still on the stack, as the function owns the slots above its return address and
may change them, or pop them with `ret $n`. A register that the template copies whole with `mov`,
in any letter case, to another register from `rax` to `r15` other than `rsp`, or to an operand
reference such as `%[slot]`, and later copies back whole from that same place, is not checked for
writes at all, also when the copy goes through several such places or a `push` and a `pop`: the
check does not follow whether the
place changes in between, nor writes after the copy back. An operand is compared as written, so `%0`
and `%[slot]`, `%q[slot]` and `%[slot]`, or `%[Slot]` and `%[slot]`, are different places, and an
operand named `%[rbx]` is not the register. A copy to memory written in the template, such as
`(%[p])` or `slot(%%rip)`, to an `mm`, `xmm`, control or debug register written in it, or to the
register itself is not a save, and a narrower copy back, such as `movl %%r11d, %%ebp`, one from
another place, and a save or copy back made with `cmov` do not count. An `xchg` of two such whole
operands is a copy each way, so it counts as a save and as a copy back, alone or together with
`mov`; one `xchg` alone restores nothing. What the template writes to the register between two
`xchg` ends up on the other side, so a register place of an `xchg` must be in the clobbers or be
bound by an output. A template must keep the value of an input, so for both `mov` and `xchg` an
input operand, or a register that only inputs bind, is not a place, even when the template also
restores the input. An input may change when its constraint only matches outputs, by number or by
name as in `[out]`, or names fixed registers that are all outputs or clobbers. Neither a `push` and
`pop` nor a `mov` or `xchg` copy keeps a general-purpose register, and its writes are reported, when
the compiler may place an operand of the block, input or output, in that register, or its address,
as `r`, `q`, `g` and `m` allow for every register: the restore then overwrites an output, and an
input or a memory address read after the write has changed. A fixed register (`a`, `b`, `c`, `d`,
`S`, `D` or a braced name such as `{rdx}`), a match to an output, a constant, the flags, and a
vector (`x`, `v` or `Yz`), MMX (`y`), mask (`k`) or x87 register allow no other register. `Q` allows
`rax` to `rdx`, `R` those and `rsi`, `rdi` and `rbp`, `U` the registers a call may change, and `A`
`rax` and `rdx`. Any other constraint counts as allowing every register. V binds an operand without
a constraint with `r` or `+r`, so no save counts beside it. A function that keeps a frame pointer
cannot list `rbp` in its clobbers, as GCC refuses it there, so for `rbp` the report asks for a `mov`
copy to a register in the clobbers and back with every operand bound to a fixed register or a
constant. It does not suggest `push`: in an amd64 block a `push` may overwrite values the function
keeps in the red zone below the stack pointer. The check still counts a `push` and `pop` as a save,
and does not report that hazard. A lone `rep` is not counted for a string instruction after an
alignment directive such as `.p2align`, as the prefix reaches that instruction only when the
directive emits no padding. A `rep` that meets a `lock`, in the same statement or across lines that
hold only prefixes, and a lone `rep wait`, are not counted either: a string instruction with both
prefixes faults, GNU as refuses the other spellings, and LLVM's assembler, which clang uses, does
not always put the `rep` on the string instruction. The `rcx` write of such a string instruction is
not reported. The check reads past only the `lock`, `wait`, `rep`, `repe`, `repz`, `repne` and
`repnz` prefixes. A template with any other prefix, such as `data16`, which changes the operand
size, a segment override such as `ss`, a REX prefix such as `rex.b` or `rexz`, which changes the
registers of the instruction after it, `addr32`, `notrack`, `xacquire` or a pseudo prefix such as
`{load}`, is not checked either, and neither is a template with one of the encoding suffixes `.s`,
`.d8` or `.d32`, such as the `.s` of `movq.s`, which choose the encoding as those pseudo prefixes
do. The check skips `@[_naked]` functions, anonymous functions outside a function body, such as in
the initializer of a constant or a global or in a field's default value, and a block with a clobber
given by number. An instruction that cannot change its destination is not a write, though it may
set the flags: `mov`, `or` or `and` of a register with itself, a `lea` of the register itself
(`leaq 0(%%rsi), %%rsi`, `leaq (,%%rsi,1), %%rsi`), `add`, `sub`, `or` or `xor` of an immediate
that is zero at the destination's width, `and` of one that is all ones there (`andb $255, %%bl`),
and a shift by a count that the CPU masks to zero (`shlq $64, %%rbx`). Such a shift also leaves
the flags as they were, so it needs no `cc`; the `add`, `sub`, `or`, `xor` and `and` forms here
still set them. The check takes the shift's width from a register, a size suffix or an operand
modifier such as `%k[x]`. Without one, as in `shl $32, %[x]`, it masks the count to 6 bits, so a
count that only a narrower operand makes zero is still reported. The immediate is read as a number
in decimal, octal, hex or binary, with `-`, `+`, `~`, `!` and parentheses; any other form, such as
`1-1` or a symbol, counts as a change. A 32-bit destination in an amd64 block is always written,
as the upper half is cleared. A value changed and changed back, as by two `notq`, is reported.

Both checks read only plain instructions, labels, comments, and the `.cfi_` directives and the
alignment and symbol directives `.align`, `.p2align`, `.balign`, `.globl`, `.global`, `.weak`,
`.hidden`, `.local`, `.type` and `.size`. Any other directive, such as `.if`, `.macro`,
`.intel_syntax`, `.set` or a data directive, and an alignment directive with a fill byte, such as
`.p2align 1, 0x41`, whose fill can be a prefix of the next instruction, stop both checks for that
template, and so does a `{`, as in a `{att|intel}` alternative, or a `//` comment. Neither check
runs in a generic function in a normal build.

In amd64 raw blocks of either syntax, the compiler also reports a block whose operands and clobbers
need more registers at once than a class has: more than 4 of `rax`, `rbx`, `rcx` and `rdx`, which
`Q` allows, more than 7 of those and `rsi`, `rdi` and `rbp`, which `R` allows, or more than 15
general-purpose registers, all but `rsp`. When the template ends, each output and each clobber holds
a register of its own. When it starts, so do each clobber, each early-clobber (`&`) output, and each
register that an input or an in-out (`+`) output is fixed to. Each distinct integer literal that an
input binds needs a register then too, but may share one with a fixed input or in-out output, which
may hold the same value. An in-out output that is neither fixed to one register nor early-clobber
may share with a fixed input or a literal in the same way, and a plain output with any input, so
both count only at the end: 15 outputs and 15 different literal inputs fit. Only an operand whose
constraint holds nothing but the letters `r`, `q`, `Q`, `R`, `a`, `b`, `c`, `d`, `S` and `D`, with
`=`, `+` and `&`, is counted, or one without a constraint. A constraint that also allows memory or a
constant, such as `rm` or `g`, a match to an output, `A`, `U`, `l`, a braced register name, or a
second alternative is not counted, nor is an input bound to a variable unless its constraint fixes
it to one register, as its value may equal another input's, nor a clobber given by number. So no
report does not prove that a block builds: without optimization, or with a frame pointer, `rbp` is
not free and only 14 fit. Some builds accept a block that this check reports: GCC and clang with
`-mapxf -mapx-inline-asm-use-gpr32` let `r` use `r16` to `r31` as well, and tcc lets `R` use any
register. A C compiler also accepts one that it drops before it assigns registers: a block under `if
false`, or, with optimization, a block without `volatile` whose outputs are never read. clang
accepts too many outputs or literal inputs of a constraint that lists several pinned registers, such
as `=abcd`, but puts them all in one register, where they overwrite each other. Like the checks
above, this one covers a function that is never called, but does not run in a generic function in a
normal build.

For a loop over a V buffer, bind a pointer and a block count as read-write register operands, bump
the pointer inside the template, and decrement the count until it reaches zero:

```v ignore
mut ptr := data.data
mut len := u64(data.len)
asm amd64 raw {
    "testq %[len], %[len]\n\t"
    "jz .Ldone%=\n\t"
    ".Lloop%=:\n\t"
    "... load and process one block ...\n\t"
    "addq $16, %[ptr]\n\t"
    "subq $1, %[len]\n\t"
    "jnz .Lloop%=\n\t"
    ".Ldone%=:"
    ; [ptr] "+r" (ptr)
      [len] "+r" (len)
    ;
    ; memory
      cc
}
```

Use `memory` when the assembly reads or writes memory not described by an operand, and use `cc`
when it changes or observes condition flags. Raw templates leave the compiler-specific details of
`r`, `m`, and explicit memory addressing to the selected C compiler. Use `r` for pointers when the
template performs address arithmetic; use `m` when the template needs the compiler to format a
memory operand. Keep the pointer and length constraints read-write when the template modifies them.

SIMD kernels use the same named operands. A pointer to a fixed array, such as `&[16]u8` or
`&[4]u32`, can use an `r` constraint and an explicit byte offset; an `m` constraint is useful when
the compiler should choose the memory form. Keep alignment requirements in the kernel contract.
List every vector register that the template overwrites, including `xmm6` through `xmm15` on
Win64: GCC and Clang use those registers as nonvolatile and can preserve them when they are listed
as clobbers. MSVC x64 does not support GNU inline assembly, so GNU raw fixtures use `!msvc` guards.
Instructions such as `pclmulqdq` and ARM64 `pmull` are optional CPU features; tests that execute
them must check the host feature before entering the raw block.
`asm goto` emits GNU `asm goto` and is available only with the C backend. Its fifth semicolon
section lists the V labels that the assembly may branch to. Use the label name in a structured
branch instruction; a `raw` template uses GNU's `%l[label]` form. Targets cannot enter or leave a
V `lock` scope.

```v ignore
asm goto amd64 {
    jne done
    ; ; ; ; done
}
done:
```

Use `intel` for destination-first structured x86 assembly. V surrounds the generated template
with `.intel_syntax noprefix` and `.att_syntax prefix`, and does not reorder its operands:

```v ignore
mut value := 40
increment := 2
asm amd64 intel {
    add value, increment
    ; +r (value)
    ; r (increment)
    ; cc
}
```

Structured `intel` blocks support only register-only `r` constraints for input and output
operands. V uses the GNU x86 `%V` operand modifier so GCC and Clang substitute register names
without AT&T's `%` prefix. Memory-capable constraints such as `m` are rejected because compilers
can still format those placeholders with AT&T addressing. In a `raw intel` block, the template is
passed through unchanged, so use the selected C compiler's explicit operand modifiers.

`%V` is the only operand modifier that omits the `%` prefix, and it prints the compilation
target's native register: 64 bits for 64-bit machine code and 32 bits for 32-bit machine code,
including when `-m32` overrides an explicit architecture. This is independent of the architecture
declared on the assembly block. For instructions whose register operands must have the same width,
V rejects a named operand combined with an explicit hard register of a different width. For
example, in a 64-bit build, `mov eax, some_value` would reach the assembler as `mov eax, rcx`, so V
rejects it at compile time. Named operands may still use narrower V types for operations that
preserve their low-width result, such as an alias-only `add` whose flags are not observed later in
the block. V rejects narrower operands where the instruction meaning changes with width, including
shifts, rotates, implicit multiply and divide, bit counts, bit tests, byte swaps, and CRC32 sources.
It also rejects narrower signed operands of `cmp` and `test`, and narrow arithmetic when a later
instruction observes its flags. Named operands cannot be sources of `movsx`, `movsxd`, or `movzx`.
Addressed sources of `movsx` and `movzx` are also rejected because structured assembly cannot
specify their data width. Named shift counts are not supported because the `r` constraint cannot
select `cl`. Effective addresses cannot contain three register operands, and signed address
components must have the target's native width. Use a `raw intel` block to pick operand widths
explicitly with `%k`, `%w` and related modifiers.

The `raw` and `intel` modifiers affect GNU-style inline assembly emitted by the C backend. MSVC
does not support this form of inline assembly on 64-bit targets, and individual instructions or
constraints can still depend on the selected C compiler and target architecture.

With the C backend, a `@[naked]` function (also spelled `@[_naked]`) owns its machine ABI in inline
assembly, including its prologue, epilogue, and return register. Such a function can return
an integer or pointer through assembly without a V `return` statement. Clang requires a naked
body to contain only assembly. Ordinary V functions still require a V return path.

Use `@[section: '.text.isr']` to place a function in a named section. Choose a section name
supported by the target and use the linker script to assign its address. Both attributes can
appear together. The C backend omits both when targeting MSVC.

When V builds a binary with `-cc msvc`, it stops with an error at the first inline assembly block
that the program uses. Guard such a block with `$if !msvc`.

### Whole-function assembly

Use an external assembly source when a kernel needs its own prologue, epilogue, stack frame, or
`call` instructions. Keep the source and the object path together, then expose the ABI entry point
to V with a C declaration:

```v ignore
#flag @VMODROOT/vlib/v/slow_tests/assembly/util/v_sha256_block.o

@[c_extern]
fn C.v_sha256_block(&u32, &u8)
```

When the object is missing or stale, the C backend can compile a matching `.S` source beside it;
an existing `.o` can be distributed instead. The assembly function must follow the target C ABI,
including argument registers, callee-saved registers, stack alignment, and symbol naming. Keep
separate source files or prebuilt objects for targets with different ABIs. GNU `.S` fixtures need
a GNU-compatible compiler; MSVC users should provide a MASM-compatible `.obj` or guard the V
wrapper for other compilers.

The worked example
[asm_external_sha256_test.amd64.v](https://github.com/vlang/v/tree/master/vlib/v/slow_tests/assembly/asm_external_sha256_test.amd64.v)
links a whole-function SHA-256 compression kernel from pure V.

For more examples, see
[vlib/v/slow_tests/assembly/asm_test.amd64.v](https://github.com/vlang/v/tree/master/vlib/v/slow_tests/assembly/asm_test.amd64.v)

### Hot code reloading

On macOS ARM64, see [native hot reload](#native-backend-reloading-experimental-macos-arm64)
to edit code while preserving application state.

The recommended way to iterate on a running program is `v watch`,
which rebuilds and re-runs it whenever one of its `.v` files changes:

```bash
v watch run message.v
```

For veb web apps, `v watch` goes further and refreshes the browser for
you. Run the app with the `veb_livereload` define:

```bash
v watch -d veb_livereload run .
```

Stylesheet changes are applied in place; page or template edits update
the browser while preserving scroll position, focus, and typed form
values. The page shows a notice while the app is rebuilding (hide it
with `-d veb_livereload_no_toast`), and setups without server-sent
events can poll instead (`-d veb_livereload_polling`, with
`-d veb_livereload_poll_ms=500`), with backoff while the app restarts
(`-d veb_livereload_retry_max_ms=1000`). See the
[veb README](https://github.com/vlang/v/tree/master/vlib/veb/README.md#quick-start)
for the full list of options.

#### Per-function reloading with `@[live]`

Note: `@[live]` reloading currently has no effect with the default
compiler (see [vlang/v#30198](https://github.com/vlang/v/issues/30198));
use `v watch`, described above, to rebuild and restart the program.
Restarting the program also resets its runtime state.
The following example and commands describe the per-function mechanism.

```v live
module main

import time

@[live]
fn print_message() {
	println('Hello! Modify this message while the program is running.')
}

fn main() {
	for {
		print_message()
		time.sleep(500 * time.millisecond)
	}
}
```

Build this example with `v -live message.v`.

You can also run this example with `v -live run message.v`.
Make sure that in command you use a path to a V's file,
**not** a path to a folder (like `v -live run .`) -
in that case you need to modify content of a folder (add new file, for example),
because changes in *message.v* will have no effect.

Functions that you want to be reloaded must have `@[live]` attribute
before their definition.

Right now it's not possible to modify types while the program is running.

#### Native backend reloading (experimental, macOS ARM64)

On Apple silicon, use `-b arm64 -live` to update functions while the application
keeps running. You need Clang and the macOS linker from Xcode or the Command Line Tools.
The watcher starts automatically. You can use ordinary functions without `@[live]`.

##### Try a live edit

Save this as `main.v` in an empty directory. The counter lives in `main`, which calls
`advance` on every tick. This gives each tick a chance to run the latest code.

```v
module main

import time

fn advance(n int) int {
	step := 1
	return n + step
}

fn main() {
	mut n := 0
	for {
		n = advance(n)
		println(n)
		time.sleep(500 * time.millisecond)
	}
}
```

Run these commands in the same directory.

```bash
v -b arm64 -live -cc clang -o counter .
./counter
```

1. Look for `[live] watching` and wait for `[live] compiler ready` on standard error.
2. In your editor, change `step := 1` to `step := 2 * 5` and save `main.v`.
   After `[live] installed incremental image`, the counter advances by ten from
   its current value. If it was at 17, the next values are 27, 37 and 47.
3. Undo the edit and save. The watcher can report `[live] installed cached image
   without rebuilding`. The counter continues from its current value in steps of one.
   To test another fresh compilation, try a new expression such as `step := 3 + 4`.
4. Press Ctrl+C to stop the program.

##### Use hot reload in a project

From the directory containing your main module, keep the flags your project needs
and add `-b arm64 -live -cc clang`. A game with no extra flags can use these commands.

```bash
v -b arm64 -live -cc clang -o game .
./game
```

Edit a function called on each frame, such as an update or draw callback. A call
already in progress keeps its old code until it returns. Keep the compiler executable
available and leave `-prod` off the application build to use the resident compiler.

If you see `[live] rebuilding`, the watcher is compiling the project in the background.
If a rebuild fails, check the preceding diagnostics, fix the source and save again.
For `[live] incompatible program layout or imports, restart required`, stop the program,
**rerun the build command** and launch the new executable. Check for changes in other
watched files too. Launching the old executable again preserves its old layout.

The watcher reports `[live] compiler ready` only after it confirms that the resident
compiler parsed the same source snapshot as the executable. If you see
`[live] compiler sources differ from executable`, check for files added or edited
since the build. Rebuild and restart to restore incremental compilation.

To include the ARM64 backend in an optimized compiler, run
`./v -prod -cc clang -compile-backend arm64 -o vprod cmd/v` from the V source tree.
Use that same `vprod` executable to build the game with `-b arm64 -live`.

##### How reloads work

The running program watches the original V files in the main module. At startup,
the watcher checks for edits saved between compilation and launch. Those edits
and later changes start a background build of the project. Saving identical contents skips
the build unless the last attempt failed. Repeated saves of identical contents
do not delay a pending build. If those saves overlap parsing, the watcher checks the
parsed source hashes from the compiler before installing the update. If verification
fails, the watcher retries once for that version of the source. A second failure
leaves the current code running until the next save. An edit saved while the watcher
waits to retry gets its own retry.

If you change the source during compilation, the watcher asks the compiler to stop
at the next stage boundary. It discards the superseded build and compiles the latest
edits after saves settle. If an editor
temporarily removes a watched file, the game keeps running the last working code
and the watcher waits until all watched files are readable again.
No `@[live]` annotation or explicit polling
call is needed. The system linker is required for the initial build.

Set `VJOBS` on the initial build to choose how many workers the reload compiler uses.
The reload compiler starts in the original build directory so relative paths still work
even if the game changes directories. Keep that directory available.
Reloads reuse compiler options supplied through `VFLAGS` at build time. Changing
`VJOBS` or `VFLAGS` when launching the game does not change the reload compiler options.

On macOS ARM64, a non-production live build starts a compiler in the background.
The compiler itself can be built with `-prod`. After `[live] compiler ready`, changing
one local integer initializer in a main-module function can recompile just that body.
The compiler parses the replacement expression and regenerates SSA and ARM64 code
using the checked program in memory. This works even for an unused variable.
The initializer must occupy a single line and use decimal integers with at most
nine digits total, combined with `+`, `-` or `*`. A trailing `//return` on the
next line at the end of a block in a void function can also be uncommented.
In a void function, you can also toggle a standalone `return` line at the end of
an otherwise empty `if` block without an `else`, even with the initializer commented out.
The watcher verifies the entire source snapshot before installing the image.
Other edits, including changes across files, can still require a full rebuild.

Each full rebuild checks the project and regenerates its intermediate representation.
The ARM64 backend reuses original function bodies when their intermediate code
and layouts match. It generates fresh machine code for changed functions and
any functions it cannot compare. Reverting a function restores its original
behavior even when other edits remain active.

The runtime installs native code without `dlopen`. Methods can call helpers, use
strings, and access existing globals. You can remove calls to native functions and
restore them later. Calling a native symbol absent from the original executable
requires a restart. Active calls finish in the old code. Subsequent
calls, including callbacks saved before the edit, use the new function entries.
For example, edit the body of a frame callback to change the next frames. Editing
a loop inside a call that never returns will not replace that active call.

You can add V helper functions and methods in watched files. New helpers belong to
the reload that introduced them. Saved pointers to those helpers keep calling that
version. Restart to give them their own reloadable entries.

Use this in trusted development projects. Global initializers do not run again.
Restart if you remove an original function or change an existing signature, data layout,
native dependency, or the set of source files. A failed build or incompatible image
leaves the last working code running. The process retains earlier code and literal data
until exit because active calls and saved pointers can still reference them. If a rebuild
produces the same code, literals and entry offsets as a previous reload, the runtime reuses
that image. Undo and redo can skip compilation entirely. When all watched files
match the original executable or one of the last 64 successful rebuilds, the watcher
restores its function table. The original stays available for the entire session.
Restart after changing imported modules or other inputs outside the watched files.

##### Reload individual annotated functions

Without `-live`, macOS ARM64 also supports reloading `@[live]` functions by patching
the running binary instead of loading a shared library. Build with
`-b arm64`; calls to `@[live]` functions go through a pointer that
the reloader updates with freshly compiled machine code. Reload checks run in
loops in `main`; changes are installed before the next iteration. Published code
pages remain executable so saved function pointers continue to work.
Reloads write temporary code files to the `os.vtmp_dir()` of the build
(set it with `VTMP`); paths containing spaces are supported.

A failed rebuild keeps the previous code running, and the next check retries
it. After five consecutive failures for the same modification time, the
program stops retrying until the source file changes again.
Each file containing `@[live]` functions is watched with its own modification time,
so editing another live source file also triggers a reload.

```bash
v -b arm64 run native_counter.v
```

Single functions can be extracted as raw machine code with `-hot-fn`:

```bash
v -b arm64 -hot-fn next_value -o next_value.bin native_counter.v
```

Extraction omits program startup and thread-local initialization.
The single-function path requires self-contained functions. Functions
needing address fixups (calls, string literals, globals) are rejected at
extract time instead of emitting silently broken machine code.
`examples/hot_reload/message.v` therefore needs `-b arm64 -live` for native
reloading because it calls other functions and prints strings.

Linux ARM64 output is experimental and supports executable linking with a Linux ARM64
toolchain, as well as relocatable objects (`v -b arm64 -os linux -o program.o program.v`).
Native live reloading on Linux is not yet supported.

More examples, including a graphical application:
[github.com/vlang/v/tree/master/examples/hot_reload](https://github.com/vlang/v/tree/master/examples/hot_reload).

#### About keeping states in hot reloading functions with v -live run
V's hot code reloading relies on marking the functions that you want to reload with `@[live]`,
then compiling a shared library of these `@[live]` functions, and then
your v program loads that shared library at runtime.

V (with the -live option) starts a new thread, that monitors the source files for changes,
and when it detects modifications, it recompiles the shared library, and reloads it at runtime,
so that new calls to those @[live] functions will be made to the newly loaded library.

It keeps all the accumulated state (from locals outside the @[live] functions,
from heap variables and from globals), allowing to tweak the code in the merged functions quickly.

When there are more substantial changes (to data structures, or to functions that were not marked),
you will have to restart the running app manually.

### Cross-platform shell scripts in V

V can be used as an alternative to Bash to write deployment scripts, build scripts, etc.

The advantage of using V for this, is the simplicity and predictability of the language, and
cross-platform support. "V scripts" run on Unix-like systems, as well as on Windows.

To use V's script mode, save your source file with the `.vsh` file extension.
It will make all functions in the `os` module global (so that you can use `mkdir()` instead
of `os.mkdir()`, for example).
Array methods work on unwrapped results of these calls, for example
`ls(path)!.filter(it.ends_with('.v'))`.

V also knows to compile & run `.vsh` files immediately, so you do not need a separate
step to compile them. V will also recompile an executable, produced by a `.vsh` file,
*only when it is older than the .vsh source file*, i.e. runs after the first one, will
be faster, since there is no need for a re-compilation of a script, that has not been changed.

An example `deploy.vsh`:

```v oksyntax
#!/usr/bin/env -S v

// Note: The shebang line above, associates the .vsh file to V on Unix-like systems,
// so it can be run just by specifying the path to the .vsh file, once it's made
// executable, using `chmod +x deploy.vsh`, i.e. after that chmod command, you can
// run the .vsh script, by just typing its name/path like this: `./deploy.vsh`

// print command then execute it
fn sh(cmd string) {
	println('❯ ${cmd}')
	print(execute_or_exit(cmd).output)
}

// Remove if build/ exits, ignore any errors if it doesn't
rmdir_all('build') or {}

// Create build/, never fails as build/ does not exist
mkdir('build')!

// Move *.v files to build/
result := execute('mv *.v build/')
if result.exit_code != 0 {
	println(result.output)
}

sh('ls')

// Similar to:
// files := ls('.')!
// mut count := 0
// if files.len > 0 {
//     for file in files {
//         if file.ends_with('.v') {
//              mv(file, 'build/') or {
//                  println('err: ${err}')
//                  return
//              }
//         }
//         count++
//     }
// }
// if count == 0 {
//     println('No files')
// }
```

Now you can either compile this like a normal V program and get an executable you can deploy and run
anywhere:
`v -skip-running deploy.vsh && ./deploy`

Or run it like a traditional Bash script:
`v run deploy.vsh` (or simply just `v deploy.vsh`)

On Unix-like platforms, the file can be run directly after making it executable using `chmod +x`:
`./deploy.vsh`

### Vsh scripts with no extension

Whilst V does normally not allow vsh scripts without the designated file extension, there is a way
to circumvent this rule and have a file with a fully custom name and shebang. Whilst this feature
exists it is only recommended for specific usecases like scripts that will be put in the path and
should **not** be used for things like build or deploy scripts. To access this feature start the
file with `#!/usr/bin/env -S v -raw-vsh-tmp-prefix tmp` where `tmp` is the prefix for
the built executable. This will run in crun mode so it will only rebuild if changes to the script
were made and keep the binary as `tmp.<scriptfilename>`. **Caution**: if this filename already
exists the file will be overridden. If you want to rebuild each time and not keep this binary
instead use `#!/usr/bin/env -S v -raw-vsh-tmp-prefix tmp run`.

Note: there is a small shell script `cmd/tools/vrun`, that can be useful for systems, that have an
env program (`/usr/bin/env`), that still does not support an `-S` option (like BusyBox and OpenBSD).
See https://github.com/vlang/v/blob/master/cmd/tools/vrun for more details.

### Source locations in generated code

A compiler that translates another language to V can mark the V code that it generates with
`#line` directives, like in C, so that V reports locations in the original source.
The source line after `#line N "file"` is line `N` of `file`, and the lines after it count up
from there, until the next directive. `#line N` keeps the current file. A directive must be on
a line of its own, at the top level of a file or between the statements of a function.

```v
fn main() {
	#line 42 "src/app.zbr"
	x := 6 * 7
	#line 43
	println(x)
}
```

V then uses these locations:
- in compiler errors, warnings and notices. The source excerpt under a message comes from
  the named file, if V can read it; otherwise it is the generated V line, numbered as the
  line in the named file. Columns are always those of the generated V line.
- in the locations that are compiled into the program: failed `assert`s, `dump()`,
  `@FILE`, `@LINE`, `@FILE_LINE`, `@LOCATION`, and panics of `-g` builds.
- in the `#line` directives of the C code that `-g` generates, so debuggers and
  native backtraces show the original source.
- in the line counts of `-coverage`.

Unlike in C, a directive in a `$if` branch that is not compiled still applies to the lines after
it. A relative file name is relative to the directory that V runs in. `@DIR`, `@VMODROOT` and
`$embed_file()` still refer to the generated `.v` file, since they locate files on disk.

# Appendices

## Appendix I: Keywords

V has 48 reserved keywords (3 are literals):

```v ignore
as
asm
assert
atomic
break
const
continue
defer
dump
else
enum
false
fn
for
go
goto
if
import
in
interface
is
isreftype
lock
match
module
mut
nil
none
or
pub
return
rlock
select
shared
sizeof
spawn
static
struct
true
type
typeof
union
unsafe
volatile
__global
__offsetof
_likely_
_unlikely_
```

See also [V Types](#v-types).

## Appendix II: Operators

This lists operators for [primitive types](#primitive-types) only.

Boolean values, including aliases of `bool` without an overloaded `<` operator, cannot be ordered
with `<`, `>`, `<=`, or `>=`. The checker currently does not enforce this restriction for
comparisons between generic operands specialized to `bool` or its aliases.

```v ignore
+    sum                    integers, floats, strings
-    difference             integers, floats
*    product                integers, floats
**   power                  integers, floats
/    quotient               integers, floats
%    remainder              integers

~    bitwise NOT            integers
&    bitwise AND            integers
|    bitwise OR             integers
^    bitwise XOR            integers

!    logical NOT            bools
&&   logical AND            bools
||   logical OR             bools
!=   logical XOR            bools

<<   left shift             integer << unsigned integer
>>   right shift            integer >> unsigned integer
>>>  unsigned right shift   integer >>> unsigned integer


Precedence    Operator
    6            **
    5            *  /  %  <<  >> >>> &
    4            +  -  |  ^
    3            ==  !=  <  <=  >  >=
    2            &&
    1            ||


Assignment Operators
+=   -=   *=   /=   %=
&=   |=   ^=
>>=  <<=  >>>=
&&= ||=
```

The unsigned right shift (`>>>`) fills with zeros and uses the width of its left operand.
An untyped integer literal has the width of `int`, so `-1 >>> 60` is `15` on a 64-bit target
and `0` on a 32-bit target. Use `i64(-1) >>> 60` for the same result on both targets.

Note: in V, `assert -10 % 7 == -3` passes. In programming, the sign of the remainder
depends upon the signs of divisor and dividend.
For calendar-style modular arithmetic, use floored division instead:
`math.divide_floored(-10, 7)` gives a quotient of `-2` with remainder `4`,
and `math.modulo_floored(-10, 7) == 4`. For floats, use `math.floor_div`
with `math.floor_mod`. New `//` and `%%` operators were considered, but `//`
would conflict with line comments, so these library functions are the
supported approach.

## Other online resources

### [V contributing guide](https://github.com/vlang/v/blob/master/CONTRIBUTING.md)

V would be much less, than what it is today, without the help of all
its contributors. If you like and want to help the V project succeed,
please read that document, choose a task, and dive in!

### [V language documentation](https://docs.vlang.io/introduction.html)
The site has the same information as this document, but split to pages,
for easier reading on mobile devices. Updated automatically on each
commit to the main repository.

### [V standard module documentation](https://modules.vlang.io/)
The site has the documentation of all the modules in V's standard
library (vlib). Updated automatically on each commit to the main
repository.

### [V online playground](https://play.vlang.io/)
The site allows you to enter and edit small V programs, then compile
and run them. Updated automatically on each commit to the main
repository. Use it, to test your ideas, when you do not have access
to a computer or an Android phone, where V has been already installed.

### [Awesome V](https://github.com/vlang/awesome-v)
When you make a cool new project or a library, you can submit it to that
list too. You can also use the list, for ideas about new projects to do
with V.

### [The V language Discord](https://discord.gg/vlang)
This is the place to be, to discuss the V language, learn about latest
developments, quickly get help with issues, witness/participate in
~~epic flame wars~~ constructive criticism exchanges and design decisions.
Join it, and learn more about languages, games, editors, people, Klingons,
Conway's law and the universe.
