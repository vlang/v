# Long paths on Windows

Windows limits most paths to 260 characters (`MAX_PATH`). The system setting
`LongPathsEnabled` lifts that limit only for executables that declare themselves
`longPathAware` in their manifest, or for calls that use `\\?\` paths.

## Executables built by V

On a Windows host, V makes the Windows executables it builds declare `longPathAware`. With
`LongPathsEnabled` turned on, such an executable can create, check and open files past
`MAX_PATH`.

* With TinyCC, V links a manifest that declares `longPathAware` into the executable, as a
  resource (`RT_MANIFEST`, id 1), together with the icon of `-icon` if one is given. The
  resource is built for the machine TinyCC builds for, which V takes from a target triple in
  TinyCC's file name, a `-m32` or `-m64` flag, or else the machine of the TinyCC executable.
  When V cannot read any of these, it writes the external manifest described below instead.
* With a MinGW clang that links through LLD (`ld.lld`, `lld` or `lld-link`), as llvm-mingw's
  does, V links the same resource in an object of its own, as the last input of the link, so a
  manifest the program links itself (as an object or a `.res` file) applies instead, as before.
  The resource is built for the machine that clang's name or flags select (`--target`, `-m32`,
  `-m64`), else for the machine of the host. V asks clang which linker it runs
  (`clang <flags> -###`) and records the answer under its temporary folder, for that clang
  executable, the configuration files beside it, the environment and the flags. With GNU ld or
  another linker, V writes the external manifest instead: GNU ld can drop resources that the
  program links itself beside V's object. When the link fails with V's object, V links once
  more without it and writes the external manifest.
* MinGW GCC links a manifest of its own that declares `longPathAware` already. V leaves it
  unchanged, as it does any manifest the linker or the program's own resources provide.
* Otherwise V writes an external manifest named `<output>.manifest` beside the executable.
  Keep this file beside the executable when distributing it. `v self` moves it alongside the
  replacement compiler and its backup. Cached tools, `v watch run`, and `v build-tools` also
  keep it beside the executable when publishing a build.
* TinyCC links one resource object only. When a program links one of its own (for example an
  object passed with `-ldflags` or `#flag`), the link with V's object fails, and V links again
  without it. The external manifest described below then applies, unless the program's own
  resources hold a manifest (`RT_MANIFEST`, id 1); include `longPathAware` in that one if the
  program needs long paths. With `-icon`, V's object also holds the icon and is not left out,
  so such a build uses the fallback compiler instead of TinyCC.
* Windows ignores an external manifest when the executable embeds one. So if
  `<output>.manifest` exists beside the final executable and is not the file V writes, V
  embeds no manifest in a TinyCC or clang build and leaves that file in control; include
  `longPathAware` there if the program also needs long paths. With MinGW GCC the executable
  always embeds MinGW's manifest, so such a file has no effect there.
* A `<output>.manifest` that an earlier V build wrote is removed once the executable embeds
  a manifest.
* Executables linked by MSVC get no manifest: they load `dbghelp.dll` at startup, and its
  initialization would hang on a long `TMP` (see below) before any V code runs.
* Executables built with the FastC backend (`-b fastc`), shared libraries, and Windows
  executables cross-compiled on another system get no manifest either.
* If the manifest cannot be added, the build still succeeds. V then prints a warning with
  `-v` or `-showcc`, or when the build directory had to move (see below).

V leaves the linked executable intact, preserving its COFF symbols and DWARF debug sections
for `-g` and `-cg` builds. On Windows hosts, icons selected with `-icon` are linked as resource
inputs without rewriting the executable or requiring an external resource compiler. MSVC-style
linkers receive `.res` files so they can merge icons with other resources and embedded manifests;
TinyCC and MinGW receive COFF resource objects.
Cross-compilation keeps using `windres` to link icons as before.

`os.exists` uses `GetFileAttributesW`, so it follows the manifest. The compiler starts a tool
whose path is 260 characters or longer through its `\\?\` form, which `CreateProcessW`
accepts; `os.Process` also takes a `\\?\` path as it is.

## Long TMP and TEMP values

In a `longPathAware` process, Windows' own `GetTempPathW` loops forever when `TMP` is 261
characters or longer (or `TEMP`, or `USERPROFILE`, when the variables before it are unset).
`CreateProcessW` calls it for every program it starts, so such a process would hang at
100% CPU. Programs like `cmd.exe` are `longPathAware` as well.

Before a V program starts another program on Windows (`os.exec`, `os.execute`,
`os.Process`, `os.Command`, `os.system`, `os.execvp`, `os.execve`, `os.open_uri`), it replaces
a temporary folder variable that is too long with a short one, best first:

1. the 8.3 short name of the same folder,
2. `%LOCALAPPDATA%\Temp`,
3. `%SystemRoot%\Temp`.

The program's own environment changes, so child programs inherit the short value. An
environment given to a child explicitly (`os.Process.set_environment`, `os.execve`) gets
the same fix.

## Build directories

`tcc.exe` is not long-path aware, and `CreateProcessW` cannot start a program whose working folder
is past `MAX_PATH`. When the C build directory next to the output (also the one of
`-b fastc`), or the TinyCC preflight directory under the temporary folder, would be 240
characters or longer, V uses a short name
for it under `%LOCALAPPDATA%\v3cc`, which only the user can write to. That per-build directory
is removed after the build; the `v3cc` folder itself stays. Other operating systems keep their
usual build directories.

V links a Windows DLL under its own filename so programs import it by the correct name.
On Windows, a shorter directory also moves if the DLL path reaches `MAX_PATH` and fits
under the short root. If neither staging path fits, V can link a new DLL directly
at its final path. A failed link can leave a partial new file. V always stages a
replacement to protect the existing DLL. If the required path reaches `MAX_PATH`,
TinyCC stops before linking. Use a shorter path or a long-path-aware compiler.

The C build directory stays where it is when a C or linker flag holds a relative path that
leaves it, such as `-L../libs`, since such a path names a file beside the output.
