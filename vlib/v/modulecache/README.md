The `v.modulecache` module stores V3 module interfaces, compiled objects, and program plans.

Use `module_headers_with_const_order` when generating interfaces for several modules from the
same checked AST. It builds the declaration, module, and import indexes once for the batch and
preserves each module's source order, attributes, implicit imports, and runtime constant order.
For a single module, `module_header_with_const_order` provides the same header text.

Struct interfaces preserve explicit field types, including names such as `i64 i64`, alongside
embedded fields and field attributes. Cached imports retain the same field reflection and JSON keys.

Cached builds preserve the same module initialization order as uncached builds.
Dependencies initialize before their importers, and direct imports are visited
in source order even when the importer has no `init()` function of its own.

Custom `free()` methods keep their original function scope during incremental rebuilds.
Calling a module's own `free` or a selectively imported function preserves receiver mutations,
while a direct call to builtin `free(receiver)` retains the shallow-copy behavior for named values.

Declaration headers preserve macros that define static storage, including generated string literals.
Parallel C compilation can include these definitions in each translation unit.
GNU `__extension__` markers remain on typedefs and external declarations. Replication checks
recognize these type declarations while continuing to reject external definitions and static state.

Cleanup hooks follow the reverse dependency order, including through modules without
initialization or cleanup hooks. Cleanup-only modules remain included when no startup or
import metadata references them.

`Manager.discard_program_entries(source_files)` invalidates the whole-program C plan,
prepared plan, generic and incremental snapshots, and cached executable for that source set.
It removes their validation stamps while preserving the artifact files and compiled module entries.
When C compilation rejects an incrementally restored program, the driver uses this method before
retrying from sources with incremental restoration disabled.

A module's source signature includes the answers of its `$pkgconfig(...)` conditions. After a
build parsed the module's sources, `Manager.note_parsed_sources` lets the signature include only
the conditions that build evaluated: a condition in a branch that is never taken cannot change
the module. Other builds with the same compile-time inputs then do not ask pkg-config about it.

## Native C object dependencies

The driver keeps the lookup paths reported by the C compiler, including symbolic links.
For GCC native objects, it adds `-fno-canonical-system-headers` to the compile arguments so
a header found through `-isystem` or `-idirafter` stays associated with that search path.
Retargeting the link invalidates its dependency manifest. The added argument also separates
these requests from manifests made by older compilers. The compiler identity is versioned to
invalidate older link plans that could otherwise bypass the new object request.

A TinyCC object that has no valid manifest is compiled with `-MD -MF` to collect dependencies
in the same invocation. It does not need a separate `-M` pass. The completed object is shared
only when file identities, directory entries, and symbolic links establish that the listed
inputs did not change after compilation started. The driver checks those identities again
after hashing the inputs and checks that no earlier include candidate appeared.

If the depfile is missing, malformed, or cannot establish that snapshot, the completed
object remains local to the current build. The driver does not compile it a second time.
Filesystems without sufficient metadata, recently changed paths, and unrelated directory
changes can prevent sharing; the build still uses the completed object.
