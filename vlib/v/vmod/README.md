The `v.vmod` module reads and writes `v.mod` project metadata.
`decode` ignores `//` line comments; `encode` does not write them back.

`Manifest.catalog` stores package names mapped to version strings.
`Manifest.workspaces` stores workspace path strings. Both fields survive
`decode`/`encode` round trips. Catalog keys may be identifiers or quoted names;
duplicate keys and non-string values are errors. Workspaces require an array of strings.

```v oksyntax
import v.vmod

fn main() {
	manifest := vmod.decode("Module { catalog: { foo: '^1.2.0' } workspaces: ['packages/*'] }")!
	assert manifest.catalog['foo'] == '^1.2.0'
	assert manifest.workspaces == ['packages/*']
	decoded := vmod.decode(vmod.encode(manifest))!
	assert decoded.catalog == manifest.catalog
}
```

`Manifest.backend` stores the `backend` field, such as `backend: 'fastc'`. The `v`
command uses it as the default `-b` value for builds of the project.

`Manifest.require_vprod` stores the optional boolean `require_vprod`, which
defaults to `false`. Set `require_vprod: true` in `v.mod` to require a V compiler
built with `-prod`. Rebuild the compiler with `v -prod self` before building the
project. The project's own build flags can omit `-prod`.

`Manifest.value_semantics` stores the optional boolean `value_semantics`, which
defaults to `false`. A module that sets `value_semantics: true` keeps V's value
semantics when an `-ownership` program imports it, like the standard library: its
function bodies are not checked for moves. It does not exempt the project being
compiled. See [ownership](../../../doc/ownership.md).

`Manifest.memory` stores the optional `memory` field, which declares the module's
memory model. Valid values are `''` (unspecified, the default), `'gc'`, `'none'`,
`'nogc'` and `'freestanding'`. Any other value is a parse error. `encode` writes
the field only when it is non-empty.

```v
import v.vmod

fn main() {
	manifest := vmod.decode("Module { name: 'app' memory: 'none' }")!
	assert manifest.memory == 'none'
	assert vmod.decode(vmod.encode(manifest))!.memory == 'none'
}
```

`v memory [--strict-memory] [dir]` reports the declared model for a root `v.mod`
and its local dependencies (`unspecified` when a dependency has no `v.mod` or no
`memory` field). With `--strict-memory`, a root declaring `'none'`, `'nogc'` or
`'freestanding'` requires every dependency to explicitly declare one of those
three models. A root declaring `'gc'` or leaving `memory` unspecified accepts all.

The command includes workspace and development requirements and applies
dependency overrides. It examines local files without installing or changing
versions. See `v help memory` for lookup and error handling.

Catalog remains metadata. `workspaces` is also honored by vpm and by the compiler.
A root manifest that declares it makes vpm aggregate dependencies from the root and matching
member directories, with the lockfile at the workspace root. The compiler resolves imports
against workspace members by manifest name, so siblings build against each other without
being installed. Workspace members take precedence over installed modules. The standard
library and explicitly supplied `-path` roots retain priority. Both the compiler and vpm
use `vmod.workspace_member_dirs` and `vmod.nearest_workspace_root`.
Dependency strings retain their literal meaning in the package manager.
