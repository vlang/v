The `v.vmod` module reads and writes `v.mod` project metadata.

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

Catalog remains metadata. `workspaces` is also honored by vpm and by the compiler:
a root manifest that declares it makes vpm treat the root and matching member
directories as one project, aggregating their dependencies with the lockfile at
the workspace root. The compiler resolves imports against workspace members by
manifest name, so siblings build against each other without being installed.
Workspace members take precedence over installed modules; the standard library
and explicitly supplied `-path` roots retain priority.
`vmod.workspace_member_dirs` and `vmod.nearest_workspace_root` are the shared
helpers both sides use. Dependency strings retain their literal meaning in the
package manager.
