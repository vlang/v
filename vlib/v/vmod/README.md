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

`Manifest.required_vprod` stores the optional boolean `required_vprod`, which
defaults to `false`. Set `required_vprod: true` in `v.mod` to require a V compiler
built with `-prod`. Rebuild the compiler with `v -prod self` before building the
project. The project's own build flags can omit `-prod`.

Catalog and workspace fields represent metadata; dependency strings retain their
literal meaning in the package manager.
