# Project creation

`v new <project_name>` creates a project in a new directory. Put template flags before the name,
for example `v new --lib my_library` or `v new --web my_app`. After normalization, new library names
must start with a lowercase letter and contain only lowercase letters, digits and underscores.
V keywords are rejected before any files are written.
`v init --lib` applies the same checks when deriving a module name from the directory,
after replacing hyphens with underscores.

`v init` sets up the current directory. If it already contains a valid `v.mod`, its module name
is used in the completion message and `.gitignore`. Generated library identifiers
replace hyphens in that name with underscores. The project name and manifest are preserved.
If the manifest cannot be read or its name is empty, the directory name is used,
with hyphens replaced by underscores. This fallback does not rewrite the existing manifest.
`v init --web` preserves existing `assets/main.css` and `templates/index.html` files.
Existing V source files are preserved; a template is generated only when none exist.
When the library identifier differs from the project directory name, its source is generated
in a subdirectory with that identifier so the generated tests can import it. Other libraries
keep their source directly in the project directory.

If the library source filename would mark it as a test or a conditional build, the template
uses hyphens in the filename. For example, `v new --lib load_test` creates `load_test/load-test.v`
with `module load_test`.

Use `v init --lib` for a library or `v init --web` for a web application. Without a template flag,
the executable template is selected. Setup prompts run only when standard input is a terminal.
The manifest encoder preserves quotes in answers such as `It's a tool`.

With Git installed, `v new` initializes a repository and `v init` reuses an enclosing worktree
or initializes a repository outside one. Setup also works without Git. Both commands create
a missing `.gitignore` and keep library source and test directories visible to Git.

Pass `--agents-md` to generate an optional `AGENTS.md` contributor contract, for example
`v new --lib --agents-md my_library` or `v init --agents-md`. Without the flag, no contract is
created. Existing contracts, including symbolic links, are preserved during initialization.
The generated commands match the template: libraries use `v test .` and omit `v run .`.
For an existing project with a custom source layout, the contract describes the source files
without assuming a missing template entry file exists.
