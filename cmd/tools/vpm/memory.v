module main

import os
import v.help
import v.vmod

const non_gc_memory_models = ['none', 'nogc', 'freestanding']

struct MemoryRow {
	module string
	memory string
}

struct MemoryNode {
	dir          string
	requiring    string
	dependencies []string
}

// vpm_memory prints the memory model declared by the root v.mod and its local
// dependencies. With `--strict-memory`, a non-GC root rejects dependencies that
// declare `gc` or omit a compatible model.
fn vpm_memory(query []string) {
	if settings.is_help || '-h' in os.args[1..] || '--help' in os.args[1..] {
		help.print_and_exit('memory')
	}
	if query.len > 1 {
		vpm_error('`v memory` expects at most one directory.')
		exit(2)
	}
	old_dir := os.getwd()
	defer {
		os.chdir(old_dir) or {}
	}
	if query.len == 1 {
		dir := os.abs_path(query[0])
		if !os.is_dir(dir) {
			vpm_error('`${query[0]}` is not a directory.')
			exit(1)
		}
		os.chdir(dir) or {
			vpm_error('failed to enter `${dir}`: ${err.msg()}')
			exit(1)
		}
	}
	workspace := vmod.nearest_workspace_root(os.getwd())
	if workspace != '' {
		os.chdir(workspace) or {
			vpm_error('failed to enter `${workspace}`: ${err.msg()}')
			exit(1)
		}
	}
	root_dir := os.getwd()
	root_file := os.join_path(root_dir, 'v.mod')
	if !os.is_file(root_file) {
		vpm_error('no v.mod found in `${root_dir}`')
		exit(1)
	}
	root := vmod.from_file(root_file) or {
		vpm_error('failed to read `${root_file}`: ${err.msg()}')
		exit(1)
	}
	rows := collect_memory_rows(root_dir, root) or {
		vpm_error(err.msg())
		exit(1)
	}
	print_memory_table(rows)
	if '--strict-memory' !in os.args[1..] {
		return
	}
	mut violations := 0
	for row in rows[1..] {
		if !memory_compatible(root.memory, row.memory) {
			vpm_error(strict_memory_violation(root, row))
			violations++
		}
	}
	if violations > 0 {
		exit(1)
	}
}

// memory_compatible states the strict compatibility rule: a root declaring `gc`
// or leaving `memory` unspecified accepts every model. A root declaring `none`,
// `nogc` or `freestanding` requires every dependency to explicitly declare one
// of `none`, `nogc` or `freestanding`; `gc` and `unspecified` are rejected.
fn memory_compatible(root_model string, dep_model string) bool {
	if root_model !in non_gc_memory_models {
		return true
	}
	return dep_model in non_gc_memory_models
}

fn display_memory(model string) string {
	return if model == '' { 'unspecified' } else { model }
}

fn strict_memory_violation(root vmod.Manifest, row MemoryRow) string {
	if row.memory == 'unspecified' {
		required := non_gc_memory_models.map("'${it}'").join(', ')
		return '`${row.module}` does not declare a compatible memory model (unspecified); ' +
			'root `${root.name}` requires one of ${required}'
	}
	return '`${row.module}` declares memory `${row.memory}`, incompatible with ' +
		'root `${root.name}` memory `${root.memory}`'
}

// collect_memory_rows walks dependencies from the root through v.mod files that
// are present locally, without contacting the registry or installing anything.
fn collect_memory_rows(root_dir string, root vmod.Manifest) ![]MemoryRow {
	root_label := if root.name != '' { root.name } else { os.file_name(root_dir) }
	mut rows := [MemoryRow{
		module: root_label
		memory: display_memory(root.memory)
	}]
	mut seen_dirs := {
		os.real_path(root_dir): true
	}
	mut unresolved := map[string]bool{}
	overrides := workspace_overrides(root_dir, root)!
	roots := module_roots()
	mut queue := []MemoryNode{}
	// Keep each workspace member as the parent of its own requirements so
	// relative paths and scoped overrides use the declaring manifest.
	for member in workspace_manifests(root_dir, root)! {
		queue << MemoryNode{
			dir:          member.dir
			requiring:    if member.manifest.name != '' { member.manifest.name } else { root.name }
			dependencies: project_dependencies(member.manifest)
		}
	}
	for i := 0; i < queue.len; i++ {
		node := queue[i]
		for dep in node.dependencies {
			key := lockfile_module_key(dep)
			raw := overridden_request_for_module(dep, [key], node.requiring, overrides)
			if requirement_version(raw) == '-' {
				continue
			}
			// Two parents may resolve the same dependency spelling to different
			// directories. Only a resolved directory identifies an installed node.
			path, label := resolve_memory_dep(roots, root_dir, node.dir, raw)
			if path == '' {
				if label !in unresolved {
					unresolved[label] = true
					rows << MemoryRow{ module: label, memory: 'unspecified' }
				}
				continue
			}
			real_dir := os.real_path(path)
			if real_dir in seen_dirs {
				continue
			}
			manifest := vmod.from_file(os.join_path(real_dir, 'v.mod')) or {
				vmod.Manifest{}
			}
			// As in the resolver, a request by path or URL can also be
			// overridden by the module's name once its identity is known.
			effective := overridden_request_for_module(raw, [key, label, manifest.name],
				node.requiring, overrides)
			if requirement_version(effective) == '-' {
				continue
			}
			seen_dirs[real_dir] = true
			rows << MemoryRow{ module: label, memory: display_memory(manifest.memory) }
			queue << MemoryNode{
				dir:          real_dir
				requiring:    if manifest.name != '' { manifest.name } else { label }
				dependencies: manifest.dependencies
			}
		}
	}
	return rows
}

// resolve_memory_dep returns a locally available directory and its display name.
// Explicit paths remain local even if absent. Nested paths are shown relative
// to the project so equal basenames in separate directories stay distinct.
fn resolve_memory_dep(roots []string, root_dir string, parent_dir string, dep string) (string, string) {
	ident := lockfile_module_key(workspace_normalize_dep(dep, parent_dir))
	if ident.starts_with('file://') || os.is_abs_path(os.expand_tilde_to_home(ident)) {
		mut local := os.expand_tilde_to_home(ident.trim_string_left('file://'))
		$if windows {
			if local.len > 2 && local[0] == `/` && local[1].is_letter() && local[2] == `:` {
				local = local[1..]
			}
		}
		rel := os.to_slash(os.path_rel(root_dir, local) or { local })
		label := if rel == '..' || rel.starts_with('../') || os.is_abs_path(rel) {
			rel
		} else {
			'./' + rel
		}
		return if os.is_dir(local) { local } else { '' }, label
	}
	if base, path := resolve_existing_module(roots, dep) {
		return path, lockfile_module_key(module_label(base, path, dep))
	}
	vendored := os.join_path(root_dir, vendor_dir, ident.replace('.', os.path_separator))
	if os.is_dir(vendored) {
		return vendored, ident
	}
	return '', ident
}

fn print_memory_table(rows []MemoryRow) {
	mut width := 'MODULE'.len
	for row in rows {
		if row.module.len > width {
			width = row.module.len
		}
	}
	println('MODULE' + ' '.repeat(width - 'MODULE'.len + 2) + 'MEMORY')
	for row in rows {
		println(row.module + ' '.repeat(width - row.module.len + 2) + row.memory)
	}
}
