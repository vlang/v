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
	dir      string
	manifest vmod.Manifest
}

// vpm_memory prints the memory model declared by the root v.mod and its local
// dependencies. With `--strict-memory`, a non-GC root rejects dependencies that
// declare `gc` or omit a compatible model.
fn vpm_memory(query []string) {
	if settings.is_help || '-h' in os.args[1..] || '--help' in os.args[1..] {
		help.print_and_exit('vpm')
	}
	if query.len > 1 {
		vpm_error('`vpm memory` expects at most one directory.')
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
	root_dir := os.getwd()
	root := vmod.from_file(os.join_path(root_dir, 'v.mod')) or {
		vpm_error('no v.mod found in `${root_dir}`: ${err.msg()}')
		exit(1)
	}
	rows := collect_memory_rows(root_dir, root)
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
fn collect_memory_rows(root_dir string, root vmod.Manifest) []MemoryRow {
	root_label := if root.name != '' { root.name } else { os.file_name(root_dir) }
	mut rows := [MemoryRow{
		module: root_label
		memory: display_memory(root.memory)
	}]
	mut seen_dirs := {
		os.real_path(root_dir): true
	}
	mut seen_labels := {
		root_label: true
	}
	mut queue := [MemoryNode{
		dir:      root_dir
		manifest: root
	}]
	for i := 0; i < queue.len; i++ {
		node := queue[i]
		mut raw_deps := node.manifest.dependencies.clone()
		if i == 0 {
			raw_deps = project_deps_for_manifest(root_dir, root) or { root.dependencies }
		}
		for dep in raw_deps {
			label := dep_label(node.dir, dep)
			if label in seen_labels {
				continue
			}
			dep_dir := resolve_memory_dep_dir(root_dir, node.dir, dep)
			if dep_dir == '' {
				seen_labels[label] = true
				rows << MemoryRow{ module: label, memory: 'unspecified' }
				continue
			}
			real_dir := os.real_path(dep_dir)
			if real_dir in seen_dirs {
				continue
			}
			manifest := vmod.from_file(os.join_path(real_dir, 'v.mod')) or {
				seen_labels[label] = true
				rows << MemoryRow{ module: label, memory: 'unspecified' }
				continue
			}
			seen_dirs[real_dir] = true
			seen_labels[label] = true
			rows << MemoryRow{ module: label, memory: display_memory(manifest.memory) }
			queue << MemoryNode{
				dir:      real_dir
				manifest: manifest
			}
		}
	}
	return rows
}

fn dep_label(parent_dir string, dep string) string {
	if local_memory_dep_path(parent_dir, dep) != '' {
		return dep
	}
	return lockfile_module_key(dep)
}

// resolve_memory_dep_dir finds the local directory of a dependency string,
// preferring filesystem path dependencies, then installed/local vpm modules.
fn resolve_memory_dep_dir(root_dir string, parent_dir string, dep string) string {
	local := local_memory_dep_path(parent_dir, dep)
	if local != '' {
		if os.is_file(os.join_path(local, 'v.mod')) {
			return local
		}
		return ''
	}
	if root_path, path := resolve_existing_module(module_roots(), dep) {
		_ = root_path
		if os.is_file(os.join_path(path, 'v.mod')) {
			return path
		}
	}
	ident := lockfile_module_key(dep)
	rel := ident.replace('.', os.path_separator)
	for base in [root_dir, os.vmodules_dir(), os.join_path(root_dir, vendor_dir)] {
		candidate := os.join_path(base, rel)
		if os.is_file(os.join_path(candidate, 'v.mod')) {
			return candidate
		}
	}
	return ''
}

// local_memory_dep_path returns the directory for a filesystem path dependency
// (./foo, ../foo, ~/foo, file://..., or an absolute path), or '' for registered
// names and VCS URLs.
fn local_memory_dep_path(parent_dir string, dep string) string {
	mut ident, _ := dep.rsplit_once('@') or { dep, '' }
	if dep.starts_with('git@') {
		ident = dep
	}
	if ident.starts_with('git@') || ident.starts_with('http://')
		|| ident.starts_with('https://') {
		return ''
	}
	mut path := os.expand_tilde_to_home(ident.trim_string_left('file://'))
	$if windows {
		if path.len > 2 && path[0] == `/` && path[1].is_letter() && path[2] == `:` {
			path = path[1..]
		}
	}
	is_explicit_path := path.starts_with('./') || path.starts_with('../')
		|| ident.starts_with('~/') || ident.starts_with('file://') || os.is_abs_path(path)
	if !is_explicit_path && !os.is_dir(os.join_path(parent_dir, path)) {
		return ''
	}
	if !os.is_abs_path(path) {
		path = os.join_path(parent_dir, path)
	}
	return os.abs_path(path)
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
