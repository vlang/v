module vfs

import strings

// EntryKind is the filesystem role of one entry. Skill files are resources;
// only the generated search index and tool scripts get their own kinds.
pub enum EntryKind {
	directory
	resource
	tool
	search
}

// Entry is the metadata attached to one inode. `content` holds bytes the tree
// can generate locally (tool help and the search index); resource content stays
// empty until the connection layer fills a cache and records it here.
pub struct Entry {
pub mut:
	kind    EntryKind = .directory
	attrs   map[string]string
	size    i64
	content []u8
}

// Child is one directory entry: a name and the inode it points at. Children are
// kept sorted by name, so lookup is a binary search and readdir is stable.
pub struct Child {
pub:
	name string
	ino  u64
}

// Node is one inode in the namespace tree. Hard-linked names share a Node.
pub struct Node {
pub mut:
	ino      u64
	parent   u64
	children []Child
	entry    Entry
}

// Attr is the stat-like view of one entry returned by `Tree.lookup`.
pub struct Attr {
pub:
	ino      u64
	size     i64
	kind     EntryKind
	nlink    u32
	modified i64
}

// DirEntry is one name returned by `Tree.readdir`.
pub struct DirEntry {
pub:
	name string
	ino  u64
	kind EntryKind
}

// FileRef is a file path relative to the tree root, with its inode.
pub struct FileRef {
pub:
	path string
	ino  u64
}

// Tree is an in-memory, read-only namespace projection of one or more MCP
// server catalogs. Inode 1 is the root; inode numbers are stable for a given
// input because every collection is ordered deterministically.
pub struct Tree {
mut:
	nodes  []Node
	nlinks []u32
	limit  int
	used   int
}

// build projects catalogs onto a filesystem tree. With one catalog the root is
// that server's namespace, matching mcpfs's single-server mount. With several,
// each server also gets a top-level directory and the namespaces at the root
// merge them, renaming collisions with a `server:` prefix. `limit` caps the
// projected node count; a value of zero or less means no limit.
pub fn build(catalogs []Catalog, limit int) !Tree {
	if catalogs.len == 0 {
		return error('vfs: at least one catalog is required')
	}
	mut stores := []PathStore{cap: catalogs.len}
	for catalog in catalogs {
		stores << paths_for(catalog)!
	}
	// Reserve the way mcpfs does: every path pays for its ancestors in each
	// view it appears in, plus the roots and the search index.
	projections := if catalogs.len > 1 { 2 } else { 1 }
	mut projected := catalogs.len + 1
	if catalogs.len > 1 {
		projected++
	}
	for store in stores {
		for item in store.items {
			projected += (item.path.len + 1) * projections
		}
	}
	if limit > 0 && projected > limit {
		return error('vfs: catalog projects ${projected} nodes, over the limit of ${limit}')
	}
	if catalogs.len == 1 {
		mut tree := tree_from_paths(stores[0], limit)!
		tree.add_search()!
		return tree
	}
	mut servers := []ServerTree{cap: catalogs.len}
	for i, catalog in catalogs {
		servers << ServerTree{
			name: catalog.server
			tree: tree_from_paths(stores[i], limit)!
		}
	}
	mut tree := merge_trees(servers, limit)!
	tree.add_search()!
	return tree
}

// lookup resolves name inside the directory inode `parent`.
pub fn (t &Tree) lookup(parent u64, name string) !Attr {
	node := t.node(parent) or { return error('vfs: invalid inode ${parent}') }
	mut lo := 0
	mut hi := node.children.len - 1
	for lo <= hi {
		mid := (lo + hi) / 2
		child := node.children[mid]
		if child.name == name {
			child_node := t.node(child.ino) or {
				return error('vfs: dangling inode ${child.ino}')
			}
			return Attr{
				ino:      child.ino
				size:     child_node.entry.size
				kind:     child_node.entry.kind
				nlink:    t.nlinks[int(child.ino) - 1]
				modified: 0
			}
		}
		if child.name < name {
			lo = mid + 1
		} else {
			hi = mid - 1
		}
	}
	return error('vfs: no entry ${name} in inode ${parent}')
}

// readdir lists the children of a directory inode, sorted by name.
pub fn (t &Tree) readdir(ino u64) ![]DirEntry {
	node := t.node(ino) or { return error('vfs: invalid inode ${ino}') }
	if node.entry.kind != .directory {
		return error('vfs: inode ${ino} is not a directory')
	}
	mut entries := []DirEntry{cap: node.children.len}
	for child in node.children {
		child_node := t.node(child.ino) or { return error('vfs: dangling inode ${child.ino}') }
		entries << DirEntry{
			name: child.name
			ino:  child.ino
			kind: child_node.entry.kind
		}
	}
	return entries
}

// read returns the bytes stored for a file inode. A resource that has not been
// cached reads as empty: the connection layer fills cached bytes here after a
// resources/read, while generated files (tools, search) already carry theirs.
pub fn (t &Tree) read(ino u64) ![]u8 {
	node := t.node(ino) or { return error('vfs: invalid inode ${ino}') }
	if node.entry.kind == .directory {
		return error('vfs: inode ${ino} is a directory')
	}
	return node.entry.content
}

// node_count returns the number of inodes in the tree.
pub fn (t &Tree) node_count() int {
	return t.nodes.len
}

// merged_files lists every file in the merged namespaces, in deterministic
// traversal order. Top-level server views are skipped: the merged view already
// contains them.
pub fn (t &Tree) merged_files() []FileRef {
	mut files := []FileRef{}
	t.collect_files(1, '', true, mut files)
	return files
}

fn (t &Tree) collect_files(ino u64, prefix string, at_root bool, mut files []FileRef) {
	for child in t.nodes[int(ino) - 1].children {
		if at_root && child.name !in ['tools', 'resources', 'skills'] {
			continue
		}
		path := if prefix.len == 0 { child.name } else { '${prefix}/${child.name}' }
		if t.nodes[int(child.ino) - 1].entry.kind == .directory {
			t.collect_files(child.ino, path, false, mut files)
		} else {
			files << FileRef{
				path: path
				ino:  child.ino
			}
		}
	}
}

fn (t &Tree) node(ino u64) ?Node {
	if ino == 0 || ino > u64(t.nodes.len) {
		return none
	}
	return t.nodes[int(ino) - 1]
}

fn (t &Tree) child_ino(ino u64, name string) ?u64 {
	if ino == 0 || ino > u64(t.nodes.len) {
		return none
	}
	for child in t.nodes[int(ino) - 1].children {
		if child.name == name {
			return child.ino
		}
		if child.name > name {
			return none
		}
	}
	return none
}

fn (t &Tree) has_child(ino u64, name string) bool {
	return t.child_ino(ino, name) != none
}

fn (t &Tree) search_index() string {
	mut paths := t.merged_files().map(it.path)
	paths.sort()
	mut out := strings.new_builder(paths.len * 16)
	for path in paths {
		out.writeln(path)
	}
	return out.str()
}

fn (mut t Tree) add_search() ! {
	index := t.search_index()
	mut attrs := map[string]string{}
	attrs[attr_mime_type] = 'text/x-shellscript'
	t.add_node(1, 'search', Entry{
		kind:    .search
		attrs:   attrs
		size:    i64(index.len)
		content: index.bytes()
	})!
}

fn (mut t Tree) charge() ! {
	t.used++
	if t.limit > 0 && t.used > t.limit {
		return error('vfs: catalog exceeds the node limit of ${t.limit}')
	}
}

fn (mut t Tree) add_node(parent u64, name string, entry Entry) !u64 {
	t.charge()!
	ino := u64(t.nodes.len) + 1
	t.link_raw(parent, name, ino)!
	t.nodes << Node{
		ino:    ino
		parent: parent
		entry:  entry
	}
	nlink := if entry.kind == .directory { u32(2) } else { u32(1) }
	t.nlinks << nlink
	if entry.kind == .directory {
		t.nlinks[int(parent) - 1] = t.nlinks[int(parent) - 1] + 1
	}
	return ino
}

fn (mut t Tree) link(parent u64, name string, ino u64) ! {
	t.charge()!
	t.link_raw(parent, name, ino)!
}

fn (mut t Tree) link_raw(parent u64, name string, ino u64) ! {
	if parent == 0 || parent > u64(t.nodes.len) {
		return error('vfs: invalid parent inode ${parent}')
	}
	children := t.nodes[int(parent) - 1].children
	mut pos := children.len
	for i, child in children {
		if child.name == name {
			return error('vfs: duplicate entry ${name}')
		}
		if child.name > name {
			pos = i
			break
		}
	}
	t.nodes[int(parent) - 1].children.insert(pos, Child{
		name: name
		ino:  ino
	})
}

fn (mut t Tree) link_entry(parent u64, name string, ino u64) !u64 {
	origin := t.nodes[int(ino) - 1]
	if origin.entry.kind == .directory {
		return t.add_node(parent, name, origin.entry)!
	}
	t.link(parent, name, ino)!
	t.nlinks[int(ino) - 1] = t.nlinks[int(ino) - 1] + 1
	return ino
}

fn directory_entry() Entry {
	return Entry{
		kind:  .directory
		attrs: map[string]string{}
	}
}

fn resource_entry(resource ResourceDesc) Entry {
	mut attrs := map[string]string{}
	attrs[attr_uri] = resource.uri
	if resource.name.len > 0 {
		attrs[attr_name] = resource.name
	}
	if resource.description.len > 0 {
		attrs[attr_description] = resource.description
	}
	if resource.mime_type.len > 0 {
		attrs[attr_mime_type] = resource.mime_type
	}
	kind := if resource.mime_type == 'inode/directory' {
		EntryKind.directory
	} else {
		EntryKind.resource
	}
	return Entry{
		kind:  kind
		attrs: attrs
		size:  resource.size
	}
}

fn tool_entry(tool ToolDesc) Entry {
	mut attrs := map[string]string{}
	attrs[attr_name] = tool.name
	attrs[attr_mime_type] = 'text/x-shellscript'
	if tool.description.len > 0 {
		attrs[attr_description] = tool.description
	}
	if tool.input_schema.len > 0 {
		attrs[attr_input_schema] = tool.input_schema
	}
	content := render_tool(tool)
	return Entry{
		kind:    .tool
		attrs:   attrs
		size:    i64(content.len)
		content: content.bytes()
	}
}

fn render_tool(tool ToolDesc) string {
	mut out := strings.new_builder(64)
	out.writeln('# ${tool.name}')
	if tool.description.len > 0 {
		out.writeln(tool.description)
	}
	if tool.input_schema.len > 0 {
		out.writeln('## Input schema')
		out.writeln(tool.input_schema)
	}
	return out.str()
}

fn skill_manifest_entry(skill SkillDesc) Entry {
	mut attrs := map[string]string{}
	// Read the manifest the extension advertised, not the skill root: a
	// directory URI has no resource bytes.
	attrs[attr_uri] = if skill.manifest_uri != '' {
		skill.manifest_uri
	} else {
		'${skill.uri}/SKILL.md'
	}
	if skill.frontmatter.len > 0 {
		attrs[attr_frontmatter] = skill.frontmatter
	}
	dir := skill_path(skill.uri)
	if dir.len > 0 {
		attrs[attr_name] = dir[dir.len - 1]
	}
	// Frontmatter is metadata, never the file's bytes. A malformed catalog
	// without SKILL.md in the manifest gets the name with no content.
	return Entry{
		kind:  .resource
		attrs: attrs
	}
}

fn skill_file_entry(file SkillFileDesc, frontmatter string) Entry {
	mut attrs := map[string]string{}
	attrs[attr_uri] = file.uri
	if file.digest.len > 0 {
		attrs[attr_digest] = file.digest
	}
	if frontmatter.len > 0 {
		attrs[attr_frontmatter] = frontmatter
	}
	return Entry{
		kind:  .resource
		attrs: attrs
		size:  file.size
	}
}

struct ParentPath {
	name string
	ino  u64
}

struct PathItem {
	path []string
	id   int
}

struct PathStore {
mut:
	items   []PathItem
	ids     map[string]int
	entries []Entry
}

fn new_path_store() PathStore {
	return PathStore{
		ids: map[string]int{}
	}
}

fn (mut store PathStore) store(path []string, entry Entry) int {
	key := path.join('/')
	if key in store.ids {
		id := store.ids[key]
		store.entries[id] = entry
		return id
	}
	id := store.entries.len
	store.ids[key] = id
	store.items << PathItem{
		path: path
		id:   id
	}
	store.entries << entry
	return id
}

fn (store &PathStore) has(path []string) bool {
	return path.join('/') in store.ids
}

fn (mut store PathStore) link_alias(path []string, id int) ! {
	key := path.join('/')
	if key in store.ids {
		if store.ids[key] != id {
			return error('vfs: two catalog entries map to the same path ${key}')
		}
		return
	}
	store.ids[key] = id
	store.items << PathItem{
		path: path
		id:   id
	}
}

fn paths_for(catalog Catalog) !PathStore {
	mut store := new_path_store()
	for tool in catalog.tools {
		store.store(tool_path(tool.name), tool_entry(tool))
	}
	for resource in catalog.resources {
		id := store.store(resource_path(resource.uri), resource_entry(resource))
		if resource.uri.starts_with('skill://') {
			store.link_alias(skill_path(resource.uri), id)!
		}
	}
	for skill in catalog.skills {
		dir := skill_path(skill.uri)
		mut manifest := dir.clone()
		manifest << 'SKILL.md'
		mut manifest_resource := resource_path(skill.uri)
		manifest_resource << 'SKILL.md'
		// Like mcpfs's insert_resource(..., show_skill: true): the same inode
		// is stored under resources/ and aliased under skills/.
		for file in skill.files {
			is_manifest := skill_path(file.uri) == manifest
			frontmatter := if is_manifest { skill.frontmatter } else { '' }
			id := store.store(resource_path(file.uri), skill_file_entry(file, frontmatter))
			store.link_alias(skill_path(file.uri), id)!
		}
		// The Skills extension guarantees SKILL.md is in the manifest. If a
		// catalog is malformed, keep the path but never invent its bytes.
		if !store.has(manifest) {
			id := store.store(manifest_resource, skill_manifest_entry(skill))
			store.link_alias(manifest, id)!
		}
	}
	return store
}

fn compare_paths(a []string, b []string) int {
	limit := if a.len < b.len { a.len } else { b.len }
	for i in 0 .. limit {
		if a[i] < b[i] {
			return -1
		}
		if a[i] > b[i] {
			return 1
		}
	}
	if a.len < b.len {
		return -1
	}
	if a.len > b.len {
		return 1
	}
	return 0
}

fn path_starts_with(path []string, prefix []string) bool {
	if path.len <= prefix.len {
		return false
	}
	for i in 0 .. prefix.len {
		if path[i] != prefix[i] {
			return false
		}
	}
	return true
}

fn tree_from_paths(store PathStore, limit int) !Tree {
	mut tree := Tree{
		limit: limit
		used:  1
	}
	tree.nodes << Node{
		ino:    1
		parent: 1
	}
	tree.nlinks << u32(2)
	mut items := store.items.clone()
	items.sort_with_compare(fn (a &PathItem, b &PathItem) int {
		return compare_paths(a.path, b.path)
	})
	mut entries := store.entries.clone()
	mut inodes := []int{len: entries.len, init: -1}
	mut parents := []ParentPath{}
	for index, item in items {
		mut path := item.path.clone()
		id := item.id
		directory := if inodes[id] >= 0 {
			tree.nodes[inodes[id] - 1].entry.kind == .directory
		} else {
			entries[id].kind == .directory
		}
		// A file that is also a parent keeps its own bytes below ~value.
		if !directory && index + 1 < items.len && path_starts_with(items[index + 1].path, path) {
			path << value_component
		}
		name := path.pop()
		mut shared := 0
		for shared < parents.len && shared < path.len && parents[shared].name == path[shared] {
			shared++
		}
		parents = parents[..shared]
		mut parent := u64(1)
		if shared > 0 {
			parent = parents[shared - 1].ino
		}
		for j := shared; j < path.len; j++ {
			ino := tree.add_node(parent, path[j], directory_entry())!
			parents << ParentPath{
				name: path[j]
				ino:  ino
			}
			parent = ino
		}
		mut ino := u64(0)
		if inodes[id] < 0 {
			ino = tree.add_node(parent, name, entries[id])!
			inodes[id] = int(ino)
		} else {
			ino = tree.link_entry(parent, name, u64(inodes[id]))!
		}
		if directory {
			parents << ParentPath{
				name: name
				ino:  ino
			}
		}
	}
	return tree
}

struct ServerTree {
	name string
	tree Tree
}

struct PendingPath {
	parent  u64
	origins []u64
}

fn server_of(ino u64, offsets []u64) int {
	mut server := 0
	for i, offset in offsets {
		if offset < ino {
			server = i
		} else {
			break
		}
	}
	return server
}

fn merge_trees(servers []ServerTree, limit int) !Tree {
	mut tree := Tree{
		limit: limit
		used:  1
	}
	tree.nodes << Node{
		ino:    1
		parent: 1
	}
	tree.nlinks << u32(2)
	mut roots := []u64{cap: servers.len}
	mut offsets := []u64{cap: servers.len}
	mut names := map[string]bool{}
	for source in servers {
		name := source.name
		if name.len == 0 {
			return error('vfs: server name cannot be empty')
		}
		directory := server_dir_name(name)
		if directory in names {
			return error('vfs: duplicate server directory ${directory}')
		}
		names[directory] = true
		offset := u64(tree.nodes.len)
		offsets << offset
		roots << offset + 1
		for index, node in source.tree.nodes {
			mut children := []Child{cap: node.children.len}
			for child in node.children {
				children << Child{
					name: child.name
					ino:  child.ino + offset
				}
			}
			moved := Node{
				ino:      offset + u64(index) + 1
				parent:   if index == 0 { u64(1) } else { node.parent + offset }
				children: children
				entry:    node.entry
			}
			tree.nodes << moved
		}
		for nlink in source.tree.nlinks {
			tree.nlinks << nlink
		}
		tree.used += source.tree.used
		tree.link(1, directory, offset + 1)!
		tree.nlinks[0] = tree.nlinks[0] + 1
	}
	for namespace in ['tools', 'resources', 'skills'] {
		mut origins := []u64{}
		for root in roots {
			if child := tree.child_ino(root, namespace) {
				origins << child
			}
		}
		if origins.len == 0 {
			continue
		}
		namespace_root := tree.add_node(1, namespace, directory_entry())!
		mut pending := [PendingPath{
			parent:  namespace_root
			origins: origins
		}]
		for pending.len > 0 {
			item := pending.pop()
			if item.origins.len == 1 {
				origin := item.origins[0]
				children := tree.nodes[int(origin) - 1].children.clone()
				for child in children {
					tree.add_alias(item.parent, child.name, [child.ino], mut pending)!
				}
				continue
			}
			mut grouped := map[string][]u64{}
			for origin in item.origins {
				for child in tree.nodes[int(origin) - 1].children {
					mut list := grouped[child.name]
					list << child.ino
					grouped[child.name] = list
				}
			}
			mut grouped_names := grouped.keys()
			grouped_names.sort()
			for grouped_name in grouped_names {
				grouped_origins := grouped[grouped_name]
				mut conflict := false
				if grouped_origins.len > 1 {
					for origin in grouped_origins {
						node := tree.nodes[int(origin) - 1]
						if node.entry.kind != .directory || attr_uri in node.entry.attrs
							|| (namespace == 'skills' && tree.has_child(origin, 'SKILL.md')) {
							conflict = true
							break
						}
					}
				}
				if conflict {
					for origin in grouped_origins {
						server := server_of(origin, offsets)
						new_name := collision_name(servers[server].name, grouped_name)
						tree.add_alias(item.parent, new_name, [origin], mut pending)!
					}
				} else {
					tree.add_alias(item.parent, grouped_name, grouped_origins, mut pending)!
				}
			}
		}
	}
	return tree
}

fn (mut t Tree) add_alias(parent u64, name string, origins []u64, mut pending []PendingPath) ! {
	mut child := u64(0)
	if origins.len == 1 {
		child = t.link_entry(parent, name, origins[0])!
	} else {
		child = t.add_node(parent, name, directory_entry())!
	}
	if t.nodes[int(child) - 1].entry.kind == .directory {
		pending << PendingPath{
			parent:  child
			origins: origins
		}
	}
}
