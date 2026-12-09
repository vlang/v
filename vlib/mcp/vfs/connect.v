module vfs

import crypto.sha256
import encoding.base64
import io
import io.fs
import json2 as json
import mcp
import os
import sync

// Config controls a mounted VFS. `cache` bounds each server's resource cache,
// `open_handles` and `snapshot_bytes` limit open files (zero means unlimited),
// and `catalog_limit` caps the projected node count (zero or less is no limit).
pub struct Config {
pub:
	cache          CacheConfig = default_cache_config()
	open_handles   int
	snapshot_bytes i64
	catalog_limit  int = 262_144
}

// Backend is one mounted server: its live client and its private URI cache.
struct Backend {
mut:
	client &mcp.Client
	cache  Cache
}

// HandleLimits bounds the open file table. A non-positive value is unlimited.
struct HandleLimits {
	handles int
	bytes   i64
}

// HandleTable tracks open files and their snapshot bytes. It is shared between
// the Vfs and the open file adapters, so it owns its own mutex.
struct HandleTable {
mut:
	mu      sync.Mutex
	open    map[string]int
	next_id u64 = 1
	handles int
	bytes   i64
	limits  HandleLimits
}

// reserve books a new handle for `size` bytes or fails when a limit is hit.
fn (mut t HandleTable) reserve(size int) !u64 {
	t.mu.lock()
	defer {
		t.mu.unlock()
	}
	if t.limits.handles > 0 && t.handles >= t.limits.handles {
		return error('vfs: open handle limit of ${t.limits.handles} reached')
	}
	if t.limits.bytes > 0 && t.bytes + i64(size) > t.limits.bytes {
		return error('vfs: snapshot byte limit of ${t.limits.bytes} reached')
	}
	id := t.next_id
	t.next_id++
	t.open[id.str()] = size
	t.handles++
	t.bytes += i64(size)
	return id
}

// release drops one handle. A double close is ignored.
fn (mut t HandleTable) release(id u64) {
	t.mu.lock()
	defer {
		t.mu.unlock()
	}
	key := id.str()
	size := t.open[key] or { return }
	t.handles--
	t.bytes -= i64(size)
	t.open.delete(key)
}

// Vfs is a live, read-only MCP namespace: the projected tree, one backend per
// server, the inode-to-server map, and the open file table.
pub struct Vfs {
pub:
	config Config
mut:
	tree     Tree
	backends []Backend
	// owners maps an inode to its server index; -1 means "the first server".
	owners []int
	table  &HandleTable
	// mu guards the tree entries and the per-server caches. The handle table
	// has its own mutex because open files outlive a call into the Vfs.
	mu sync.Mutex
}

// connect opens every server, discovers its catalog, and mounts the merged
// namespace. The returned clients are in the same order as `servers`; they stay
// alive until the caller closes them (or calls `Vfs.close`).
pub fn connect(servers []ServerSpec, config Config) !(&Vfs, []&mcp.Client) {
	if servers.len == 0 {
		return error('vfs: at least one server is required')
	}
	mut clients := []&mcp.Client{cap: servers.len}
	for spec in servers {
		client := connect_spec(spec) or {
			close_clients(clients)
			return err
		}
		clients << client
	}
	mounted := mount_clients(servers, clients, config) or {
		close_clients(clients)
		return err
	}
	return mounted, clients
}

// close_clients releases a list of connected clients.
fn close_clients(clients []&mcp.Client) {
	for client in clients {
		client.close()
	}
}

// mount_clients initializes already-connected clients, discovers their
// catalogs in server order, and builds the Vfs. It is the half of `connect`
// that a test can drive with an in-memory transport.
fn mount_clients(servers []ServerSpec, clients []&mcp.Client, config Config) !&Vfs {
	if servers.len == 0 {
		return error('vfs: at least one server is required')
	}
	if servers.len != clients.len {
		return error('vfs: ${servers.len} servers but ${clients.len} clients')
	}
	if servers.len > 1 {
		mut names := map[string]bool{}
		for spec in servers {
			if spec.name == '' {
				return error('vfs: every server needs a name when mounting more than one')
			}
			if spec.name in names {
				return error('vfs: duplicate server name `${spec.name}`')
			}
			names[spec.name] = true
		}
	}
	mut catalogs := []Catalog{cap: servers.len}
	for index, spec in servers {
		mut client := clients[index]
		client.initialize()!
		catalogs << discover(client, spec)!
	}
	tree := build(catalogs, config.catalog_limit)!
	owners := build_owners(&tree, catalogs)
	mut backends := []Backend{cap: servers.len}
	for index in 0 .. servers.len {
		cache := new_cache(config.cache)!
		backends << Backend{
			client: clients[index]
			cache:  cache
		}
	}
	return &Vfs{
		config:   config
		tree:     tree
		backends: backends
		owners:   owners
		table:    &HandleTable{
			open:   map[string]int{}
			limits: HandleLimits{
				handles: config.open_handles
				bytes:   config.snapshot_bytes
			}
		}
	}
}

// close releases every mounted client.
pub fn (v &Vfs) close() {
	for backend in v.backends {
		backend.client.close()
	}
}

// PageParams is the cursor payload shared by the paginated list methods.
struct PageParams {
	cursor string @[omitempty]
}

// ToolsPage is one page of `tools/list`.
struct ToolsPage {
	tools       []mcp.Tool
	next_cursor string @[json: nextCursor]
}

// ResourcesPage is one page of `resources/list`.
struct ResourcesPage {
	resources   []mcp.Resource
	next_cursor string @[json: nextCursor]
}

// SkillsPage is one page of `skills/list`.
struct SkillsPage {
	skills      []mcp.Skill
	next_cursor string @[json: nextCursor]
}

// max_pages bounds a paginated listing so a server that repeats a cursor
// cannot loop discovery forever.
const max_pages = 4096

// discover fills one Catalog from a client: paginated tools and resources,
// skills only when the Skills extension is declared, then the explicit
// resource URIs of the spec.
fn discover(client &mcp.Client, spec ServerSpec) !Catalog {
	mut tools := []ToolDesc{}
	for tool in list_tools(client)! {
		tools << ToolDesc{
			name:         tool.name
			description:  tool.description
			input_schema: tool.input_schema
		}
	}
	mut resources := []ResourceDesc{}
	for resource in list_resources(client)! {
		resources << resource_desc(resource)
	}
	mut skills := []SkillDesc{}
	if _ := client.extension(mcp.skills_extension) {
		for skill in list_skills(client)! {
			skills << skill_desc(skill)
		}
	}
	for uri in spec.resources {
		resources << ResourceDesc{
			uri: uri
		}
	}
	return Catalog{
		server:    spec.name
		tools:     tools
		resources: resources
		skills:    skills
	}
}

// resource_desc converts one advertised resource to its catalog entry.
fn resource_desc(resource mcp.Resource) ResourceDesc {
	size := if advertised := resource.size { i64(advertised) } else { i64(0) }
	return ResourceDesc{
		uri:         resource.uri
		name:        resource.name
		description: resource.description
		mime_type:   resource.mime_type
		size:        size
	}
}

// skill_desc converts one advertised skill. The Skills extension names the
// SKILL.md URI; the catalog uses the skill root, like the tree expects. A
// dynamic skill has no file manifest, so it contributes no files.
fn skill_desc(skill mcp.Skill) SkillDesc {
	mut files := []SkillFileDesc{}
	if resources := skill.resources_array() {
		for file in resources {
			files << SkillFileDesc{
				uri:    file.uri
				digest: file.digest
				size:   i64(file.size)
			}
		}
	}
	return SkillDesc{
		uri:         skill_root(skill.uri)
		frontmatter: skill.frontmatter
		files:       files
	}
}

// skill_root strips the SKILL.md file name from a skill URI.
fn skill_root(uri string) string {
	if uri.ends_with('/SKILL.md') {
		return uri[..uri.len - '/SKILL.md'.len]
	}
	return uri
}

// list_tools follows `tools/list` pagination.
fn list_tools(client &mcp.Client) ![]mcp.Tool {
	mut all := []mcp.Tool{}
	mut cursor := ''
	mut seen := map[string]bool{}
	for page := 0; page <= max_pages; page++ {
		result := client.request[PageParams, ToolsPage]('tools/list', PageParams{
			cursor: cursor
		})!
		all << result.tools
		if result.next_cursor == '' {
			return all
		}
		if result.next_cursor in seen {
			return error('vfs: tools/list repeats the cursor `${result.next_cursor}`')
		}
		seen[result.next_cursor] = true
		cursor = result.next_cursor
	}
	return error('vfs: tools/list exceeds ${max_pages} pages')
}

// list_resources follows `resources/list` pagination. A server that does not
// implement the method at all on its first page is treated as having none,
// like mcpfs does for template-only servers.
fn list_resources(client &mcp.Client) ![]mcp.Resource {
	mut all := []mcp.Resource{}
	mut cursor := ''
	mut seen := map[string]bool{}
	for page := 0; page <= max_pages; page++ {
		result := client.request[PageParams, ResourcesPage]('resources/list', PageParams{
			cursor: cursor
		}) or {
			if page == 0 && err.code() == mcp.method_not_found.code {
				return all
			}
			return err
		}
		all << result.resources
		if result.next_cursor == '' {
			return all
		}
		if result.next_cursor in seen {
			return error('vfs: resources/list repeats the cursor `${result.next_cursor}`')
		}
		seen[result.next_cursor] = true
		cursor = result.next_cursor
	}
	return error('vfs: resources/list exceeds ${max_pages} pages')
}

// list_skills follows `skills/list` pagination.
fn list_skills(client &mcp.Client) ![]mcp.Skill {
	mut all := []mcp.Skill{}
	mut cursor := ''
	mut seen := map[string]bool{}
	for page := 0; page <= max_pages; page++ {
		result := client.request[PageParams, SkillsPage]('skills/list', PageParams{
			cursor: cursor
		})!
		all << result.skills
		if result.next_cursor == '' {
			return all
		}
		if result.next_cursor in seen {
			return error('vfs: skills/list repeats the cursor `${result.next_cursor}`')
		}
		seen[result.next_cursor] = true
		cursor = result.next_cursor
	}
	return error('vfs: skills/list exceeds ${max_pages} pages')
}

// resolve_ino walks a slash-separated tree path and returns its inode.
fn resolve_ino(tree &Tree, path string) ?u64 {
	mut ino := u64(1)
	for part in path.split('/') {
		if part == '' {
			continue
		}
		attr := tree.lookup(ino, part) or { return none }
		ino = attr.ino
	}
	return ino
}

// build_owners maps file inodes to their server. Hard links share an inode, so
// the merged views and the per-server views agree. With one server everything
// belongs to it and every slot stays -1.
fn build_owners(tree &Tree, catalogs []Catalog) []int {
	mut owners := []int{len: tree.node_count(), init: -1}
	if catalogs.len == 1 {
		return owners
	}
	for index, catalog in catalogs {
		mut paths := []string{}
		for tool in catalog.tools {
			paths << tool_path(tool.name).join('/')
		}
		for resource in catalog.resources {
			paths << resource_path(resource.uri).join('/')
		}
		for skill in catalog.skills {
			paths << skill_path(skill.uri).join('/')
			for file in skill.files {
				paths << resource_path(file.uri).join('/')
				paths << skill_path(file.uri).join('/')
			}
		}
		server_dir := server_dir_name(catalog.server)
		for path in paths {
			if ino := resolve_ino(tree, '${server_dir}/${path}') {
				owners[int(ino) - 1] = index
			}
			if ino := resolve_ino(tree, path) {
				owners[int(ino) - 1] = index
			}
		}
	}
	return owners
}

// owner returns the backend serving an inode. The first server is the default.
fn (v &Vfs) owner(ino u64) int {
	if ino == 0 || ino > u64(v.owners.len) {
		return 0
	}
	index := v.owners[int(ino) - 1]
	return if index < 0 { 0 } else { index }
}

// path_parts splits a slash-separated path, dropping empty and `.` segments.
// `..` is kept so resolve can reject it.
fn path_parts(name string) []string {
	mut parts := []string{}
	for part in name.split('/') {
		if part == '' || part == '.' {
			continue
		}
		parts << part
	}
	return parts
}

// base_name returns the last component of a slash-separated path.
fn base_name(name string) string {
	parts := path_parts(name)
	if parts.len == 0 {
		return '/'
	}
	return parts[parts.len - 1]
}

// resolve maps a slash-separated path to its tree attribute. The root is '' or
// '/' or '.'.
fn (v &Vfs) resolve(name string) !Attr {
	mut ino := u64(1)
	mut attr := Attr{
		ino:  1
		kind: .directory
	}
	for part in path_parts(name) {
		if part == '..' {
			return error('vfs: `..` does not resolve inside a mount')
		}
		attr = v.tree.lookup(ino, part)!
		ino = attr.ino
	}
	return attr
}

// info_for renders the stat view of one entry.
fn (v &Vfs) info_for(attr Attr, name string) VfsFileInfo {
	typ := if attr.kind == .directory { os.FileType.directory } else { os.FileType.regular }
	size := if attr.size > 0 { u64(attr.size) } else { u64(0) }
	return VfsFileInfo{
		name_: name
		size_: size
		typ:   typ
	}
}

// record_content stores fetched bytes on the node so later stats and reads see
// the same snapshot.
fn (mut t Tree) record_content(ino u64, data []u8) {
	if ino == 0 || ino > u64(t.nodes.len) {
		return
	}
	t.nodes[int(ino) - 1].entry.content = data
	t.nodes[int(ino) - 1].entry.size = i64(data.len)
}

// VfsFileInfo is the io.fs.FileInfo adapter of one tree entry.
struct VfsFileInfo {
	name_     string
	size_     u64
	typ       os.FileType
	mod_time_ i64
}

// name returns the entry name.
fn (i VfsFileInfo) name() string {
	return i.name_
}

// size returns the advertised or observed size in bytes.
fn (i VfsFileInfo) size() u64 {
	return i.size_
}

// mode returns the file type with read-only permissions.
fn (i VfsFileInfo) mode() os.FileMode {
	return os.FileMode{
		typ:    i.typ
		owner:  os.FilePermission{
			read: true
		}
		group:  os.FilePermission{
			read: true
		}
		others: os.FilePermission{
			read: true
		}
	}
}

// mod_time returns the modification time. A read-only mount never modifies an
// entry, so it is zero.
fn (i VfsFileInfo) mod_time() i64 {
	return i.mod_time_
}

// is_dir reports whether the entry is a directory.
fn (i VfsFileInfo) is_dir() bool {
	return i.typ == .directory
}

// VfsDirEntry is the io.fs.DirEntry adapter of one child.
struct VfsDirEntry {
	name_ string
	info_ VfsFileInfo
}

// name returns the child name.
fn (e VfsDirEntry) name() string {
	return e.name_
}

// is_dir reports whether the child is a directory.
fn (e VfsDirEntry) is_dir() bool {
	return e.info_.is_dir()
}

// typ returns the child file type.
fn (e VfsDirEntry) typ() os.FileType {
	return e.info_.typ
}

// info returns the child's stat view.
fn (e VfsDirEntry) info() !fs.FileInfo {
	return fs.FileInfo(e.info_)
}

// VfsFile is an open file. It owns an immutable byte snapshot, so seeks and
// partial reads stay consistent even after the cache expires or is cleared.
struct VfsFile {
mut:
	data   []u8
	offset int
	info   VfsFileInfo
	table  &HandleTable
	id     u64
	closed bool
}

// read copies the next bytes of the snapshot into buf.
fn (mut f VfsFile) read(mut buf []u8) !int {
	if f.offset >= f.data.len {
		return io.Eof{}
	}
	read := copy(mut buf, f.data[f.offset..])
	f.offset += read
	return read
}

// stat returns the open file's stat view.
fn (f VfsFile) stat() !fs.FileInfo {
	return fs.FileInfo(f.info)
}

// close releases the handle. It is safe to call more than once.
fn (mut f VfsFile) close() {
	if f.closed {
		return
	}
	f.closed = true
	f.table.release(f.id)
}

// open implements io.fs.FS. The returned file is a snapshot of the entry.
pub fn (v &Vfs) open(name string) !fs.File {
	attr := v.resolve(name)!
	if attr.kind == .directory {
		return error('vfs: cannot open directory `${name}`')
	}
	data := v.read_file(name)!
	id := v.table.reserve(data.len)!
	return fs.File(VfsFile{
		data:  data
		info:  v.info_for(attr, base_name(name))
		table: v.table
		id:    id
	})
}

// read_dir implements io.fs.ReadDirFS.
pub fn (v &Vfs) read_dir(name string) ![]fs.DirEntry {
	attr := v.resolve(name)!
	if attr.kind != .directory {
		return error('vfs: `${name}` is not a directory')
	}
	entries := v.tree.readdir(attr.ino)!
	mut result := []fs.DirEntry{cap: entries.len}
	for entry in entries {
		node := v.tree.nodes[int(entry.ino) - 1]
		size := if node.entry.size > 0 { u64(node.entry.size) } else { u64(0) }
		typ := if entry.kind == .directory { os.FileType.directory } else { os.FileType.regular }
		result << fs.DirEntry(VfsDirEntry{
			name_: entry.name
			info_: VfsFileInfo{
				name_: entry.name
				size_: size
				typ:   typ
			}
		})
	}
	return result
}

// read_file implements io.fs.ReadFileFS. A resource is served from its cache
// or read from the server; generated files return their tree bytes.
pub fn (v &Vfs) read_file(name string) ![]u8 {
	attr := v.resolve(name)!
	if attr.kind == .directory {
		return error('vfs: `${name}` is a directory')
	}
	if attr.kind != .resource {
		return v.tree.read(attr.ino)
	}
	return v.resource_bytes(attr.ino)
}

// stat implements io.fs.StatFS. It reports the last known metadata without
// fetching a resource, like mcpfs.
pub fn (v &Vfs) stat(name string) !fs.FileInfo {
	attr := v.resolve(name)!
	return fs.FileInfo(v.info_for(attr, base_name(name)))
}

// ReadResourceParams is the payload of a `resources/read` request.
struct ReadResourceParams {
	uri string
}

// ResourceReadEnvelope keeps the read result raw: `contents` is preserved
// verbatim for multipart replies, and `ttlMs` is optional because it only
// exists on 2026-07-28 results.
struct ResourceReadEnvelope {
	contents string @[raw]
	ttl_ms   ?int   @[json: ttlMs]
}

// ContentBlock is the part of a resource content block a single-block reply
// needs. Optional fields distinguish an absent member from an empty one.
struct ContentBlock {
	mime_type string @[json: mimeType]
	text      ?string
	blob      ?string
}

// FetchedResource is one resources/read reply, decoded.
struct FetchedResource {
	bytes     []u8
	mime_type string
	ttl_ms    i64 = -1
}

// resource_bytes returns a resource's bytes from the cache, or fetches and
// caches them. A per-entry ttlMs only shortens the cache default.
fn (v &Vfs) resource_bytes(ino u64) ![]u8 {
	entry := v.tree.nodes[int(ino) - 1].entry
	uri := entry.attrs[attr_uri] or { return v.tree.read(ino) }
	backend := v.owner(ino)
	v.mu.lock()
	cached := v.backends[backend].cache.get(uri)
	v.mu.unlock()
	if cached_entry := cached {
		v.mu.lock()
		v.tree.record_content(ino, cached_entry.data)
		v.mu.unlock()
		return cached_entry.data
	}
	fetched := v.fetch(backend, uri)!
	digest := verify_integrity(uri, entry, fetched.bytes)!
	v.mu.lock()
	v.backends[backend].cache.put_entry(CacheEntry{
		uri:       uri
		data:      fetched.bytes
		mime_type: fetched.mime_type
		digest:    digest
		ttl_ms:    fetched.ttl_ms
	})
	v.tree.record_content(ino, fetched.bytes)
	v.mu.unlock()
	return fetched.bytes
}

// fetch performs one `resources/read`.
fn (v &Vfs) fetch(backend int, uri string) !FetchedResource {
	mut client := v.backends[backend].client
	response := client.request_message('resources/read', ReadResourceParams{
		uri: uri
	})!
	if response.error.code != 0 {
		return response.error.err()
	}
	return decode_resource_result(response.result)
}

// decode_resource_result turns a read result into bytes. One text or blob
// block becomes its payload; any other count becomes the raw JSON array of
// blocks, so a multipart reply stays lossless.
fn decode_resource_result(raw string) !FetchedResource {
	envelope := json.decode_standard[ResourceReadEnvelope](raw.trim_space())!
	contents := envelope.contents.trim_space()
	if contents.len == 0 || contents == 'null' {
		return error('vfs: resources/read returned no contents')
	}
	blocks := json.decode_standard[[]ContentBlock](contents)!
	ttl := if ttl_ms := envelope.ttl_ms { i64(ttl_ms) } else { i64(-1) }
	if blocks.len == 1 {
		block := blocks[0]
		if text := block.text {
			return FetchedResource{
				bytes:     text.bytes()
				mime_type: block.mime_type
				ttl_ms:    ttl
			}
		}
		if blob := block.blob {
			return FetchedResource{
				bytes:     base64.decode(blob)
				mime_type: block.mime_type
				ttl_ms:    ttl
			}
		}
		return error('vfs: unsupported resource content block')
	}
	return FetchedResource{
		bytes:     contents.bytes()
		mime_type: 'application/json'
		ttl_ms:    ttl
	}
}

// verify_integrity checks an advertised skill-file digest and size and returns
// the digest of the bytes.
fn verify_integrity(uri string, entry Entry, data []u8) !string {
	digest := 'sha256:' + sha256.hexhash(data.bytestr())
	advertised := entry.attrs[attr_digest] or { '' }
	if advertised != '' {
		expected := if advertised.starts_with('sha256:') {
			advertised
		} else {
			'sha256:${advertised}'
		}
		if expected != digest {
			return error('vfs: digest mismatch for ${uri}: expected ${expected}, got ${digest}')
		}
		if i64(data.len) != entry.size {
			return error('vfs: size mismatch for ${uri}: expected ${entry.size}, got ${data.len}')
		}
	}
	return digest
}

// CallToolParams is the payload of `tools/call`.
struct CallToolParams {
	name      string
	arguments map[string]json.Any
}

// ToolStatus says how a tool result was selected.
pub enum ToolStatus {
	json
	error
	text
}

// ToolOutput is one tool result: the selected bytes and how they were chosen.
pub struct ToolOutput {
pub:
	bytes  []u8
	status ToolStatus
}

// ToolErrorPayload is the JSON diagnostic of a failed tools/call.
struct ToolErrorPayload {
	code    int
	message string
}

// ToolContentBlock is the part of a tool content block the selection needs.
struct ToolContentBlock {
	type_       string @[json: type]
	text        string
	annotations string @[raw]
}

// invoke calls the tool at `path`. A tool error keeps the whole result JSON,
// structuredContent wins over content, a single unannotated text block is
// returned as JSON-encoded text, and anything else is the content array. The
// server's resource cache is cleared afterwards because a tool may have
// changed it.
pub fn (v &Vfs) invoke(path string, arguments map[string]json.Any) !ToolOutput {
	attr := v.resolve(path)!
	if attr.kind != .tool {
		return error('vfs: `${path}` is not a tool')
	}
	entry := v.tree.nodes[int(attr.ino) - 1].entry
	name := entry.attrs[attr_name] or { return error('vfs: tool `${path}` has no name') }
	backend := v.owner(attr.ino)
	mut client := v.backends[backend].client
	response := client.request_message('tools/call', CallToolParams{
		name:      name
		arguments: arguments
	})!
	v.mu.lock()
	v.backends[backend].cache.clear()
	v.mu.unlock()
	if response.error.code != 0 {
		payload := json.encode(ToolErrorPayload{
			code:    response.error.code
			message: response.error.message
		})
		return ToolOutput{
			bytes:  payload.bytes()
			status: .error
		}
	}
	result := json.decode_standard[mcp.ToolResult](response.result.trim_space())!
	if result.is_error {
		return ToolOutput{
			bytes:  response.result.bytes()
			status: .error
		}
	}
	if result.structured_content != '' {
		return ToolOutput{
			bytes:  result.structured_content.bytes()
			status: .json
		}
	}
	content := result.content.trim_space()
	blocks := json.decode_standard[[]ToolContentBlock](content) or { []ToolContentBlock{} }
	if blocks.len == 1 && blocks[0].type_ == 'text' && blocks[0].annotations == '' {
		return ToolOutput{
			bytes:  json.encode(blocks[0].text).bytes()
			status: .text
		}
	}
	return ToolOutput{
		bytes:  content.bytes()
		status: .json
	}
}

// search matches a case-insensitive substring against the mounted catalog.
pub fn (v &Vfs) search(query string, filter SearchFilter) []SearchHit {
	return search(&v.tree, query, filter)
}
