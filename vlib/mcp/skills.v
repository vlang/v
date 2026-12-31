module mcp

import crypto.sha256
import encoding.base64
import json2 as json
import os
import yaml

// skills_extension is the identifier of the MCP Skills extension.
pub const skills_extension = 'io.modelcontextprotocol/skills'

// max_skill_resources is the number of files a skill's `resources` may list.
pub const max_skill_resources = 512

// max_skill_bytes is the total size of the files a skill's `resources` may
// list (16 MiB).
pub const max_skill_bytes = 16 * 1024 * 1024

// directory_mime_type marks a resource as a directory resource.
pub const directory_mime_type = 'inode/directory'

// SkillResource is one file belonging to a skill, with the digest and size of
// its content.
pub struct SkillResource {
pub:
	uri    string
	digest string
	size   int
}

// Skill is the entry the Skills extension returns for one skill. `frontmatter`
// and `resources` carry the raw JSON of the SKILL.md frontmatter object and of
// the file manifest: an array of SkillResource, or the string "dynamic".
pub struct Skill {
pub:
	uri         string
	frontmatter string @[raw]
	resources   string @[raw]
	meta        string @[json: '_meta'; omitempty; raw]
}

// resources_array decodes `resources` when it is the file array form.
pub fn (skill Skill) resources_array() ?[]SkillResource {
	trimmed := skill.resources.trim_space()
	if trimmed.len == 0 || trimmed[0] != `[` {
		return none
	}
	return json.decode_standard[[]SkillResource](trimmed) or { return none }
}

// is_dynamic reports whether the skill declares `"resources": "dynamic"`.
pub fn (skill Skill) is_dynamic() bool {
	return skill.resources.trim_space() == '"dynamic"'
}

// ListSkillsResult is the result of `skills/list`. The `ttlMs`, `cacheScope`
// and `resultType` fields only exist on the 2026-07-28 wire.
pub struct ListSkillsResult {
pub:
	skills      []Skill
	next_cursor string              @[json: nextCursor; omitempty]
	ttl_ms      int                 @[json: ttlMs]
	cache_scope string              @[json: cacheScope]
	result_type string = 'complete' @[json: resultType]
}

// GetSkillResult is the result of `skills/get`.
pub struct GetSkillResult {
pub:
	skill       Skill
	ttl_ms      int                 @[json: ttlMs]
	cache_scope string              @[json: cacheScope]
	result_type string = 'complete' @[json: resultType]
}

// ReadResourceDirectoryResult is the result of `resources/directory/read`.
pub struct ReadResourceDirectoryResult {
pub:
	resources   []Resource
	next_cursor string              @[json: nextCursor; omitempty]
	ttl_ms      int                 @[json: ttlMs]
	cache_scope string              @[json: cacheScope]
	result_type string = 'complete' @[json: resultType]
}

// ListSkillsParams is the payload of a `skills/list` request.
struct ListSkillsParams {
	cursor string
}

// GetSkillParams is the payload of a `skills/get` request.
struct GetSkillParams {
	uri string
}

// ReadResourceDirectoryParams is the payload of a `resources/directory/read`
// request.
struct ReadResourceDirectoryParams {
	uri    string
	cursor string
}

// SkillHandler serves one file of a registered skill. `uri` is the resource
// URI of the requested file.
pub type SkillHandler = fn (ctx Context, uri string) !ReadResourceResult

// RegisteredSkill is the server state kept for one registered skill.
struct RegisteredSkill {
mut:
	skill   Skill
	handler SkillHandler = unsafe { nil }
	// files maps every known file resource URI to its metadata.
	files map[string]Resource
	// paths maps a file resource URI to the file on disk. It is only filled
	// by `add_skill_dir`, whose files are served straight from disk.
	paths map[string]string
	// digests maps a file resource URI to its `sha256:` digest, when known.
	// Nested skills share files with their parents, and only equal digests
	// may share one URI.
	digests map[string]string
	// dirs lists directories below the skill root, relative to it and with
	// `/` separators, so empty directories stay addressable.
	dirs []string
	// dir and prefix record where a disk-backed skill was read from, so it
	// can be re-read when its files change.
	dir    string
	prefix string
}

// extension returns the capability JSON a server declared for the extension
// `name` during the handshake or 2026-07-28 discovery, or none when the server
// did not declare it.
pub fn (c &Client) extension(name string) ?string {
	trimmed := name.trim_space()
	if trimmed == '' {
		return none
	}
	capabilities := c.init_result.capabilities.trim_space()
	if capabilities.len == 0 {
		return none
	}
	envelope := json.decode_standard[ExtensionCapabilities](capabilities) or { return none }
	value := envelope.extensions[trimmed] or { return none }
	return json.encode(value)
}

// ExtensionCapabilities is the part of a capabilities object that declares
// MCP extensions.
struct ExtensionCapabilities {
	extensions map[string]json.Any
}

// list_skills calls `skills/list`.
pub fn (mut c Client) list_skills() !ListSkillsResult {
	return c.request[EmptyObject, ListSkillsResult]('skills/list', empty_object)
}

// get_skill calls `skills/get` for the SKILL.md URI `uri`.
pub fn (mut c Client) get_skill(uri string) !GetSkillResult {
	return c.request[GetSkillParams, GetSkillResult]('skills/get', GetSkillParams{
		uri: uri
	})
}

// read_resource_directory calls `resources/directory/read` for the directory
// resource `uri`.
pub fn (mut c Client) read_resource_directory(uri string) !ReadResourceDirectoryResult {
	return c.request[ReadResourceDirectoryParams, ReadResourceDirectoryResult]('resources/directory/read',
		ReadResourceDirectoryParams{
			uri: uri
		})
}

// add_skill registers a skill entry and the handler that serves its files.
pub fn (mut s Server) add_skill(skill Skill, handler SkillHandler) ! {
	if isnil(handler) {
		return error('mcp.Server.add_skill: nil handler')
	}
	normalized := normalize_skill(skill)!
	mut entry := RegisteredSkill{
		skill:   normalized
		handler: handler
		files:   map[string]Resource{}
		paths:   map[string]string{}
		digests: map[string]string{}
	}
	if resources := normalized.resources_array() {
		validate_skill_resources(resources)!
		for resource in resources {
			entry.files[resource.uri] = Resource{
				uri:       resource.uri
				name:      resource_display_name(resource.uri)
				mime_type: mime_type_for_uri(resource.uri)
				size:      resource.size
			}
			entry.digests[resource.uri] = resource.digest
		}
	}
	s.register_skill_entry(entry)!
}

// add_skill_dir registers every file of the skill directory `dir` under
// `skill://<prefix>/<name>/...`, where `name` is the `name` field of the
// directory's SKILL.md frontmatter. Each file is digested with SHA-256 and
// served from disk; the per-skill limits of the extension are enforced.
pub fn (mut s Server) add_skill_dir(prefix string, dir string) ! {
	if !os.is_dir(dir) {
		return error('mcp.Server.add_skill_dir: `${dir}` is not a directory')
	}
	root := trim_trailing_separators(os.real_path(dir))
	skill_md_path := os.join_path(root, 'SKILL.md')
	if !os.is_file(skill_md_path) {
		return error('mcp.Server.add_skill_dir: `${dir}` has no SKILL.md')
	}
	skill_md := os.read_file(skill_md_path)!
	frontmatter_text := extract_yaml_frontmatter(skill_md) or {
		return error('mcp.Server.add_skill_dir: SKILL.md has no YAML frontmatter')
	}
	frontmatter := yaml_frontmatter_json(frontmatter_text)!
	fields := json.decode_standard[FrontmatterFields](frontmatter) or {
		return error('mcp.Server.add_skill_dir: SKILL.md frontmatter is not an object')
	}
	name := fields.name.trim_space()
	if !is_valid_skill_name(name) {
		return error('mcp.Server.add_skill_dir: invalid skill name `${name}`')
	}
	skill_path := skill_path_for(prefix, name)
	skill_uri := 'skill://${skill_path}/SKILL.md'
	walk := collect_skill_entries(root)!
	mut entry := RegisteredSkill{
		handler: unsafe { nil }
		files:   map[string]Resource{}
		paths:   map[string]string{}
		digests: map[string]string{}
		dirs:    walk.dirs
		dir:     root
		prefix:  prefix
	}
	mut resources := []SkillResource{}
	for path in walk.files {
		data := os.read_file(path)!
		relative := relative_skill_path(root, path)
		uri := 'skill://${skill_path}/${relative}'
		digest := 'sha256:${sha256.hexhash(data)}'
		resources << SkillResource{
			uri:    uri
			digest: digest
			size:   data.len
		}
		entry.files[uri] = Resource{
			uri:         uri
			name:        if relative == 'SKILL.md' { name } else { resource_display_name(uri) }
			description: if relative == 'SKILL.md' { fields.description } else { '' }
			mime_type:   mime_type_for_uri(uri)
			size:        data.len
		}
		entry.paths[uri] = path
		entry.digests[uri] = digest
	}
	validate_skill_resources(resources)!
	entry.skill = Skill{
		uri:         skill_uri
		frontmatter: frontmatter
		resources:   json.encode(resources)
	}
	s.register_skill_entry(entry)!
}

// register_skill_entry adds a prepared skill to the server catalogs.
fn (mut s Server) register_skill_entry(entry RegisteredSkill) ! {
	if entry.skill.uri in s.skills {
		return error('mcp.Server.add_skill: duplicate skill `${entry.skill.uri}`')
	}
	mut file_uris := entry.files.keys()
	file_uris.sort()
	for uri in file_uris {
		if uri in s.resources {
			existing := s.skill_file_digests[uri] or { '' }
			incoming := entry.digests[uri] or { '' }
			// A nested skill lists its parent's files too. Sharing the URI is
			// only safe when both manifests describe the same bytes.
			if existing != '' && existing == incoming {
				continue
			}
			return error('mcp.Server.add_skill: resource `${uri}` is already registered')
		}
	}
	s.skills[entry.skill.uri] = entry
	s.skill_uris << entry.skill.uri
	// Every skill file is also an ordinary resource, so resources/list and
	// resources/read see it. A handler-less entry (add_skill_dir) is served
	// from disk by read_skill_resource.
	for uri in file_uris {
		if uri !in s.resources {
			s.resources[uri] = RegisteredResource{
				resource: entry.files[uri]
				handler:  entry.handler
			}
			s.resource_uris << uri
		} else if isnil(s.resources[uri].handler) && !isnil(entry.handler) {
			// A file shared with a handler-backed skill must stay readable
			// through the handler.
			shared := s.resources[uri]
			s.resources[uri] = RegisteredResource{
				resource: shared.resource
				handler:  entry.handler
			}
		}
		s.skill_file_digests[uri] = entry.digests[uri] or { '' }
	}
	s.register_skill_dirs(entry)
}

// register_skill_dirs records the skill root, every directory between it and a
// file resource, and the directories the walk saw (empty ones included), so
// `resources/directory/read` can address them.
fn (mut s Server) register_skill_dirs(entry RegisteredSkill) {
	root := skill_root_uri(entry.skill.uri)
	s.skill_dirs[root] = true
	mut file_uris := entry.files.keys()
	file_uris.sort()
	for uri in file_uris {
		mut current := uri_parent(uri)
		for current != '' && (current == root || current.starts_with(root + '/')) {
			s.skill_dirs[current] = true
			if current == root {
				break
			}
			current = uri_parent(current)
		}
	}
	for relative in entry.dirs {
		mut current := '${root}/${relative}'
		for current != '' && current.starts_with(root) {
			s.skill_dirs[current] = true
			if current == root {
				break
			}
			current = uri_parent(current)
		}
	}
}

// skill_files_changed reports whether a disk-backed skill no longer matches
// its stored manifest, judged by the cheap size check.
fn (s &Server) skill_files_changed(skill_uri string) bool {
	entry := s.skills[skill_uri] or { return false }
	if entry.dir == '' {
		return false
	}
	for uri, path in entry.paths {
		stored := entry.files[uri].size or { 0 }
		if !os.is_file(path) || i64(os.file_size(path)) != stored {
			return true
		}
	}
	return false
}

// refresh_skill_dir re-reads a disk-backed skill after its files changed. The
// manifest, the resource metadata and the directory set are rebuilt from the
// directory; resources that no longer exist are unregistered.
fn (mut s Server) refresh_skill_dir(skill_uri string) ! {
	entry := s.skills[skill_uri] or { return }
	if entry.dir == '' {
		return
	}
	root := skill_root_uri(skill_uri)
	walk := collect_skill_entries(entry.dir)!
	mut updated := RegisteredSkill{
		skill:   entry.skill
		handler: entry.handler
		files:   map[string]Resource{}
		paths:   map[string]string{}
		digests: map[string]string{}
		dirs:    walk.dirs
		dir:     entry.dir
		prefix:  entry.prefix
	}
	mut resources := []SkillResource{}
	for path in walk.files {
		data := os.read_file(path)!
		relative := relative_skill_path(entry.dir, path)
		uri := '${root}/${relative}'
		digest := 'sha256:${sha256.hexhash(data)}'
		resources << SkillResource{
			uri:    uri
			digest: digest
			size:   data.len
		}
		updated.files[uri] = Resource{
			uri:       uri
			name:      if relative == 'SKILL.md' {
				resource_display_name(root)
			} else {
				resource_display_name(uri)
			}
			mime_type: mime_type_for_uri(uri)
			size:      data.len
		}
		updated.paths[uri] = path
		updated.digests[uri] = digest
	}
	// SKILL.md owns the skill's frontmatter and description.
	if skill_uri in updated.paths {
		manifest := os.read_file(updated.paths[skill_uri]) or { '' }
		if frontmatter_text := extract_yaml_frontmatter(manifest) {
			frontmatter := yaml_frontmatter_json(frontmatter_text) or { entry.skill.frontmatter }
			updated.skill = Skill{
				uri:         entry.skill.uri
				frontmatter: frontmatter
				resources:   entry.skill.resources
				meta:        entry.skill.meta
			}
			fields := json.decode_standard[FrontmatterFields](frontmatter) or {
				FrontmatterFields{}
			}
			manifest_resource := updated.files[skill_uri]
			updated.files[skill_uri] = Resource{
				uri:         manifest_resource.uri
				name:        if fields.name != '' { fields.name } else { manifest_resource.name }
				description: fields.description
				mime_type:   manifest_resource.mime_type
				size:        manifest_resource.size
			}
		}
	}
	mut old_uris := entry.files.keys()
	old_uris.sort()
	for uri in old_uris {
		if uri in updated.files {
			continue
		}
		mut shared := false
		for other_uri, other in s.skills {
			if other_uri != skill_uri && uri in other.files {
				shared = true
				break
			}
		}
		if !shared {
			s.resources.delete(uri)
			s.resource_uris = s.resource_uris.filter(it != uri)
			s.skill_file_digests.delete(uri)
		}
	}
	mut present := map[string]bool{}
	for uri in s.resource_uris {
		present[uri] = true
	}
	mut new_uris := updated.files.keys()
	new_uris.sort()
	for uri in new_uris {
		s.resources[uri] = RegisteredResource{
			resource: updated.files[uri]
			handler:  updated.handler
		}
		if uri !in present {
			s.resource_uris << uri
			present[uri] = true
		}
		s.skill_file_digests[uri] = updated.digests[uri] or { '' }
	}
	updated.skill = Skill{
		uri:         skill_uri
		frontmatter: updated.skill.frontmatter
		resources:   json.encode(resources)
		meta:        updated.skill.meta
	}
	s.skills[skill_uri] = updated
	// Rebuild from all skills so removed directories disappear without losing
	// directories still owned by another registered skill.
	s.skill_dirs.clear()
	for _, registered in s.skills {
		s.register_skill_dirs(registered)
	}
}

// skill_uri_for_resource returns the SKILL.md URI of the skill that owns the
// file resource `uri`, if any.
fn (s &Server) skill_uri_for_resource(uri string) ?string {
	for skill_uri in s.skill_uris {
		root := skill_root_uri(skill_uri)
		if uri == skill_uri || uri.starts_with(root + '/') {
			return skill_uri
		}
	}
	return none
}

// handle_skills_list serves `skills/list`, paginated like the base list
// methods.
fn (mut s Server) handle_skills_list(req Request) !HandledRequest {
	params := decode_optional_params[ListSkillsParams](req.params) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	start, end, next_cursor := paginate_bounds(s.skill_uris.len, params.cursor)!
	mut skills := []Skill{cap: end - start}
	for uri in s.skill_uris[start..end] {
		skills << s.skills[uri].skill
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_skills_list_result(ListSkillsResult{
			skills:      skills
			next_cursor: next_cursor
		}))
	}
}

// handle_skills_get serves `skills/get` for one SKILL.md URI.
fn (mut s Server) handle_skills_get(req Request) !HandledRequest {
	params := req.decode_params[GetSkillParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	if params.uri !in s.skills {
		return ProtocolError{
			response_error: ResponseError{
				code:    invalid_params.code
				message: 'No skill is served at ${params.uri}'
			}
			request_id:     req.id
		}
	}
	if s.skill_files_changed(params.uri) {
		s.refresh_skill_dir(params.uri) or {}
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_get_skill_result(GetSkillResult{
			skill: s.skills[params.uri].skill
		}))
	}
}

// handle_directory_read serves `resources/directory/read` for a directory
// resource of a registered skill.
fn (mut s Server) handle_directory_read(req Request) !HandledRequest {
	params := req.decode_params[ReadResourceDirectoryParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	if params.uri !in s.skill_dirs {
		return ProtocolError{
			response_error: ResponseError{
				code:    invalid_params.code
				message: '${params.uri} is not a directory resource'
			}
			request_id:     req.id
		}
	}
	children := s.directory_children(params.uri)
	start, end, next_cursor := paginate_bounds(children.len, params.cursor)!
	return HandledRequest{
		response: response_with_json(req.id, encode_directory_result(ReadResourceDirectoryResult{
			resources:   children[start..end]
			next_cursor: next_cursor
		}))
	}
}

// directory_children returns the direct children of the directory resource
// `uri`: files keep their resource metadata, subdirectories are listed as
// directory resources. The result is sorted by URI.
fn (s &Server) directory_children(uri string) []Resource {
	prefix := uri + '/'
	mut children := map[string]Resource{}
	for skill_uri in s.skill_uris {
		entry := s.skills[skill_uri]
		mut file_uris := entry.files.keys()
		file_uris.sort()
		for file_uri in file_uris {
			if !file_uri.starts_with(prefix) {
				continue
			}
			rest := file_uri[prefix.len..]
			if slash := rest.index('/') {
				segment := rest[..slash]
				child_uri := prefix + segment
				if child_uri !in children {
					children[child_uri] = Resource{
						uri:       child_uri
						name:      segment
						mime_type: directory_mime_type
					}
				}
			} else {
				children[file_uri] = entry.files[file_uri]
			}
		}
	}
	mut dirs := s.skill_dirs.keys()
	dirs.sort()
	for dir_uri in dirs {
		if !dir_uri.starts_with(prefix) {
			continue
		}
		rest := dir_uri[prefix.len..]
		if rest == '' || rest.contains('/') {
			continue
		}
		if dir_uri !in children {
			children[dir_uri] = Resource{
				uri:       dir_uri
				name:      rest
				mime_type: directory_mime_type
			}
		}
	}
	mut result := children.values()
	result.sort(a.uri < b.uri)
	return result
}

// read_skill_resource serves `resources/read` for a file of a registered
// skill, through the skill handler or, for `add_skill_dir` skills, from disk.
fn (mut s Server) read_skill_resource(req Request, ctx Context, skill_uri string, uri string) !HandledRequest {
	entry := s.skills[skill_uri]
	if !isnil(entry.handler) {
		result := entry.handler(ctx, uri) or {
			if err is ProtocolError {
				return err
			}
			if err is ResponseError {
				return err
			}
			return ProtocolError{
				response_error: ResponseError{
					code:    internal_error.code
					message: err.msg()
				}
				request_id:     req.id
			}
		}
		return HandledRequest{
			response: response_with_json(req.id, encode_value(result))
		}
	}
	if uri !in entry.paths {
		return ProtocolError{
			response_error: resource_not_found_error(uri, ctx.protocol_version)
			request_id:     req.id
		}
	}
	path := entry.paths[uri]
	data := os.read_file(path) or {
		return ProtocolError{
			response_error: ResponseError{
				code:    internal_error.code
				message: err.msg()
			}
			request_id:     req.id
		}
	}
	mut mime_type := entry.files[uri].mime_type
	mut served := data
	if digest := entry.digests[uri] {
		if digest != 'sha256:${sha256.hexhash(data)}' {
			// The file changed on disk: rebuild the manifest, then serve the
			// current bytes of the same URI. Never fall back to bytes whose
			// digest is known to be stale.
			s.refresh_skill_dir(skill_uri) or {
				return ProtocolError{
					response_error: ResponseError{
						code:    internal_error.code
						message: err.msg()
					}
					request_id:     req.id
				}
			}
			fresh := s.skills[skill_uri]
			fresh_path := fresh.paths[uri] or {
				return ProtocolError{
					response_error: resource_not_found_error(uri, ctx.protocol_version)
					request_id:     req.id
				}
			}
			served = os.read_file(fresh_path) or {
				return ProtocolError{
					response_error: ResponseError{
						code:    internal_error.code
						message: err.msg()
					}
					request_id:     req.id
				}
			}
			mime_type = fresh.files[uri].mime_type
		}
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_value(ReadResourceResult{
			contents: [resource_contents_from_bytes(uri, mime_type, served)]
		}))
	}
}

// resource_contents_from_bytes wraps file bytes as text for textual MIME types
// and as base64 for everything else.
fn resource_contents_from_bytes(uri string, mime_type string, data string) ResourceContents {
	if is_text_mime_type(mime_type) {
		return ResourceContents{
			uri:       uri
			mime_type: mime_type
			text:      data
		}
	}
	return ResourceContents{
		uri:       uri
		mime_type: mime_type
		blob:      base64.encode_str(data)
	}
}

// is_text_mime_type reports whether a MIME type carries UTF-8 text.
fn is_text_mime_type(mime_type string) bool {
	trimmed := mime_type.to_lower().trim_space()
	if trimmed.starts_with('text/') {
		return true
	}
	return trimmed in ['application/json', 'application/xml', 'application/yaml', 'application/x-yaml',
		'image/svg+xml']
}

// encode_skills_list_result renders a `skills/list` result payload.
fn encode_skills_list_result(result ListSkillsResult) string {
	mut fields := ['"skills":[${result.skills.map(encode_skill_entry).join(',')}]']
	if result.next_cursor != '' {
		fields << '"nextCursor":${json.encode(result.next_cursor)}'
	}
	return '{${fields.join(',')}}'
}

// encode_get_skill_result renders a `skills/get` result payload.
fn encode_get_skill_result(result GetSkillResult) string {
	return '{"skill":${encode_skill_entry(result.skill)}}'
}

// encode_skill_entry renders one Skill entry.
fn encode_skill_entry(skill Skill) string {
	frontmatter := if skill.frontmatter.trim_space() == '' {
		'{}'
	} else {
		skill.frontmatter.trim_space()
	}
	mut fields := [
		'"uri":${json.encode(skill.uri)}',
		'"frontmatter":${frontmatter}',
		'"resources":${skill.resources.trim_space()}',
	]
	if skill.meta.trim_space() != '' {
		fields << '"_meta":${skill.meta.trim_space()}'
	}
	return '{${fields.join(',')}}'
}

// encode_directory_result renders a `resources/directory/read` result payload.
fn encode_directory_result(result ReadResourceDirectoryResult) string {
	mut fields := ['"resources":[${result.resources.map(encode_resource_meta).join(',')}]']
	if result.next_cursor != '' {
		fields << '"nextCursor":${json.encode(result.next_cursor)}'
	}
	return '{${fields.join(',')}}'
}

// encode_resource_meta renders the metadata of one resource without the
// protocol-only fields of a full Resource value.
fn encode_resource_meta(resource Resource) string {
	mut fields := ['"uri":${json.encode(resource.uri)}', '"name":${json.encode(resource.name)}']
	if resource.title != '' {
		fields << '"title":${json.encode(resource.title)}'
	}
	if resource.description != '' {
		fields << '"description":${json.encode(resource.description)}'
	}
	if resource.mime_type != '' {
		fields << '"mimeType":${json.encode(resource.mime_type)}'
	}
	if size := resource.size {
		fields << '"size":${size}'
	}
	if resource.meta.trim_space() != '' {
		fields << '"_meta":${resource.meta.trim_space()}'
	}
	return '{${fields.join(',')}}'
}

// normalize_skill validates and normalizes a caller-provided Skill entry.
fn normalize_skill(skill Skill) !Skill {
	uri := skill.uri.trim_space()
	if uri == '' {
		return error('mcp.Server.add_skill: empty skill uri')
	}
	frontmatter := skill.frontmatter.trim_space()
	if frontmatter != '' && frontmatter[0] != `{` {
		return error('mcp.Server.add_skill: frontmatter must be a JSON object')
	}
	resources := skill.resources.trim_space()
	if resources == '' {
		return error('mcp.Server.add_skill: resources must be a file array or "dynamic"')
	}
	if resources[0] != `[` && resources != '"dynamic"' {
		return error('mcp.Server.add_skill: resources must be a file array or "dynamic"')
	}
	meta := skill.meta.trim_space()
	if meta != '' && meta[0] != `{` {
		return error('mcp.Server.add_skill: _meta must be a JSON object')
	}
	return Skill{
		uri:         uri
		frontmatter: if frontmatter == '' { '{}' } else { frontmatter }
		resources:   resources
		meta:        meta
	}
}

// validate_skill_resources enforces the extension's per-skill limits.
fn validate_skill_resources(resources []SkillResource) ! {
	if resources.len > max_skill_resources {
		return error('mcp.Server.add_skill: ${resources.len} resources exceed the limit of ${max_skill_resources}')
	}
	mut total := i64(0)
	for resource in resources {
		if resource.size < 0 {
			return error('mcp.Server.add_skill: negative size for `${resource.uri}`')
		}
		total += resource.size
	}
	if total > max_skill_bytes {
		return error('mcp.Server.add_skill: ${total} bytes exceed the limit of ${max_skill_bytes}')
	}
}

// FrontmatterFields is the subset of SKILL.md frontmatter the server itself
// reads. The full frontmatter object is served verbatim.
struct FrontmatterFields {
	name        string
	description string
}

// extract_yaml_frontmatter returns the text between the leading `---` lines of
// a SKILL.md file.
fn extract_yaml_frontmatter(content string) ?string {
	normalized := content.replace('\r\n', '\n').replace('\r', '\n')
	lines := normalized.split('\n')
	if lines.len < 2 || lines[0].trim_space() != '---' {
		return none
	}
	for i in 1 .. lines.len {
		if lines[i].trim_space() == '---' {
			return lines[1..i].join('\n')
		}
	}
	return none
}

// yaml_frontmatter_json parses YAML frontmatter and renders it as a JSON
// object.
fn yaml_frontmatter_json(text string) !string {
	doc := yaml.parse_text(text)!
	rendered := doc.to_json().trim_space()
	if rendered.len == 0 || rendered[0] != `{` {
		return error('mcp.Server.add_skill_dir: SKILL.md frontmatter must be a YAML mapping')
	}
	return rendered
}

// SkillWalk is one skill directory's tree: every regular file and every
// directory below the root, sorted, with symlinks skipped.
struct SkillWalk {
	files []string
	dirs  []string
}

// collect_skill_entries walks `root`. Directories are relative to it with `/`
// separators, so empty directories stay addressable.
fn collect_skill_entries(root string) !SkillWalk {
	mut files := []string{}
	mut dirs := []string{}
	mut pending := [root]
	for pending.len > 0 {
		current := pending.pop()
		for name in os.ls(current)! {
			full := os.join_path(current, name)
			if os.is_link(full) {
				continue
			}
			if os.is_dir(full) {
				pending << full
				dirs << relative_skill_path(root, full)
				continue
			}
			if os.is_file(full) {
				files << full
			}
		}
	}
	files.sort()
	dirs.sort()
	return SkillWalk{
		files: files
		dirs:  dirs
	}
}

// relative_skill_path renders `path` relative to `root` with `/` separators.
fn relative_skill_path(root string, path string) string {
	normalized_root := trim_trailing_separators(root)
	mut relative := path
	if relative.starts_with(normalized_root) {
		relative = relative[normalized_root.len..]
	}
	return relative.trim_left('/\\').replace('\\', '/')
}

// trim_trailing_separators drops trailing `/` and `\` from a path.
fn trim_trailing_separators(path string) string {
	mut end := path.len
	for end > 0 && (path[end - 1] == `/` || path[end - 1] == `\\`) {
		end--
	}
	return path[..end]
}

// skill_path_for joins the optional organizational prefix with the skill name.
fn skill_path_for(prefix string, name string) string {
	trimmed := prefix.trim('/\\').replace('\\', '/').trim_space()
	return if trimmed == '' { name } else { '${trimmed}/${name}' }
}

// skill_root_uri returns the directory URI of a skill from its SKILL.md URI.
fn skill_root_uri(skill_uri string) string {
	if skill_uri.ends_with('/SKILL.md') {
		return skill_uri[..skill_uri.len - '/SKILL.md'.len]
	}
	return skill_uri
}

// uri_parent returns the parent of a hierarchical URI, or '' at the scheme
// root.
fn uri_parent(uri string) string {
	index := uri.last_index('/') or { return '' }
	scheme_end := uri.index('://') or { return '' }
	if index <= scheme_end + 2 {
		return ''
	}
	return uri[..index]
}

// resource_display_name returns the last path segment of a resource URI.
fn resource_display_name(uri string) string {
	trimmed := uri.trim_right('/')
	index := trimmed.last_index('/') or { return trimmed }
	return trimmed[index + 1..]
}

// mime_type_for_uri guesses a MIME type from a resource URI's file extension.
fn mime_type_for_uri(uri string) string {
	return match os.file_ext(uri).to_lower() {
		'.md', '.markdown' { 'text/markdown' }
		'.txt' { 'text/plain' }
		'.json' { 'application/json' }
		'.yaml', '.yml' { 'application/yaml' }
		'.html', '.htm' { 'text/html' }
		'.css' { 'text/css' }
		'.js', '.mjs' { 'text/javascript' }
		'.xml' { 'application/xml' }
		'.csv' { 'text/csv' }
		'.py' { 'text/x-python' }
		'.sh' { 'text/x-shellscript' }
		'.pdf' { 'application/pdf' }
		'.png' { 'image/png' }
		'.jpg', '.jpeg' { 'image/jpeg' }
		'.gif' { 'image/gif' }
		'.svg' { 'image/svg+xml' }
		else { 'application/octet-stream' }
	}
}

// is_valid_skill_name checks the Agent Skills naming rules the URI path relies
// on: lowercase letters, digits and hyphens, not at the edges.
fn is_valid_skill_name(name string) bool {
	if name.len == 0 || name.len > 64 {
		return false
	}
	if name.starts_with('-') || name.ends_with('-') {
		return false
	}
	for ch in name {
		if !is_skill_name_char(ch) {
			return false
		}
	}
	return true
}

// is_skill_name_char reports whether `ch` may appear inside a skill name.
fn is_skill_name_char(ch u8) bool {
	if ch == `-` {
		return true
	}
	if ch >= `a` && ch <= `z` {
		return true
	}
	return ch >= `0` && ch <= `9`
}
