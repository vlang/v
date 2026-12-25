// Publishing packages from a local project: either to the VPM catalog site or
// as a versioned source archive to a VPM registry.
module main

import encoding.base64
import encoding.binary
import hash.crc32
import json2
import net.http
import net.urllib
import os
import os.cmdline
import time
import v.vmod

fn vpm_publish(query []string) {
	args := os.args[1..]
	if query.len > 1 {
		vpm_error('`v publish` takes at most one package path argument.')
		exit(1)
	}
	mut target_dir := os.getwd()
	if query.len == 1 {
		target_dir = os.abs_path(query[0])
	}
	if !os.is_dir(target_dir) {
		vpm_error('publish target `${target_dir}` is not a directory.')
		exit(1)
	}
	mod := vmod.from_file(os.join_path(target_dir, 'v.mod')) or {
		vpm_error('no readable v.mod in `${target_dir}`: ${err.msg()}')
		exit(1)
	}
	origin_url := strip_git_suffix(git_origin_url(target_dir))
	force := '--force' in args
	if origin_url == '' && !force {
		vpm_error('could not read `git remote get-url origin` in `${target_dir}`.',
			details: 'Publishing needs a GitHub origin URL; pass --force to override.'
		)
		exit(1)
	}
	if origin_url != '' && mod.repo_url != '' && !same_repo_url(origin_url, mod.repo_url)
		&& !force {
		vpm_error('v.mod repo_url (`${mod.repo_url}`) does not match git origin (`${origin_url}`).',
			details: 'Update v.mod or pass --force to publish anyway.'
		)
		exit(1)
	}
	repo_url := if origin_url != '' { origin_url } else { strip_git_suffix(mod.repo_url) }
	short_name := short_module_name(mod.name)
	if short_name == '' {
		vpm_error('v.mod has no valid module name.')
		exit(1)
	}
	mut registry := cli_option(args, '--registry')
	if registry == '' {
		registry = os.getenv_opt('VPM_REGISTRY') or { '' }
	}
	if registry != '' {
		publish_to_registry(normalize_server_url(registry), mod, short_name, repo_url, target_dir, args)
	} else {
		publish_to_catalog(publish_site_url(), mod, short_name, repo_url, args)
	}
}

fn short_module_name(name string) string {
	parts := name.split('.')
	return parts[parts.len - 1]
}

// same_repo_url compares GitHub repository URLs after dropping the transport,
// the leading github.com/, a trailing .git and trailing slashes.
fn same_repo_url(a string, b string) bool {
	return normalize_repo_url(a) == normalize_repo_url(b)
}

fn strip_git_suffix(url string) string {
	return url.trim_space().trim_right('/').trim_string_right('.git')
}

fn normalize_repo_url(url string) string {
	mut s := url.trim_space()
	for prefix in ['https://', 'http://', 'git@'] {
		if s.starts_with(prefix) {
			s = s[prefix.len..]
			break
		}
	}
	if s.starts_with('github.com/') {
		s = s['github.com/'.len..]
	}
	if s.starts_with('github.com:') {
		s = s['github.com:'.len..]
	}
	s = s.trim_right('/').trim_string_right('.git')
	return s.to_lower()
}

fn repo_owner(url string) string {
	return normalize_repo_url(url).all_before('/')
}

fn git_origin_url(dir string) string {
	res := os.exec_opt(['git', '-C', dir, 'remote', 'get-url', 'origin']) or { return '' }
	if res.exit_code != 0 {
		return ''
	}
	return res.output.trim_space()
}

fn git_exact_tag(dir string) string {
	res := os.exec_opt(['git', '-C', dir, 'describe', '--tags', '--exact-match']) or { return '' }
	if res.exit_code != 0 {
		return ''
	}
	return res.output.trim_space()
}

fn form_encode(values urllib.Values) string {
	return values.encode()
}

fn publish_to_catalog(origin string, mod vmod.Manifest, short_name string, repo_url string, args []string) {
	token := site_token(origin)
	if token == '' {
		vpm_error('not logged in to ${origin}; run `v login` first.')
		exit(1)
	}
	dry_run := '--dry-run' in args
	mut form := urllib.Values{}
	form.set('name', short_name)
	form.set('url', repo_url)
	form.set('description', mod.description)
	for slug in publish_categories(args) {
		form.set('category_${slug}', '1')
	}
	full_name := '${repo_owner(repo_url)}.${short_name}'
	exists := catalog_package_exists(origin, full_name, token)
	method := if exists { http.Method.put } else { http.Method.post }
	path := if exists {
		'${origin}/api/packages/${urllib.query_escape(full_name)}'
	} else {
		'${origin}/api/packages'
	}
	body := form_encode(form)
	if dry_run {
		println('${method.str()} ${path}')
		println(body)
		return
	}
	resp := vpm_auth_request_with_type(method, path, body, token,
		'application/x-www-form-urlencoded') or {
		vpm_error('could not publish to ${origin}: ${err.msg()}')
		exit(1)
	}
	if resp.status_code < 200 || resp.status_code >= 300 {
		vpm_error('publish failed (${resp.status_code}): ${response_error(resp)}')
		exit(1)
	}
	verb := if exists { 'Updated' } else { 'Published' }
	println('${verb} ${full_name} on ${origin}.')
}

// cli_option reads a flag in either `--flag value` or `--flag=value` form.
fn cli_option(args []string, flag string) string {
	val := cmdline.option(args, flag, '')
	if val != '' {
		return val
	}
	prefix := '${flag}='
	for arg in args {
		if arg.starts_with(prefix) {
			return arg[prefix.len..]
		}
	}
	return ''
}

fn cli_options(args []string, flag string) []string {
	mut values := cmdline.options(args, flag)
	prefix := '${flag}='
	for arg in args {
		if arg.starts_with(prefix) {
			values << arg[prefix.len..]
		}
	}
	return values
}

// publish_categories collects category slugs from --categories=a,b and
// repeatable --category=slug. An empty list means "leave categories unchanged"
// on update, matching the site API's distinction from an empty web form.
fn publish_categories(args []string) []string {
	mut slugs := []string{}
	for raw in cli_option(args, '--categories').split(',') {
		slug := raw.trim_space()
		if valid_category_slug(slug) && slug !in slugs {
			slugs << slug
		}
	}
	for slug in cli_options(args, '--category') {
		if valid_category_slug(slug) && slug !in slugs {
			slugs << slug
		}
	}
	return slugs
}

fn valid_category_slug(slug string) bool {
	if slug == '' || slug.len > 40 {
		return false
	}
	for c in slug {
		if !((c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`)
			|| (c >= `0` && c <= `9`) || c == `-` || c == `_`) {
			return false
		}
	}
	return true
}

fn catalog_package_exists(origin string, full_name string, token string) bool {
	resp := vpm_auth_request(.get,
		'${origin}/api/packages/${urllib.query_escape(full_name)}', '', token) or { return false }
	if resp.status_code != 200 {
		return false
	}
	body := resp.body.trim_space()
	return body != '' && body != '"404"' && body != 'null'
}

fn publish_to_registry(registry string, mod vmod.Manifest, short_name string, repo_url string, dir string, args []string) {
	token := registry_access_token(registry)
	if token == '' {
		vpm_error('not logged in to ${registry} or ${publish_site_url()}; run `v login` first.')
		exit(1)
	}
	mut version := cli_option(args, '--version')
	if version == '' {
		version = git_exact_tag(dir)
	}
	if version == '' {
		version = mod.version
	}
	if version == '' {
		vpm_error('a version is required for registry publishing.',
			details: 'Pass --version TAG, create a git tag, or set version in v.mod.'
		)
		exit(1)
	}
	files := collect_publish_files(dir)
	if files.len == 0 {
		vpm_error('no files to publish in `${dir}`.')
		exit(1)
	}
	archive := make_stored_zip(dir, files) or {
		vpm_error('could not build the source archive: ${err.msg()}')
		exit(1)
	}
	mut deps := map[string]string{}
	for dep in mod.dependencies {
		parts := dep.split('@')
		if parts.len > 0 {
			deps[parts[0]] = if parts.len > 1 { parts[1] } else { '*' }
		}
	}
	info := ModuleInfo{
		name:         short_name
		version:      version
		description:  mod.description
		license:      mod.license
		dependencies: deps
		checksum:     'sha256:${sha256_hex(archive)}'
		published_at: time.utc().format_rfc3339()
	}
	body := json2.encode(RegistryPublishPayload{
		info:       info
		archive:    base64.encode(archive)
		repository: repo_url
	})
	url := '${registry}/api/modules/${urllib.query_escape(short_name)}/@v/${urllib.query_escape(version)}'
	if '--dry-run' in args {
		println('POST ${url}')
		println('version: ${version}, files: ${files.len}, checksum: ${info.checksum}')
		return
	}
	resp := vpm_auth_request(.post, url, body, token) or {
		vpm_error('could not publish to ${registry}: ${err.msg()}')
		exit(1)
	}
	if resp.status_code < 200 || resp.status_code >= 300 {
		vpm_error('registry publish failed (${resp.status_code}): ${response_error(resp)}')
		exit(1)
	}
	println('Published ${short_name}@${version} to ${registry}.')
}

const publish_excluded_dirs = ['.git', '.vpm-binaries', '.cache', 'vlib', 'node_modules']

fn collect_publish_files(dir string) []string {
	mut files := []string{}
	mut stack := ['']
	for stack.len > 0 {
		rel := stack.pop()
		full := if rel == '' { dir } else { os.join_path(dir, rel) }
		entries := os.ls(full) or { continue }
		for entry in entries {
			child_rel := if rel == '' { entry } else { os.join_path(rel, entry) }
			child_full := os.join_path(dir, child_rel)
			if os.is_dir(child_full) {
				if entry in publish_excluded_dirs {
					continue
				}
				stack << child_rel
			} else if os.is_file(child_full) {
				files << child_rel.replace(os.path_separator, '/')
			}
		}
	}
	files.sort()
	return files
}

// make_stored_zip writes a minimal ZIP archive with method 0 (stored). VPM
// archives need integrity and portability, not compression, and avoiding an
// external `zip` binary keeps publishing working on plain Windows installs.
fn make_stored_zip(dir string, files []string) ![]u8 {
	mut out := []u8{}
	mut central := []u8{}
	for rel in files {
		content := os.read_file(os.join_path(dir, rel))!
		name_bytes := rel.bytes()
		content_bytes := content.bytes()
		crc := crc32.sum(content_bytes)
		offset := out.len
		mut local := []u8{}
		local << binary.little_endian_get_u32(0x04034b50)
		local << binary.little_endian_get_u16(20)
		local << binary.little_endian_get_u16(0)
		local << binary.little_endian_get_u16(0)
		local << binary.little_endian_get_u16(0)
		local << binary.little_endian_get_u16(0)
		local << binary.little_endian_get_u32(crc)
		local << binary.little_endian_get_u32(u32(content_bytes.len))
		local << binary.little_endian_get_u32(u32(content_bytes.len))
		local << binary.little_endian_get_u16(u16(name_bytes.len))
		local << binary.little_endian_get_u16(0)
		out << local
		out << name_bytes
		out << content_bytes
		mut entry := []u8{}
		entry << binary.little_endian_get_u32(0x02014b50)
		entry << binary.little_endian_get_u16(20)
		entry << binary.little_endian_get_u16(20)
		entry << binary.little_endian_get_u16(0)
		entry << binary.little_endian_get_u16(0)
		entry << binary.little_endian_get_u16(0)
		entry << binary.little_endian_get_u16(0)
		entry << binary.little_endian_get_u32(crc)
		entry << binary.little_endian_get_u32(u32(content_bytes.len))
		entry << binary.little_endian_get_u32(u32(content_bytes.len))
		entry << binary.little_endian_get_u16(u16(name_bytes.len))
		entry << binary.little_endian_get_u16(0)
		entry << binary.little_endian_get_u16(0)
		entry << binary.little_endian_get_u16(0)
		entry << binary.little_endian_get_u16(0)
		entry << binary.little_endian_get_u32(0)
		entry << binary.little_endian_get_u32(u32(offset))
		central << entry
		central << name_bytes
	}
	cd_offset := out.len
	out << central
	mut eocd := []u8{}
	eocd << binary.little_endian_get_u32(0x06054b50)
	eocd << binary.little_endian_get_u16(0)
	eocd << binary.little_endian_get_u16(0)
	eocd << binary.little_endian_get_u16(u16(files.len))
	eocd << binary.little_endian_get_u16(u16(files.len))
	eocd << binary.little_endian_get_u32(u32(central.len))
	eocd << binary.little_endian_get_u32(u32(cd_offset))
	eocd << binary.little_endian_get_u16(0)
	out << eocd
	return out
}
