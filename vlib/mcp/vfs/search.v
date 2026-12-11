module vfs

// SearchFilter selects which namespaces a search covers. Flags combine; with
// none set every namespace is searched, like `search --tools --resources
// --skills` in mcpfs.
pub struct SearchFilter {
pub:
	tools     bool
	resources bool
	skills    bool
}

// all reports whether the filter covers every namespace.
pub fn (f SearchFilter) all() bool {
	return !f.tools && !f.resources && !f.skills
}

// SearchHit is one matching file, relative to the tree root.
pub struct SearchHit {
pub:
	path        string
	kind        EntryKind
	name        string
	description string
}

// search matches a case-insensitive literal substring against advertised
// names and descriptions. Only the merged namespaces are searched; a skill
// resolves to its SKILL.md. Hits are sorted by path.
pub fn search(tree &Tree, query string, filter SearchFilter) []SearchHit {
	needle := query.to_lower()
	mut hits := []SearchHit{}
	for file in tree.merged_files() {
		namespace := file.path.split('/')[0]
		if !filter.includes(namespace) {
			continue
		}
		if namespace == 'skills' && !file.path.ends_with('/SKILL.md') {
			continue
		}
		entry := tree.nodes[int(file.ino) - 1].entry
		name := attr_value(entry.attrs, attr_name)
		description := attr_value(entry.attrs, attr_description)
		mut haystack := name + ' ' + description
		if namespace == 'skills' {
			haystack += ' ' + attr_value(entry.attrs, attr_frontmatter)
		}
		if haystack.to_lower().contains(needle) {
			hits << SearchHit{
				path:        file.path
				kind:        entry.kind
				name:        name
				description: description
			}
		}
	}
	hits.sort_with_compare(fn (a &SearchHit, b &SearchHit) int {
		if a.path < b.path {
			return -1
		}
		if a.path > b.path {
			return 1
		}
		return 0
	})
	return hits
}

fn (filter SearchFilter) includes(namespace string) bool {
	if filter.all() {
		return namespace in ['tools', 'resources', 'skills']
	}
	match namespace {
		'tools' { return filter.tools }
		'resources' { return filter.resources }
		'skills' { return filter.skills }
		else { return false }
	}
}

fn attr_value(attrs map[string]string, key string) string {
	if key in attrs {
		return attrs[key]
	}
	return ''
}
