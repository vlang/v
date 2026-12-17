module vfs

// Extended attribute keys exposed on generated filesystem entries. They mirror
// the `user.mcp.*` attributes of OpenAI's mcpfs so a later connection layer can
// attach the same metadata without renaming anything.
pub const attr_uri = 'user.mcp.uri'
pub const attr_mime_type = 'user.mcp.mime_type'
pub const attr_name = 'user.mcp.name'
pub const attr_description = 'user.mcp.description'
pub const attr_frontmatter = 'user.mcp.frontmatter'
pub const attr_digest = 'user.mcp.digest'
pub const attr_input_schema = 'user.mcp.input_schema'

// Catalog is one MCP server's advertised namespace, before it is projected
// onto filesystem paths. The connection layer fills it; nothing here performs
// network or filesystem I/O.
pub struct Catalog {
pub:
	server    string
	resources []ResourceDesc
	tools     []ToolDesc
	skills    []SkillDesc
}

// ResourceDesc is one advertised MCP resource.
pub struct ResourceDesc {
pub:
	uri         string
	name        string
	description string
	mime_type   string
	size        i64
}

// ToolDesc is one advertised MCP tool.
pub struct ToolDesc {
pub:
	name         string
	description  string
	input_schema string
}

// SkillDesc is one advertised skill: its manifest frontmatter plus the files
// that belong to it. `uri` is the skill root directory; `manifest_uri` is the
// SKILL.md resource the extension advertises, which a dynamic skill needs
// because it has no file manifest to name it.
pub struct SkillDesc {
pub:
	uri          string
	manifest_uri string
	frontmatter  string
	files        []SkillFileDesc
}

// SkillFileDesc is one file of a skill, with the digest and size the server
// advertised for it.
pub struct SkillFileDesc {
pub:
	uri    string
	digest string
	size   i64
}
