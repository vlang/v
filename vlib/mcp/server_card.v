// MCP Server Cards: the static discovery document of a remote server.
//
// A Server Card describes identity, transport and protocol versions only; it
// never enumerates tools, resources or prompts, which stay subject to runtime
// listing. The card is not a negotiated capability: there is no extension
// identifier for it, and a server that does not publish one keeps working.
module mcp

import json2 as json
import net.http
import net.urllib

// server_card_schema_url is the schema every Server Card declares.
pub const server_card_schema_url = 'https://static.modelcontextprotocol.io/schemas/v1/server-card.schema.json'

// max_server_card_description is the longest card description the schema
// allows.
pub const max_server_card_description = 100

// ServerCardRemote is one HTTP endpoint a Server Card advertises.
pub struct ServerCardRemote {
pub:
	// type_ is `streamable-http` or `sse`.
	type_                       string @[json: type]
	url                         string
	supported_protocol_versions []string @[json: supportedProtocolVersions; omitempty]
}

// ServerCard is the static metadata document describing a remote MCP server,
// suitable for pre-connection discovery. It is advisory, never authoritative:
// clients check it against `server/discover` and must not use it for security
// decisions.
pub struct ServerCard {
pub:
	schema      string @[json: '$schema']
	name        string
	version     string
	description string
	title       string             @[omitempty]
	website_url string             @[json: websiteUrl; omitempty]
	remotes     []ServerCardRemote @[omitempty]
}

// validate checks the card against the constraints of the Server Card schema:
// the exact schema URL, a reverse-DNS name with exactly one slash, a bounded
// description and HTTP(S) remote URLs.
pub fn (card ServerCard) validate() ! {
	if card.schema != server_card_schema_url {
		return error('mcp.ServerCard: `$schema` must be `${server_card_schema_url}`')
	}
	if !is_valid_server_card_name(card.name) {
		return error('mcp.ServerCard: `name` must be a reverse-DNS `namespace/server` name, got `${card.name}`')
	}
	if card.version.trim_space() == '' || card.version.runes().len > 255 {
		return error('mcp.ServerCard: `version` must be 1 to 255 characters')
	}
	description := card.description.trim_space()
	if description == '' || card.description.runes().len > max_server_card_description {
		return error('mcp.ServerCard: `description` must be 1 to ${max_server_card_description} characters')
	}
	if card.title != '' && card.title.runes().len > 100 {
		return error('mcp.ServerCard: `title` is at most 100 characters')
	}
	if card.website_url != '' && !is_http_url(card.website_url) {
		return error('mcp.ServerCard: `websiteUrl` must be an http(s) URL')
	}
	for remote in card.remotes {
		if remote.type_ !in ['streamable-http', 'sse'] {
			return error('mcp.ServerCard: remote type must be `streamable-http` or `sse`, got `${remote.type_}`')
		}
		if !is_http_url(remote.url) && !is_server_card_template(remote.url) {
			return error('mcp.ServerCard: remote URL must be an HTTP(S) URL without credentials or start with a {variable}')
		}
	}
}

// encode renders the card as JSON.
pub fn (card ServerCard) encode() string {
	return json.encode(card)
}

// is_valid_server_card_name reports whether `name` is `namespace/server` with
// only the characters the schema allows.
fn is_valid_server_card_name(name string) bool {
	if name.len < 3 || name.len > 200 {
		return false
	}
	parts := name.split('/')
	if parts.len != 2 || parts[0] == '' || parts[1] == '' {
		return false
	}
	for part in parts {
		for ch in part {
			allowed := (ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`)
				|| (ch >= `0` && ch <= `9`) || ch in [`-`, `.`, `_`]
			if !allowed {
				return false
			}
		}
	}
	return true
}

// is_http_url reports whether `value` is an absolute http(s) URL.
fn is_http_url(value string) bool {
	parsed := urllib.parse(value) or { return false }
	if info := parsed.user {
		if info.username != '' || info.password_set {
			return false
		}
	}
	return parsed.scheme in ['http', 'https'] && parsed.hostname() != ''
}

fn is_server_card_template(value string) bool {
	if !value.starts_with('{') {
		return false
	}
	end := value.index('}') or { return false }
	return end > 1 && !value[1..end].contains('{')
}

// server_card_path is where this server publishes its card: the MCP endpoint
// followed by `/server-card`, the location the extension reserves.
pub fn (s &Server) server_card_path() string {
	return s.http_path.trim_right('/') + '/server-card'
}

// set_server_card validates and stores the card served at `server_card_path`.
pub fn (mut s Server) set_server_card(card ServerCard) ! {
	card.validate()!
	s.server_card = card
	s.has_server_card = true
}

// server_card_json renders the stored card.
pub fn (s &Server) server_card_json() string {
	return s.server_card.encode()
}

// Keep escaped path segments and query parameters intact when adding the
// card endpoint. A fragment belongs after the query, never in the path.
fn server_card_url(url string) !string {
	trimmed := url.trim_space()
	if !is_http_url(trimmed) {
		return error('mcp.fetch_server_card: expected an absolute HTTP(S) URL')
	}
	before_query := trimmed.all_before('#').all_before('?')
	base := before_query.trim_right('/')
	suffix := trimmed[before_query.len..]
	if base.all_after('://').ends_with('/server-card') {
		return base + suffix
	}
	return base + '/server-card' + suffix
}

// fetch_server_card downloads a card given its URL or the server endpoint.
pub fn fetch_server_card(url string) !string {
	card_url := server_card_url(url)!
	response := http.get(card_url)!
	if response.status_code != 200 {
		return error('mcp.fetch_server_card: server answered ${response.status_code}')
	}
	return response.body
}
