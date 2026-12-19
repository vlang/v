// MCP Server Cards: the static discovery document of a remote server.
//
// A Server Card describes identity, transport and protocol versions only; it
// never enumerates tools, resources or prompts, which stay subject to runtime
// listing. The card is not a negotiated capability: there is no extension
// identifier for it, and a server that does not publish one keeps working.
module mcp

import json2 as json
import net.http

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
	if card.version.trim_space() == '' || card.version.len > 255 {
		return error('mcp.ServerCard: `version` must be 1 to 255 characters')
	}
	description := card.description.trim_space()
	if description == '' || description.len > max_server_card_description {
		return error('mcp.ServerCard: `description` must be 1 to ${max_server_card_description} characters')
	}
	if card.title != '' && card.title.len > 100 {
		return error('mcp.ServerCard: `title` is at most 100 characters')
	}
	if card.website_url != '' && !is_http_url(card.website_url) {
		return error('mcp.ServerCard: `websiteUrl` must be an http(s) URL')
	}
	for remote in card.remotes {
		if remote.type_ !in ['streamable-http', 'sse'] {
			return error('mcp.ServerCard: remote type must be `streamable-http` or `sse`, got `${remote.type_}`')
		}
		if !is_http_url(remote.url) && !remote.url.starts_with('{') {
			return error('mcp.ServerCard: remote URL must start with http://, https:// or a {variable}, got `${remote.url}`')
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
	return value.starts_with('http://') || value.starts_with('https://')
}

// server_card_path is where this server publishes its card: the MCP endpoint
// followed by `/server-card`, the location the extension reserves.
pub fn (s &Server) server_card_path() string {
	return '${s.http_path}/server-card'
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

// fetch_server_card downloads the Server Card published by the server at
// `url`. A `url` that already names the card is used as is; otherwise
// `/server-card` is appended to the server URL.
pub fn fetch_server_card(url string) !string {
	trimmed := url.trim_space().trim_right('/')
	if trimmed == '' {
		return error('mcp.fetch_server_card: empty url')
	}
	card_url := if trimmed.ends_with('/server-card') {
		trimmed
	} else {
		'${trimmed}/server-card'
	}
	response := http.get(card_url)!
	if response.status_code != 200 {
		return error('mcp.fetch_server_card: `${card_url}` answered ${response.status_code}')
	}
	return response.body
}
