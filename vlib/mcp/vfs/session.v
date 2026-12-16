module vfs

import mcp
import os

// ServerSpec describes one MCP server to mount. Exactly one of `uri` (an
// http(s) endpoint) or `command` (a stdio program and its arguments) selects
// the transport. `env` is applied to a stdio child only. `bearer_token_env`
// names an environment variable holding an HTTP bearer token; for stdio the
// variable is removed from the child's environment instead. `resources` lists
// concrete resource URIs to add beyond the server's advertised catalog.
pub struct ServerSpec {
pub:
	name             string
	uri              string
	command          []string
	env              map[string]string
	bearer_token_env string
	resources        []string
}

// ClientSlot gives a connected client a stable heap address: connect_spec
// returns a pointer, and a plain local would dangle after it returns.
struct ClientSlot {
mut:
	client mcp.Client
}

// connect_spec connects one MCP server. A non-empty `command` runs a stdio
// server; an http:// or https:// `uri` uses the sessionless 2026-07-28 client,
// which falls back to the 2025-11-25 handshake when the server only speaks the
// older revision. The returned client is not initialized yet.
pub fn connect_spec(spec ServerSpec) !&mcp.Client {
	if spec.command.len > 0 {
		if spec.uri != '' && spec.uri != 'stdio://' {
			return error('vfs: server `${spec.name}`: a command is only valid for a stdio server')
		}
		saved := apply_child_env(spec)
		defer {
			restore_child_env(saved)
		}
		slot := &ClientSlot{
			client: mcp.connect_stdio(spec.command[0], spec.command[1..], mcp.ClientConfig{
				stateless_2026: true
			})!
		}
		return &slot.client
	}
	if spec.uri == 'stdio://' {
		return error('vfs: server `${spec.name}`: stdio needs a command')
	}
	if spec.uri.starts_with('http://') || spec.uri.starts_with('https://') {
		mut config := mcp.ClientConfig{
			stateless_2026: true
		}
		if spec.bearer_token_env != '' {
			token := os.getenv(spec.bearer_token_env)
			if token == '' {
				return error('vfs: server `${spec.name}`: bearer token environment variable `${spec.bearer_token_env}` is empty')
			}
			config.headers = {
				'Authorization': 'Bearer ${token}'
			}
		}
		slot := &ClientSlot{
			client: mcp.connect_2026(spec.uri, config)!
		}
		return &slot.client
	}
	return error('vfs: server `${spec.name}`: expected an http(s) uri or a stdio command')
}

// apply_child_env sets a stdio server's environment and hides the bearer token
// from it. connect_stdio inherits the current process environment, so the
// change is made around the spawn and undone by restore_child_env. It returns
// the previous values to restore.
//
// Every touched variable is captured before any of them changes: a key named by
// both `env` and `bearer_token_env` must still restore its original value.
fn apply_child_env(spec ServerSpec) map[string]string {
	mut saved := map[string]string{}
	mut touched := []string{}
	for key, _ in spec.env {
		touched << key
	}
	if spec.bearer_token_env != '' {
		touched << spec.bearer_token_env
	}
	for key in touched {
		if key !in saved {
			saved[key] = os.getenv(key)
		}
	}
	for key, value in spec.env {
		os.setenv(key, value, true)
	}
	if spec.bearer_token_env != '' {
		os.unsetenv(spec.bearer_token_env)
	}
	return saved
}

// restore_child_env undoes apply_child_env. An empty saved value means the
// variable did not exist, so it is unset again.
fn restore_child_env(saved map[string]string) {
	for key, value in saved {
		if value == '' {
			os.unsetenv(key)
		} else {
			os.setenv(key, value, true)
		}
	}
}
