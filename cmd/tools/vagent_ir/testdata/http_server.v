module main

import strings

struct Config {
	route string
	limit int
}

const cfg = Config{
	route: '/health'
	limit: 1024
}

struct Request {
	path string
	body string
}

struct Health {
	status string
	uptime int
}

fn encode_health(h Health) string {
	status := strings.repeat_string(h.status, 1)
	return '{"status":"${status}","uptime":${h.uptime}}'
}

fn handle(req Request) !string {
	if req.path != cfg.route {
		return error('not found')
	}
	if req.body.len > cfg.limit {
		return error('body too large')
	}
	h := Health{
		status: 'ok'
		uptime: 42
	}
	return encode_health(h)
}

fn main() {
	println(handle(Request{
		path: '/health'
		body: ''
	}) or { 'error' })
}
