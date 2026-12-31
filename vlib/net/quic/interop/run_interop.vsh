#!/usr/bin/env -S v run

// run_interop.vsh -- net.quic interop harness runner.
//
// Always runs the local halves: loopback.v (the client over a real
// 127.0.0.1 UDP socket, no server needed) and server_loopback.v (the
// QuicListener + accept() server over a real socket, driven by dial()).
// Then surveys the machine for independent HTTP/3/QUIC peers and reports
// what each one could cover. Missing peers are skipped, never fetched: this
// script does no network access and does not require docker.
//
// Usage:
//   ./v run vlib/net/quic/interop/run_interop.vsh           # survey + local parts
//   ./v run vlib/net/quic/interop/run_interop.vsh --list    # survey only
//   ./v run vlib/net/quic/interop/run_interop.vsh --help
import net.quic.interop
import os

struct Peer {
	name      string
	role      string // "server", "client" or "both" from net.quic's point of view
	available bool
	detail    string
}

fn help() {
	println('usage: v run vlib/net/quic/interop/run_interop.vsh [--list] [--help]')
	println('')
	println('  --list  only survey the installed HTTP/3/QUIC peers')
	println('  --help  show this help')
}

// find_exe looks a tool up on PATH, trying the .exe suffix on Windows.
fn find_exe(name string) ?string {
	mut names := [name]
	if user_os() == 'windows' && !name.ends_with('.exe') {
		names << '${name}.exe'
	}
	for n in names {
		p := find_abs_path_of_executable(n) or { continue }
		return p
	}
	return none
}

fn first_line(s string) string {
	lines := s.trim_space().split_into_lines()
	if lines.len == 0 {
		return ''
	}
	return lines[0]
}

// output_of runs a probe command (argv form, no shell) and returns its output.
fn output_of(args []string) string {
	res := exec(args)
	return res.output
}

fn curl_peer() Peer {
	path := find_exe('curl') or {
		return Peer{'curl', 'client', false, 'not installed'}
	}
	out := output_of([path, '--version'])
	version := first_line(out)
	if out.contains('HTTP3') {
		return Peer{'curl', 'client', true, '${version} -- has the HTTP3 feature (--http3)'}
	}
	return Peer{'curl', 'client', false, '${version} -- no HTTP3 feature, --http3 is unavailable'}
}

fn ngtcp2_peer() Peer {
	mut found := []string{}
	for name in ['ngtcp2-client', 'ngtcp2-server', 'h3_client', 'h3_server'] {
		if p := find_exe(name) {
			found << '${name} (${p})'
		}
	}
	if found.len == 0 {
		return Peer{'ngtcp2/nghttp3', 'both', false, 'none of ngtcp2-client, ngtcp2-server, h3_client, h3_server found'}
	}
	return Peer{'ngtcp2/nghttp3', 'both', true, found.join(', ')}
}

fn quiche_peer() Peer {
	mut found := []string{}
	for name in ['quiche-client', 'quiche-server', 'hq'] {
		if p := find_exe(name) {
			found << '${name} (${p})'
		}
	}
	if found.len == 0 {
		return Peer{'quiche', 'both', false, 'none of quiche-client, quiche-server, hq found'}
	}
	return Peer{'quiche', 'both', true, found.join(', ')}
}

fn docker_peer() Peer {
	path := find_exe('docker') or {
		return Peer{'docker', 'both', false, 'not installed'}
	}
	version := exec([path, 'version', '--format', '{{.Server.Version}}'])
	if version.exit_code != 0 || version.output.trim_space() == '' {
		return Peer{'docker', 'both', false, 'client installed, daemon not reachable'}
	}
	images := exec([path, 'images', '--format', '{{.Repository}}:{{.Tag}}'])
	mut h3_images := []string{}
	for line in images.output.split_into_lines() {
		img := line.trim_space().to_lower()
		if ['quiche', 'nghttp3', 'ngtcp2', 'aioquic', 'caddy', 'h3', 'curl-http3', 'traefik'].any(img.contains(it)) {
			h3_images << line.trim_space()
		}
	}
	mut detail := 'daemon ${version.output.trim_space()}'
	if h3_images.len > 0 {
		detail += ', cached HTTP/3-capable image(s): ${h3_images.join(', ')}'
	} else {
		detail += ', no cached HTTP/3-capable image (a pull would need network)'
	}
	return Peer{'docker', 'both', true, detail}
}

fn node_peer() Peer {
	path := find_exe('node') or {
		return Peer{'node', 'both', false, 'not installed'}
	}
	out := output_of([path, '--version'])
	return Peer{'node', 'both', false, '${first_line(out)} -- no built-in HTTP/3 server, not a usable peer as-is'}
}

fn python_peer() Peer {
	path := find_exe('python') or {
		find_exe('python3') or {
			return Peer{'python/aioquic', 'both', false, 'python not installed'}
		}
	}
	version := output_of([path, '--version'])
	aioquic := exec([path, '-c', 'import aioquic; print(aioquic.__version__)'])
	if aioquic.exit_code == 0 {
		return Peer{'python/aioquic', 'both', true, '${first_line(version)}, aioquic ${aioquic.output.trim_space()}'}
	}
	return Peer{'python/aioquic', 'both', false, '${first_line(version)}, aioquic not installed (pip install aioquic would need network)'}
}

fn openssl_peer() Peer {
	path := find_exe('openssl') or {
		return Peer{'openssl', 'none', false, 'not installed'}
	}
	out := output_of([path, 'version'])
	return Peer{'openssl', 'none', false, '${first_line(out)} -- s_server has no QUIC/HTTP3 support, not a peer'}
}

fn survey() []Peer {
	println('\n-- peer survey --')
	peers := [curl_peer(), ngtcp2_peer(), quiche_peer(), docker_peer(), node_peer(), python_peer(),
		openssl_peer()]
	for p in peers {
		status := if p.available { 'available' } else { 'skipped  ' }
		println('[${status}] ${p.name} (${p.role}): ${p.detail}')
	}
	return peers
}

fn main() {
	args := os.args[1..]
	if args.contains('--help') || args.contains('-h') {
		help()
		return
	}
	list_only := args.contains('--list')

	println('== net.quic interop harness ==')
	println('work dir: ${@DIR}')

	peers := survey()
	available := peers.filter(it.available)

	if !list_only {
		println('\n-- local part: client (no peer needed) --')
		summary := interop.run_loopback_smoke() or {
			eprintln('FAIL: ${err.msg()}')
			exit(1)
		}
		println('PASS: ${summary}')

		println('\n-- local part: server (QuicListener + accept(), real UDP) --')
		server_summary := interop.run_server_loopback_smoke() or {
			eprintln('FAIL: ${err.msg()}')
			exit(1)
		}
		println('PASS: ${server_summary}')
	}

	println('\n-- independent peer runs --')
	if available.len == 0 {
		println('skipped: no independent HTTP/3/QUIC peer is installed (see README.md)')
	} else {
		for p in available {
			println('skipped: ${p.name} is available but peer orchestration is not wired yet (see README.md)')
		}
	}

	if list_only {
		println('\nresult: survey only')
	} else {
		println('\nresult: local parts passed; ${available.len} peer(s) available, ${peers.len - available.len} skipped')
	}
}
