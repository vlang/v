# net.quic interop harness

Independent-peer testing for `net.quic`, mirroring the `net.http` HTTP/2
harness in [../../http/h2spec/](../../http/h2spec/): the in-repo unit tests
check the implementation against itself, while interop checks it against
someone else's QUIC/HTTP/3 stack.

**Current state: the local half runs; independent peers are surveyed and
skipped.** `net.quic` has a client (`dial`) only -- server support is a later
PR -- so a peer can currently act only as a *server*. Peer orchestration is
deliberately not wired until there is a server side to test against clients
too, and until a peer can be validated on a machine that has one.

## Files

| File | Purpose |
|------|---------|
| `loopback.v` | The local half: the client over a real `127.0.0.1` UDP socket, no server needed. |
| `interop_test.v` | Runs `loopback.v` as a V test: `./v test vlib/net/quic/interop/`. |
| `run_interop.vsh` | Runner: surveys peers, then runs the local half. `--list` surveys only. |

## Running

```sh
# survey peers + run the local part (no docker, no network)
./v run vlib/net/quic/interop/run_interop.vsh

# survey only
./v run vlib/net/quic/interop/run_interop.vsh --list

# the local part as a test
./v test vlib/net/quic/interop/
```

On Windows use `v.exe` (e.g. `.\v.exe run vlib\net\quic\interop\run_interop.vsh`).
The runner exits 0 when the local part passes, even if every peer is missing.

## Prerequisites

- The repo's `./v` compiler. `net.quic` needs OpenSSL (P-256 ECDH) and mbedTLS
  (X.509), exactly like its own test suite -- see [../README.md](../README.md).
- For peers: only what you install yourself. The harness never downloads,
  pulls images, or installs packages.

## What the local part proves

`loopback.v` dials a client, then:

1. The first flight is a QUIC v1 Initial long header, padded to >= 1200 bytes
   (RFC 9000 §14.1).
2. The exact bytes cross a real loopback UDP socket unchanged.
3. Feeding an undecryptable datagram back into `poll()` does not close the
   connection.
4. The armed PTO timer, once expired, produces a retransmission.

It does **not** prove a handshake or HTTP/3 request/response: that needs a real
server, which is the peer work below.

## Peers and what they cover

Roles are from `net.quic`'s point of view: a peer that can be a *server* is
usable today; a peer that can only be a *client* (e.g. `curl --http3`) needs the
future server side.

| Peer | Role | Covers | Prerequisite |
|------|------|--------|--------------|
| quiche (`quiche-server`, `quiche-client`, `hq`) | both | Handshake, HTTP/3, loss recovery | Build [quiche](https://github.com/cloudflare/quiche) |
| ngtcp2 + nghttp3 (`h3_server`, `h3_client`) | both | Handshake, HTTP/3, other ACK behavior | Build [ngtcp2](https://github.com/ngtcp2/ngtcp2) with nghttp3 |
| aioquic (`python -m aioquic`) | both | Python reference HTTP/3 server/client | `pip install aioquic` |
| curl with HTTP3 | client | HTTP/3 request behavior once the server exists | A curl build with HTTP/3 (e.g. from the quiche project) |
| docker images | both | Any of the above without a local toolchain | Docker daemon + a cached HTTP/3-capable image |

`node` and `openssl` are detected only to explain why they are *not* peers:
Node has no built-in HTTP/3 server, and `openssl s_server` has no QUIC support.

## Machine survey (Windows, 2026-12-19)

Reported by `run_interop.vsh --list` on this machine:

- `curl` 8.22.0 (Schannel) -- **no HTTP3 feature**, so `--http3` is unavailable.
- nghttp3 / ngtcp2 tools -- **not installed**.
- quiche -- **not installed**.
- `docker` 29.8.2 daemon running, with `caddy:2-alpine` cached (Caddy can serve
  HTTP/3). Not used by default: the default path must not require docker.
- `node` v24.18.1 -- no built-in HTTP/3 server.
- `python` 3.14.6 -- **aioquic not installed** (`pip install` needs network).
- `openssl` 3.6.3 -- not a QUIC/HTTP3 peer.

So on this machine there is **no independent peer that can be run without
network access**: the local part is the whole default run, and this is the
documented gap.

## Remaining work

- Wire a peer server (quiche-server or aioquic first) with a self-signed cert:
  start it on loopback, pass its CA PEM to the client, run a `GET /`, assert the
  response. Needs `-d http3` for the `net.http` path or a direct
  `quic.H3Conn` driver.
- Add the reverse direction (peer clients against the V server) when server
  support lands.
- Optional CI job once a pinned peer binary can be fetched and checksummed,
  following the h2spec workflow's "pinned, never `@latest`" rule.
