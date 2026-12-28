# net.quic interop harness

Independent-peer testing for `net.quic`, mirroring the `net.http` HTTP/2
harness in [../../http/h2spec/](../../http/h2spec/): the in-repo unit tests
check the implementation against itself, while interop checks it against
someone else's QUIC/HTTP/3 stack.

**Current state: the local half runs in both roles; independent peers are
surveyed and skipped.** `net.quic` has a client connection (`dial`) and a
server connection (`QuicListener` + `accept()`), so the local harness drives a
real handshake and a bidirectional stream over loopback UDP in both
directions: `loopback.v` exercises the client alone, `server_loopback.v`
exercises the server against that same client. Peer orchestration is
deliberately not wired yet, and a peer can still only be validated on a
machine that has one.

## Files

| File | Purpose |
|------|---------|
| `loopback.v` | The local half, client side: `dial()` over a real `127.0.0.1` UDP socket, no server needed. |
| `server_loopback.v` | Server half: `QuicListener` + `accept()` over a real `127.0.0.1` UDP socket, driven by `dial()` (handshake + bidi stream). |
| `interop_test.v` | Runs `loopback.v` as a V test: `./v test vlib/net/quic/interop/`. |
| `server_loopback_test.v` | Runs `server_loopback.v` as a V test (needs `-d use_openssl`, which its vtest header adds). |
| `run_interop.vsh` | Runner: surveys peers, then runs both local halves. `--list` surveys only. |

## Running

```sh
# survey peers + run the local parts (no docker, no network)
./v run vlib/net/quic/interop/run_interop.vsh

# survey only
./v run vlib/net/quic/interop/run_interop.vsh --list

# the local parts as tests
./v test vlib/net/quic/interop/
```

On Windows use `v.exe` (e.g. `.\v.exe run vlib\net\quic\interop\run_interop.vsh`).
The runner exits 0 when the local parts pass, even if every peer is missing.

## Prerequisites

- The repo's `./v` compiler. `net.quic` needs OpenSSL (P-256 ECDH) and mbedTLS
  (X.509), exactly like its own test suite -- see [../README.md](../README.md).
- For peers: only what you install yourself. The harness never downloads,
  pulls images, or installs packages.

## What the local parts prove

`loopback.v` dials a client, then:

1. The first flight is a QUIC v1 Initial long header, padded to >= 1200 bytes
   (RFC 9000 §14.1).
2. The exact bytes cross a real loopback UDP socket unchanged.
3. Feeding an undecryptable datagram back into `poll()` does not close the
   connection.
4. The armed PTO timer, once expired, produces a retransmission.

`server_loopback.v` binds a real server UDP socket and runs a `QuicListener`
against the same `dial()`ed client, then:

1. The default Retry round trip happens on the wire: the first Initial is
   answered with a Retry, and the client's token-carrying Initial is accepted.
2. The handshake establishes on both sides and both agree on ALPN `h3`.
3. A client-opened bidirectional stream carries a request to the server, the
   server reads it, replies on the same stream, and the client reads the
   reply back.

Neither proves peer interop or HTTP/3: independent peers are the work below.

## Local coverage

| Path | Covered by | Status |
|------|------------|--------|
| Client stack over a real UDP socket, no server | `loopback.v` | covered |
| Server stack (`QuicListener` + `accept()`, Retry, demux) over a real UDP socket, against `dial()` | `server_loopback.v` | covered |
| Independent peer (quiche, ngtcp2, aioquic, curl, docker) | `run_interop.vsh` survey | surveyed, not wired |

## Peers and what they cover

Roles are from `net.quic`'s point of view: both a peer *server* and a peer
*client* (e.g. `curl --http3`) now have a counterpart here, but the
orchestration that would start and pin one is not wired yet.

| Peer | Role | Covers | Prerequisite |
|------|------|--------|--------------|
| quiche (`quiche-server`, `quiche-client`, `hq`) | both | Handshake, HTTP/3, loss recovery | Build [quiche](https://github.com/cloudflare/quiche) |
| ngtcp2 + nghttp3 (`h3_server`, `h3_client`) | both | Handshake, HTTP/3, other ACK behavior | Build [ngtcp2](https://github.com/ngtcp2/ngtcp2) with nghttp3 |
| aioquic (`python -m aioquic`) | both | Python reference HTTP/3 server/client | `pip install aioquic` |
| curl with HTTP3 | client | HTTP/3 request behavior against the V server (orchestration not wired) | A curl build with HTTP/3 (e.g. from the quiche project) |
| docker images | both | Any of the above without a local toolchain | Docker daemon + a cached HTTP/3-capable image |

`node` and `openssl` are detected only to explain why they are *not* peers:
Node has no built-in HTTP/3 server, and `openssl s_server` has no QUIC support.

## Peer availability

`run_interop.vsh --list` reports which peers are installed on the current
machine. A peer that is missing, or that would need network access to install
(e.g. `pip install aioquic`, pulling a docker image), is skipped; the local
parts are then the whole default run.

## Remaining work

- Wire a peer server (quiche-server or aioquic first) with a self-signed cert:
  start it on loopback, pass its CA PEM to the client, run a `GET /`, assert the
  response. Needs `-d http3` for the `net.http` path or a direct
  `quic.H3Conn` driver.
- Add the reverse direction (peer clients against the V server): the server
  `Conn` on top of the server TLS 1.3 handshake exists, and `server_loopback.v`
  already drives it with the V client, so the missing piece is peer
  orchestration (e.g. `curl --http3` against a `QuicListener`).
- Optional CI job once a pinned peer binary can be fetched and checksummed,
  following the h2spec workflow's "pinned, never `@latest`" rule.
