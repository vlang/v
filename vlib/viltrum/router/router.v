module router

import viltrum.http1

// Router matches method + path to a handler chain without allocating. Routes
// without params are found with one lookup in statics, on the request path; routes with
// :params or a trailing *wildcard walk the path bytes.

pub const not_found = -1
pub const method_not_allowed = -2
pub const max_params = 8

enum SegKind {
	lit
	param
	wild
}

struct Seg {
	kind SegKind
	text string
}

pub struct Route {
pub:
	chain       []http1.Handler // first: the one field a request without params needs
	method      http1.Method
	pattern     string
	param_names []string
mut:
	segs   []Seg
	static bool
}

pub struct Match {
pub mut:
	n     int
	spans [max_params]http1.Span // offsets into the path string
}

@[heap]
pub struct Router {
mut:
	// the routes without params, open addressing (put_static). Not a map per method: V's
	// runs hashing and key code for any type, over twice the cache lines of this lookup,
	// which a worker that wakes for one request finds cold.
	statics []Static = []Static{len: 16}
pub mut:
	routes []Route         // beside statics: a request reads both
	on_404 []http1.Handler // chain for a miss; empty means a plain-text 404
	on_405 []http1.Handler // chain for a method mismatch; empty means a plain-text 405
mut:
	nstatics int
}

// Static is a route without params, in the slot hash_clean gives its path or the next free one.
struct Static {
	path   string // normalized: '/a/b'
	method http1.Method
	idx    int // route index + 1, 0 in an empty slot
}

// find returns the route index for method and path, or not_found /
// method_not_allowed. Param spans in m are offsets into path. HEAD falls back to GET.
pub fn (r &Router) find(method http1.Method, path string, mut m Match) int {
	mut plen := path.len
	for plen > 1 && path[plen - 1] == `/` {
		plen--
	}
	idx := r.find_method(method, path, plen, mut m)
	if idx >= 0 {
		return idx
	}
	if method == .head {
		g := r.find_method(.get, path, plen, mut m)
		if g >= 0 {
			return g
		}
	}
	for i in 0 .. r.routes.len {
		if r.routes[i].method != method && match_segs(r.routes[i].segs, path, plen, mut m) {
			return method_not_allowed
		}
	}
	return not_found
}

// allowed returns the methods with a route for path, one bit per http1.Method (HEAD
// whenever GET), for the Allow header of a 405. cold: only a 405 calls it.
pub fn (r &Router) allowed(path string) u16 {
	mut plen := path.len
	for plen > 1 && path[plen - 1] == `/` {
		plen--
	}
	mut m := Match{}
	mut mask := u16(0)
	for i in 0 .. r.routes.len {
		bit := u16(1) << int(r.routes[i].method)
		if mask & bit == 0 && match_segs(r.routes[i].segs, path, plen, mut m) {
			mask |= bit
		}
	}
	if mask & (u16(1) << int(http1.Method.get)) != 0 {
		mask |= u16(1) << int(http1.Method.head)
	}
	return mask
}

@[direct_array_access]
fn (r &Router) find_method(method http1.Method, path string, plen int, mut m Match) int {
	hash := hash_clean(path, plen)
	if hash >= 0 {
		mask := r.statics.len - 1
		mut i := int(hash) & mask
		// at most half the slots are taken, so an empty one ends the probe
		for r.statics[i].idx > 0 {
			s := unsafe { &r.statics[i] }
			if s.path.len == plen && s.method == method
				&& unsafe { C.memcmp(s.path.str, path.str, plen) } == 0 {
				m.n = 0
				return s.idx - 1
			}
			i = (i + 1) & mask
		}
	} else {
		// static routes beat dynamic ones for every path spelling: the table covered
		// clean paths, so only an unclean path needs the static scan.
		for i in 0 .. r.routes.len {
			if r.routes[i].method == method && r.routes[i].static
				&& match_segs(r.routes[i].segs, path, plen, mut m) {
				return i
			}
		}
	}
	for i in 0 .. r.routes.len {
		if r.routes[i].method == method && !r.routes[i].static
			&& match_segs(r.routes[i].segs, path, plen, mut m) {
			return i
		}
	}
	return -1
}

// hash_clean hashes path[..plen] when it is in key form ('/a/b', no empty segment), and is
// -1 when it is not. plen <= path.len (find trims it from path.len).
@[direct_array_access]
fn hash_clean(path string, plen int) i64 {
	if plen == 0 || path[0] != `/` {
		return -1
	}
	mut h := u32(2166136261)
	mut prev := u8(`/`)
	for k in 1 .. plen {
		b := path[k]
		if b == `/` && prev == `/` {
			return -1
		}
		h = (h ^ b) * 16777619 // FNV-1a
		prev = b
	}
	return i64(h ^ (h >> 15))
}

fn match_segs(segs []Seg, path string, plen int, mut m Match) bool {
	m.n = 0
	mut i := 0
	for s in segs {
		for i < plen && path[i] == `/` {
			i++
		}
		if s.kind == .wild {
			m.spans[m.n] = http1.Span{
				start: i
				len:   plen - i
			}
			m.n++
			return true
		}
		if i >= plen {
			return false
		}
		st := i
		for i < plen && path[i] != `/` {
			i++
		}
		if s.kind == .param {
			m.spans[m.n] = http1.Span{
				start: st
				len:   i - st
			}
			m.n++
		} else if !eq_at(path, st, i - st, s.text) {
			return false
		}
	}
	for i < plen && path[i] == `/` {
		i++
	}
	return i == plen
}

fn eq_at(path string, st int, n int, lit string) bool {
	if n != lit.len {
		return false
	}
	for k in 0 .. n {
		if path[st + k] != lit[k] {
			return false
		}
	}
	return true
}
