module pref

import sync
import v.cmdexec

// PkgconfigConditions lists the packages that a compile-time `$pkgconfig(...)`
// condition asked pkg-config about in this process. It holds no heap memory of
// its own, so a parser can write to it from inside a disposable allocation
// scope; past its capacity it reports every package as asked about.
@[heap]
struct PkgconfigConditions {
mut:
	mu       &sync.Mutex = sync.new_mutex()
	len      int
	keys     [64]u64
	overflow bool
}

const pkgconfig_conditions = &PkgconfigConditions{}

fn pkgconfig_condition_key(name string) u64 {
	mut hash := u64(1469598103934665603)
	for c in name {
		hash = (hash ^ u64(c)) * u64(1099511628211)
	}
	return hash ^ u64(name.len)
}

// note_pkgconfig_condition records that a `$pkgconfig(name)` condition was
// evaluated, by asking pkg-config, in this process.
pub fn note_pkgconfig_condition(name string) {
	key := pkgconfig_condition_key(name)
	// The table is shared by the parsers of all threads.
	mut conditions := unsafe { &PkgconfigConditions(voidptr(pkgconfig_conditions)) }
	conditions.mu.lock()
	mut known := false
	for i in 0 .. conditions.len {
		if conditions.keys[i] == key {
			known = true
			break
		}
	}
	if !known {
		if conditions.len < conditions.keys.len {
			conditions.keys[conditions.len] = key
			conditions.len++
		} else {
			conditions.overflow = true
		}
	}
	conditions.mu.unlock()
}

// pkgconfig_condition_may_be_evaluated reports whether a `$pkgconfig(name)`
// condition may have been evaluated in this process. It is false only for a
// package that no such condition asked about.
pub fn pkgconfig_condition_may_be_evaluated(name string) bool {
	key := pkgconfig_condition_key(name)
	mut conditions := unsafe { &PkgconfigConditions(voidptr(pkgconfig_conditions)) }
	conditions.mu.lock()
	mut found := conditions.overflow
	for i in 0 .. conditions.len {
		if conditions.keys[i] == key {
			found = true
			break
		}
	}
	conditions.mu.unlock()
	return found
}

// pkgconfig_flags_args builds the argument vector for a #pkgconfig flag query.
// Explicit compiler/linker flag filters must not be widened to --cflags --libs.
// With no flag filter, retain both defaults, including for --static shorthand.
pub fn pkgconfig_flags_args(raw string) ![]string {
	query := cmdexec.split_args(raw)!
	if query.len == 0 {
		return []string{}
	}
	for arg in query {
		if arg == '--' {
			break
		}
		if arg in ['--cflags', '--cflags-only-I', '--cflags-only-other', '--libs', '--libs-only-L',
			'--libs-only-l', '--libs-only-other'] {
			return query
		}
	}
	mut args := ['--cflags', '--libs']
	args << query
	return args
}

// pkgconfig_link_flags_args selects static package closures without changing the
// caller's requested output filters or interpreting package names as options.
pub fn pkgconfig_link_flags_args(raw string, static_link bool) ![]string {
	mut args := pkgconfig_flags_args(raw)!
	if static_link && args.len > 0 {
		// Prepending keeps the modifier before a caller's `--` terminator.
		args.prepend('--static')
	}
	return args
}
