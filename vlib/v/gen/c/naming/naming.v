module naming

import strings

// Keep this marker synchronized with v.flat's static type-method name codec.
const static_type_method_name_marker = '@static@'
const static_type_method_c_marker = '__static__'
const internal_symbol_c_prefix = '__internal_symbol_'
// operator_method_c_prefix starts the C name of an operator overload method
// (`Vec.+`). sanitize spells an operator as a word (`Vec__plus`), and an ordinary
// method of the same receiver can have that word as its name (`Vec.plus`). No
// source name can sanitize to a name in the internal namespace, so the two
// cannot meet in C.
pub const operator_method_c_prefix = '${internal_symbol_c_prefix}op_'
// overloadable_operators lists every operator a method can overload (see
// `token.Token.is_overloadable`), and the index operators.
const overloadable_operators = ['+', '-', '*', '/', '%', '**', '==', '!=', '<', '>', '<=', '>=',
	'|', '^', '[]', '[]=']
const max_c_collision_name_len = 12

// Additional C++ keywords use the internal partition so source names such as
// `operator` and `v_operator` remain distinct. Native C names bypass this map.
const cpp_reserved_words = {
	'alignas':          true
	'alignof':          true
	'and':              true
	'and_eq':           true
	'bitand':           true
	'bitor':            true
	'catch':            true
	'char8_t':          true
	'char16_t':         true
	'char32_t':         true
	'class':            true
	'compl':            true
	'concept':          true
	'const_cast':       true
	'consteval':        true
	'constexpr':        true
	'constinit':        true
	'co_await':         true
	'co_return':        true
	'co_yield':         true
	'decltype':         true
	'delete':           true
	'dynamic_cast':     true
	'explicit':         true
	'export':           true
	'friend':           true
	'mutable':          true
	'namespace':        true
	'new':              true
	'noexcept':         true
	'not':              true
	'not_eq':           true
	'nullptr':          true
	'operator':         true
	'or':               true
	'or_eq':            true
	'private':          true
	'protected':        true
	'public':           true
	'reinterpret_cast': true
	'requires':         true
	'static_assert':    true
	'static_cast':      true
	'template':         true
	'this':             true
	'thread_local':     true
	'throw':            true
	'try':              true
	'typeid':           true
	'typename':         true
	'using':            true
	'virtual':          true
	'wchar_t':          true
	'xor':              true
	'xor_eq':           true
}

// reserved_words is a set (not a list) so `name in reserved_words` is an O(1)
// hash lookup. c_name() runs on every emitted identifier, so a linear scan here
// is costly.
const reserved_words = {
	// Scalar array push macro.
	'_v_ap':    true
	'auto':     true
	'break':    true
	'bool':     true
	'case':     true
	'char':     true
	'asm':      true
	'const':    true
	'continue': true
	'default':  true
	'do':       true
	'double':   true
	'else':     true
	'enum':     true
	'extern':   true
	'float':    true
	'for':      true
	'goto':     true
	'if':       true
	'inline':   true
	'int':      true
	'long':     true
	'register': true
	'restrict': true
	'return':   true
	'short':    true
	'signed':   true
	'sizeof':   true
	'static':   true
	'struct':   true
	'switch':   true
	'typedef':  true
	'false':    true
	'typeof':   true
	'stdin':    true
	'stderr':   true
	'stdout':   true
	'true':     true
	'union':    true
	'unsigned': true
	'void':     true
	'volatile': true
	'while':    true
	// The C99 header <complex.h> defines this as the keyword _Complex.
	'complex':  true
	// Windows headers define these as memory-model and calling-convention macros.
	'near':     true
	'far':      true
	'pascal':   true
	'cdecl':    true
	// rpcndr.h defines these as the types `char` and `__int64`.
	'small':    true
	'hyper':    true
	// windef.h defines these as function-like macros, which reject a one-argument
	// declaration (`double min(Tree* tree)`) or a two-argument definition.
	'min':      true
	'max':      true
	// POSIX <netdb.h>/<netinet/in.h> and Windows <winsock2.h>/<ws2tcpip.h>
	// define these as object-like member-access macros (`h_addr_list[0]`, etc.).
	'h_addr':   true
	's6_addr':  true
	// Windows <inaddr.h> (via <winsock.h>/<winsock2.h>) defines these `struct in_addr`
	// member-access macros (`s_imp` is `S_un.S_un_w.s_w2`, etc.).
	's_addr':   true
	's_host':   true
	's_net':    true
	's_imp':    true
	's_impno':  true
	's_lh':     true
	// GNU C modes predefine these as macros (`linux` on Linux, `unix` on Unix).
	'unix':     true
	'linux':    true
}

// libc_collisions are C runtime and intrinsic names that are not keywords but clash at
// link/declaration time when a user defines a plain (module `main`) function with
// the same name (e.g. `fn rint(...)` vs libc's `double rint(double)`). They are
// mangled to `v_<name>` consistently at definition and call sites. `C.<name>`
// calls are unaffected (the `C.` prefix is stripped before this check).
const libc_collisions = {
	'abort':        true
	'abs':          true
	'access':       true
	'alloca':       true
	'acos':         true
	'atexit':       true
	'basename':     true
	// C23 <math.h>; glibc declares it when C23/GNU extensions are enabled.
	'canonicalize': true
	'ceil':         true
	'ceilf':        true
	'close':        true
	'clock':        true
	'connect':      true
	'cos':          true
	// <stdlib.h>, which Windows units reach through <immintrin.h>.
	'div':          true
	'drem':         true
	'dup2':         true
	'execlp':       true
	'execvp':       true
	'fabs':         true
	'fcntl':        true
	'floor':        true
	'floorf':       true
	'fmod':         true
	'fork':         true
	'getenv':       true
	'index':        true
	'j0':           true
	'j1':           true
	'jn':           true
	'ldexp':        true
	'listen':       true
	'log':          true
	'memcmp':       true
	'memcpy':       true
	'memmove':      true
	'memset':       true
	'mktemp':       true
	'open':         true
	'pipe':         true
	'pow':          true
	'printf':       true
	'raise':        true
	'read':         true
	'realpath':     true
	'rint':         true
	'round':        true
	'scalb':        true
	'select':       true
	'send':         true
	'setenv':       true
	'signal':       true
	'snprintf':     true
	'sqrt':         true
	'strcmp':       true
	'strlen':       true
	'strncmp':      true
	'strncpy':      true
	'strrchr':      true
	'strstr':       true
	'truncate':     true
	'wait':         true
	'y0':           true
	'y1':           true
	'yn':           true
	// Standard <math.h> functions, including float and long-double variants.
	'acosf':        true
	'acosh':        true
	'acoshf':       true
	'acoshl':       true
	'acosl':        true
	'asin':         true
	'asinf':        true
	'asinh':        true
	'asinhf':       true
	'asinhl':       true
	'asinl':        true
	'atan':         true
	'atan2':        true
	'atan2f':       true
	'atan2l':       true
	'atanf':        true
	'atanh':        true
	'atanhf':       true
	'atanhl':       true
	'atanl':        true
	'cbrt':         true
	'cbrtf':        true
	'cbrtl':        true
	'ceill':        true
	'copysign':     true
	'copysignf':    true
	'copysignl':    true
	'cosf':         true
	'cosh':         true
	'coshf':        true
	'coshl':        true
	'cosl':         true
	'erf':          true
	'erfc':         true
	'erfcf':        true
	'erfcl':        true
	'erff':         true
	'erfl':         true
	'exp':          true
	'exp2':         true
	'exp2f':        true
	'exp2l':        true
	'expf':         true
	'expl':         true
	'expm1':        true
	'expm1f':       true
	'expm1l':       true
	'fabsf':        true
	'fabsl':        true
	'fdim':         true
	'fdimf':        true
	'fdiml':        true
	'floorl':       true
	'fma':          true
	'fmaf':         true
	'fmal':         true
	'fmax':         true
	'fmaxf':        true
	'fmaxl':        true
	'fmin':         true
	'fminf':        true
	'fminl':        true
	'fmodf':        true
	'fmodl':        true
	'frexp':        true
	'frexpf':       true
	'frexpl':       true
	'hypot':        true
	'hypotf':       true
	'hypotl':       true
	'ldexpf':       true
	'ldexpl':       true
	'lgamma':       true
	'lgammaf':      true
	'lgammal':      true
	'llrint':       true
	'llrintf':      true
	'llrintl':      true
	'llround':      true
	'llroundf':     true
	'llroundl':     true
	'log10':        true
	'log10f':       true
	'log10l':       true
	'log1p':        true
	'log1pf':       true
	'log1pl':       true
	'log2':         true
	'log2f':        true
	'log2l':        true
	'logb':         true
	'logbf':        true
	'logbl':        true
	'logf':         true
	'logl':         true
	'lrint':        true
	'lrintf':       true
	'lrintl':       true
	'lround':       true
	'lroundf':      true
	'lroundl':      true
	'modf':         true
	'modff':        true
	'modfl':        true
	'nan':          true
	'nanf':         true
	'nanl':         true
	'nearbyint':    true
	'nearbyintf':   true
	'nearbyintl':   true
	'nextafter':    true
	'nextafterf':   true
	'nextafterl':   true
	'nexttoward':   true
	'nexttowardf':  true
	'nexttowardl':  true
	'powf':         true
	'powl':         true
	'remainder':    true
	'remainderf':   true
	'remainderl':   true
	'remquo':       true
	'remquof':      true
	'remquol':      true
	'rintf':        true
	'rintl':        true
	'roundf':       true
	'roundl':       true
	'scalbln':      true
	'scalblnf':     true
	'scalblnl':     true
	'scalbn':       true
	'scalbnf':      true
	'scalbnl':      true
	'sin':          true
	'sinf':         true
	'sinh':         true
	'sinhf':        true
	'sinhl':        true
	'sinl':         true
	'sqrtf':        true
	'sqrtl':        true
	'tan':          true
	'tanf':         true
	'tanh':         true
	'tanhf':        true
	'tanhl':        true
	'tanl':         true
	'tgamma':       true
	'tgammaf':      true
	'tgammal':      true
	'trunc':        true
	'truncf':       true
	'truncl':       true
}

// c_name returns the C identifier used for a V symbol or type name.
pub fn c_name(name string) string {
	if name.contains_u8(`@`) && name.contains(static_type_method_name_marker) {
		return static_type_method_c_name(name)
	}
	if name.starts_with('C.') {
		if name[2..].contains('.') {
			return sanitize(name)
		}
		return name[2..]
	}
	if is_operator_method_name(name) {
		return operator_method_c_name(name)
	}
	if name == 'malloc' {
		return 'v_malloc'
	}
	if name == 'int_str' {
		return 'int__str'
	}
	// The V builtin `exit` wraps `C.exit`; both lower to the C symbol `exit`.
	// Rename the V function (and its call sites) to `v_exit` so its body's
	// `C.exit(code)` call resolves to libc `exit` instead of recursing forever.
	// `C.exit` itself is handled by the `C.` strip above, so it stays `exit`.
	if name == 'exit' {
		return 'v_exit'
	}
	n := sanitize(name)
	if n in cpp_reserved_words {
		return '${internal_symbol_c_prefix}cpp_${n}'
	}
	if n == 'complex' || name == '@complex' {
		return '${internal_symbol_c_prefix}macro_complex'
	}
	if n in ['mktemp', 'truncate', 'alloca', 'basename', 'div'] {
		return '${internal_symbol_c_prefix}libc_${n}'
	}
	mut result := n
	// The collision sets contain only short names; longer identifiers cannot match.
	if (n.len <= max_c_collision_name_len && (n in reserved_words || n in libc_collisions))
		|| is_string_literal_symbol(n) {
		if n in ['near', 'far', 'pascal', 'cdecl', 'small', 'hyper', 'min', 'max', 'h_addr', 's6_addr',
			's_addr', 's_host', 's_net', 's_imp', 's_impno', 's_lh', '_v_ap'] {
			return '${internal_symbol_c_prefix}macro_${n}'
		}
		if name.contains('@') {
			result = '_v_${n}'
		} else {
			result = 'v_${n}'
		}
	}
	// Keep internal symbols and readable static methods disjoint from every
	// spelling that a source-level name can sanitize to.
	// Enum members are lowered separately and then appended to their type with
	// two underscores. Reserve the suffix that would complete a static marker.
	if has_internal_prefix(result) || has_static_c_marker(result) {
		return '${internal_symbol_c_prefix}source_${result}'
	}
	return result
}

// Reserve the join array and its derived numeric buffers and autofree result.
@[inline]
fn has_internal_prefix(name string) bool {
	return name.starts_with(internal_symbol_c_prefix)
		|| (name.len >= 4 && name.starts_with('__j') && name[3].is_digit())
}

// c_name_needs_internal_namespace reports names that cannot use cgen's direct
// identifier fast paths because c_name reserves internal and static method names.
pub fn c_name_needs_internal_namespace(name string) bool {
	return has_internal_prefix(name) || is_operator_method_name(name)
		|| (name.len >= 7 && name.contains('static')
			&& (name.contains(static_type_method_name_marker) || has_static_c_marker(sanitize(name))))
}

// word_name_needs_internal_namespace is c_name_needs_internal_namespace for a name
// of letters, digits, `_` and `.` only: such a name contains no static method
// marker and does not end in an operator, leaving the reserved C namespaces.
@[inline]
pub fn word_name_needs_internal_namespace(name string) bool {
	return has_internal_prefix(name)
		|| (name.len >= 7 && name.contains('static') && has_static_c_marker(sanitize(name)))
}

@[inline]
fn has_static_c_marker(name string) bool {
	// A leading underscore is common in lowered C names. Search for the
	// distinctive suffix first, then verify the boundary on the left.
	return name.len >= 8 && name.contains('static__')
		&& (name.starts_with('static__') || name.contains(static_type_method_c_marker))
}

// is_operator_method_name reports whether name is the V name of an operator
// overload method: a receiver, `.` and the operator (`Vec.+`, `Box[T].[]=`).
@[direct_array_access]
pub fn is_operator_method_name(name string) bool {
	if name.len < 3 {
		return false
	}
	match name[name.len - 1] {
		`+`, `-`, `*`, `/`, `%`, `=`, `<`, `>`, `|`, `^`, `]` {}
		else {
			return false
		}
	}
	dot := name.last_index_u8(`.`)
	if dot <= 0 || name.len - dot - 1 > 3 {
		return false
	}
	return unsafe { name.substr_unsafe(dot + 1, name.len) } in overloadable_operators
}

// operator_method_c_name returns the C name of the operator overload method `name`.
// The operators of the builtin `string` keep their plain C names (`string__eq`,
// `string__lt`, `string__plus`): the compiler and its C prelude call them by those
// names, and only the builtin module can declare methods on `string`.
fn operator_method_c_name(name string) string {
	sanitized := sanitize(name)
	receiver := name.all_before_last('.')
	if receiver == 'string' || receiver == 'builtin.string' {
		return sanitized
	}
	return operator_method_c_prefix + sanitized
}

fn static_type_method_c_name(name string) string {
	receiver := name.all_before(static_type_method_name_marker)
	method := name.all_after(static_type_method_name_marker)
	receiver_c := sanitize(receiver)
	method_c := sanitize(method)
	// Use the readable spelling when splitting and unsanitizing it recovers both
	// parts. Ambiguous source spellings keep the injective encoding below.
	if receiver_c.replace('__', '.') == receiver && method_c.replace('__', '.') == method {
		readable := '${receiver_c}${static_type_method_c_marker}${method_c}'
		if readable.all_before(static_type_method_c_marker).len == receiver_c.len {
			return readable
		}
	}
	hex := '0123456789abcdef'
	mut b := strings.new_builder(internal_symbol_c_prefix.len + 7 + name.len * 2)
	b.write_string(internal_symbol_c_prefix)
	b.write_string('static_')
	for c in name.bytes() {
		b.write_u8(hex[c >> 4])
		b.write_u8(hex[c & 15])
	}
	return b.str()
}

fn is_string_literal_symbol(name string) bool {
	if name.len <= 2 || !name.starts_with('_s') {
		return false
	}
	for i in 2 .. name.len {
		if name[i] < `0` || name[i] > `9` {
			return false
		}
	}
	return true
}

// sanitize converts a V symbol or type spelling into a C identifier spelling
// without applying reserved-word or libc collision prefixes.
@[direct_array_access]
pub fn sanitize(name string) string {
	mut dot_count := 0
	for i in 0 .. name.len {
		c := name[i]
		if (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`) || c == `_` {
			continue
		}
		if c != `.` {
			return sanitize_complex(name)
		}
		dot_count++
	}
	if dot_count == 0 {
		return name
	}
	out_len := name.len + dot_count
	// The returned string owns a standalone allocation, not managed array storage.
	mut out := unsafe { malloc_noscan(out_len + 1) }
	mut dst := 0
	for i in 0 .. name.len {
		c := name[i]
		if c == `.` {
			unsafe {
				out[dst] = `_`
				out[dst + 1] = `_`
			}
			dst += 2
		} else {
			unsafe { out[dst] = c }
			dst++
		}
	}
	unsafe { out[out_len] = 0 }
	return unsafe { tos(out, out_len) }
}

fn sanitize_complex(name string) string {
	mut b := strings.new_builder(name.len + 8)
	mut i := 0
	for i < name.len {
		c := name[i]
		if c == `[` {
			if i + 1 < name.len && name[i + 1] == `]` {
				b.write_string('Array_')
				i += 2
				continue
			}
			b.write_u8(`_`)
		} else if c == `]` {
			i++
			continue
		} else if c == `.` {
			if i + 1 < name.len {
				next := name[i + 1]
				if next == `[` && i + 2 < name.len && name[i + 2] == `]` {
					if i + 3 < name.len && name[i + 3] == `=` {
						b.write_string('__op_index_set')
						i += 4
						continue
					}
					b.write_string('__op_index')
					i += 3
					continue
				}
				if next == `-` {
					b.write_string('__minus')
					i += 2
					continue
				}
				if next == `+` {
					b.write_string('__plus')
					i += 2
					continue
				}
				if next == `*` {
					if i + 2 < name.len && name[i + 2] == `*` {
						b.write_string('__pow')
						i += 3
						continue
					}
					b.write_string('__mul')
					i += 2
					continue
				}
				if next == `/` {
					b.write_string('__div')
					i += 2
					continue
				}
				if next == `%` {
					b.write_string('__mod')
					i += 2
					continue
				}
				if next == `&` {
					b.write_string('__and')
					i += 2
					continue
				}
				if next == `|` {
					b.write_string('__or')
					i += 2
					continue
				}
				if next == `^` {
					b.write_string('__xor')
					i += 2
					continue
				}
				if i + 2 < name.len {
					op := name[i + 2]
					if next == `=` && op == `=` {
						b.write_string('__eq')
						i += 3
						continue
					}
					if next == `!` && op == `=` {
						b.write_string('__ne')
						i += 3
						continue
					}
					if next == `<` && op == `=` {
						b.write_string('__le')
						i += 3
						continue
					}
					if next == `>` && op == `=` {
						b.write_string('__ge')
						i += 3
						continue
					}
					if next == `<` && op == `<` {
						b.write_string('__left_shift')
						i += 3
						continue
					}
					if next == `>` && op == `>` {
						b.write_string('__right_shift')
						i += 3
						continue
					}
				}
				if next == `<` {
					b.write_string('__lt')
					i += 2
					continue
				}
				if next == `>` {
					b.write_string('__gt')
					i += 2
					continue
				}
			}
			b.write_string('__')
		} else if c == `&` {
			b.write_string('ptr')
		} else if c == `?` {
			b.write_string('__Vo_')
		} else if c == `!` {
			b.write_string('Result_')
		} else if c == `@` {
			b.write_string('_v_')
		} else if c == `,` || c == ` ` {
			b.write_u8(`_`)
		} else if (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`)
			|| (c >= `0` && c <= `9`) || c == `_` {
			b.write_u8(c)
		} else {
			b.write_u8(`_`)
		}
		i++
	}
	return b.str()
}

// is_plain_identifier reports whether name already contains only C identifier
// characters.
pub fn is_plain_identifier(name string) bool {
	for i in 0 .. name.len {
		c := name[i]
		if (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`) || c == `_` {
			continue
		}
		return false
	}
	return true
}

// local_rename returns the name a local is emitted under when it cannot keep its own.
// A suffix would not be enough: a function may have both `array` and `array__local`
// of its own, and a suffix would bring the two together under one name. Nothing a
// source name sanitizes to begins with this prefix -- c_name pushes anything that
// tries into its `source_` namespace -- so nothing can arrive here by accident.
pub fn local_rename(cname string) string {
	return '${internal_symbol_c_prefix}local_${cname}'
}

// global_rename returns collision-free storage for a global sharing a callable name.
// The internal namespace is disjoint from source names and renamed locals.
pub fn global_rename(cname string) string {
	return '${internal_symbol_c_prefix}global_${cname}'
}

// is_reserved_word reports whether name needs a prefix to avoid a C reserved word.
pub fn is_reserved_word(name string) bool {
	return name in reserved_words || name in cpp_reserved_words
}

// PlainNameFilter holds one bit per reserved word, C++ reserved word and libc
// collision, indexed by a hash of the name.
@[heap]
struct PlainNameFilter {
mut:
	bits [64]u64
}

const plain_name_filter = new_plain_name_filter()

@[direct_array_access; inline]
fn plain_name_filter_bit(name string) u32 {
	mut hash := u32(2166136261)
	for i in 0 .. name.len {
		hash = (hash ^ u32(name[i])) * 16777619
	}
	return (hash ^ (hash >> 15)) & 4095
}

fn new_plain_name_filter() &PlainNameFilter {
	mut filter := &PlainNameFilter{}
	for name, _ in reserved_words {
		bit := plain_name_filter_bit(name)
		filter.bits[bit >> 6] |= u64(1) << (bit & 63)
	}
	for name, _ in cpp_reserved_words {
		bit := plain_name_filter_bit(name)
		filter.bits[bit >> 6] |= u64(1) << (bit & 63)
	}
	for name, _ in libc_collisions {
		bit := plain_name_filter_bit(name)
		filter.bits[bit >> 6] |= u64(1) << (bit & 63)
	}
	return filter
}

// plain_name_may_be_reserved is false only for a name that is neither a reserved
// word nor a libc collision; a clear filter bit proves that with one scan of the
// name instead of three table probes.
@[direct_array_access; inline]
pub fn plain_name_may_be_reserved(name string) bool {
	bit := plain_name_filter_bit(name)
	return plain_name_filter.bits[bit >> 6] & (u64(1) << (bit & 63)) != 0
}

// is_libc_collision reports whether name needs a prefix to avoid a libc symbol.
pub fn is_libc_collision(name string) bool {
	return name in libc_collisions
}

// type_name_part turns a C type or length expression into a fragment that is safe
// to embed inside a C identifier: `*` becomes `ptr` (so pointer payloads stay
// distinguishable), and every other character that is not a letter, digit, or `_`
// becomes `_`. This keeps const-expression fixed-array lengths (e.g. `segs + 1`)
// and pointer return types (`Foo*`) from producing invalid identifiers such as
// `Array_fixed_f32_segs_+_1` or `__v_thread_arr_wait_Foo*`.
pub fn type_name_part(s string) string {
	mut b := []u8{cap: s.len + 2}
	for i := 0; i < s.len; i++ {
		c := s[i]
		if c == `*` {
			b << `p`
			b << `t`
			b << `r`
		} else if (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`)
			|| (c >= `0` && c <= `9`) || c == `_` {
			b << c
		} else {
			b << `_`
		}
	}
	return b.bytestr()
}

// optional_payload_name keeps typed wrappers identical in callback signatures and definitions.
pub fn optional_payload_name(inner_ct string, is_result bool) string {
	safe_name := inner_ct.replace('*', 'ptr').replace(' ', '_')
	return if is_result { '__Vr_' + safe_name } else { '__Vo_' + safe_name }
}

// fn_ptr_type_name returns the stable C typedef name for an encoded function-pointer signature.
pub fn fn_ptr_type_name(encoded string) string {
	// Spell short signatures directly. Restrict the alphabet so the separators
	// cannot collide with characters in a type name or a nested signature.
	if encoded.len <= 48 && encoded.starts_with('fn_ptr:') {
		payload := encoded['fn_ptr:'.len..]
		mut simple := true
		for c in payload {
			if !c.is_alnum() && c !in [`|`, `,`, ` `] {
				simple = false
				break
			}
		}
		if simple && !payload.replace(', ', '').contains_any(', ') {
			return '_fn_ptr_' + payload.replace('|', '_args_').replace(', ', '_')
		}
	}
	mut hash := u64(1469598103934665603)
	for c in encoded.bytes() {
		hash = (hash ^ u64(c)) * u64(1099511628211)
	}
	return '_fn_ptr_${hash.hex()}'
}

// fn_ptr_encoded returns the internal `fn_ptr:ret|params` key of a function-pointer
// signature from the C spellings of its return type and parameter types. A part that
// is itself a `fn_ptr:` key is wrapped in parentheses (see fn_ptr_encoded_part), so
// its own `|` and `, ` separators cannot merge into the enclosing signature.
pub fn fn_ptr_encoded(ret string, params []string) string {
	mut sb := strings.new_builder(32)
	sb.write_string('fn_ptr:')
	sb.write_string(fn_ptr_encoded_part(ret))
	sb.write_u8(`|`)
	if params.len == 0 {
		sb.write_string('void')
	}
	for i, param in params {
		if i > 0 {
			sb.write_string(', ')
		}
		sb.write_string(fn_ptr_encoded_part(param))
	}
	return sb.str()
}

// fn_ptr_with_callconv preserves calling conventions in signature identities without changing ordinary keys.
pub fn fn_ptr_with_callconv(encoded string, callconv string) string {
	if callconv == '' || !encoded.starts_with('fn_ptr:') {
		return encoded
	}
	mut payload := encoded['fn_ptr:'.len..]
	if payload.starts_with('[') {
		payload = payload.all_after(']')
	}
	return 'fn_ptr:[${callconv}]${payload}'
}

// fn_ptr_callconv returns the calling convention stored in an encoded function-pointer signature.
pub fn fn_ptr_callconv(encoded string) string {
	if encoded.starts_with('fn_ptr:[') {
		return encoded['fn_ptr:['.len..].all_before(']')
	}
	return ''
}

// fn_ptr_encoded_part spells a return or parameter C type the way it is embedded in
// an enclosing `fn_ptr:ret|params` key. A nested `fn_ptr:` key is parenthesized:
// spliced in as is, `fn (int, fn (int, int) int)` and `fn (int, fn (int) int, int)`
// would both read `fn_ptr:void|i64, fn_ptr:i64|i64, i64`.
pub fn fn_ptr_encoded_part(ct string) string {
	if ct.starts_with('fn_ptr:') {
		return '(${ct})'
	}
	return ct
}

// fn_ptr_encoded_unwrap undoes fn_ptr_encoded_part for one return or parameter part.
pub fn fn_ptr_encoded_unwrap(part string) string {
	clean := part.trim_space()
	if clean.len > 2 && clean[0] == `(` && clean[clean.len - 1] == `)`
		&& clean[1..].starts_with('fn_ptr:') {
		return clean[1..clean.len - 1]
	}
	return clean
}

// fn_ptr_encoded_split splits a `fn_ptr:ret|params` key into its return type (with a
// nested `fn_ptr:` key unwrapped) and its raw parameter list (see fn_ptr_encoded_params).
// A key without a parameter list yields `void` parameters.
pub fn fn_ptr_encoded_split(encoded string) (string, string) {
	mut payload := if encoded.starts_with('fn_ptr:') { encoded['fn_ptr:'.len..] } else { encoded }
	if payload.starts_with('[') {
		payload = payload.all_after(']')
	}
	mut depth := 0
	for i in 0 .. payload.len {
		match payload[i] {
			`(` {
				depth++
			}
			`)` {
				depth--
			}
			`|` {
				if depth == 0 {
					return fn_ptr_encoded_unwrap(payload[..i]), payload[i + 1..]
				}
			}
			else {}
		}
	}
	return fn_ptr_encoded_unwrap(payload), 'void'
}

// fn_ptr_encoded_params splits the raw parameter list of a `fn_ptr:ret|params` key into
// its parameter C types, keeping each parenthesized nested `fn_ptr:` key in one piece
// and unwrapping it. A `void` (or empty) list yields no parameters.
pub fn fn_ptr_encoded_params(params string) []string {
	clean := params.trim_space()
	if clean.len == 0 || clean == 'void' {
		return []string{}
	}
	mut out := []string{}
	mut depth := 0
	mut start := 0
	for i in 0 .. clean.len {
		match clean[i] {
			`(` {
				depth++
			}
			`)` {
				depth--
			}
			`,` {
				if depth == 0 {
					out << fn_ptr_encoded_unwrap(clean[start..i])
					start = i + 1
				}
			}
			else {}
		}
	}
	out << fn_ptr_encoded_unwrap(clean[start..])
	return out
}
