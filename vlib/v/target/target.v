module target

import os

// DataModel describes the C data model of a target: the widths in bytes of
// pointers, long and int, and whether plain char is signed.
pub struct DataModel {
pub mut:
	pointer     int
	long        int
	int         int
	char_signed bool
}

// TargetSpec is a target manifest, schema v1. It describes a platform as data:
// OS, architecture, data model, libc mode, entry point, linker script, file
// families and backend name. A manifest is data only; it cannot execute code.
pub struct TargetSpec {
pub mut:
	schema     int
	name       string
	os         string
	family     string
	arch       string
	triple     string
	aliases    []string
	data_model DataModel
	endian     string
	float_abi  string
	libc       string
	// threads defaults to true, as in schema v1. A struct default is what
	// distinguishes an omitted field from an explicit `false`.
	threads       bool = true
	object_format string
	entry         string
	linker_script string
	platform_dir  string
	backend       string
	profile       string
	preludes      []string
	defines       []string
	suffixes      []string
}

// decode parses a target manifest in JSON. It applies no defaults and does not
// validate the result; call validate and with_defaults for that.
//
// The reader is small and non-generic on purpose: the compiler self-build does
// not instantiate generic library functions, so the generic json2 module cannot
// be used inside the compiler.
pub fn decode(text string) !TargetSpec {
	mut reader := JsonReader{ text: text }
	reader.expect(`{`)!
	mut spec := TargetSpec{}
	reader.skip_ws()
	if reader.pos < reader.text.len && reader.text[reader.pos] == `}` {
		reader.pos++
	} else {
		for {
			key := reader.parse_string()!
			reader.expect(`:`)!
			match key {
				'schema' { spec.schema = reader.parse_int()! }
				'name' { spec.name = reader.parse_string()! }
				'os' { spec.os = reader.parse_string()! }
				'family' { spec.family = reader.parse_string()! }
				'arch' { spec.arch = reader.parse_string()! }
				'triple' { spec.triple = reader.parse_string()! }
				'aliases' { spec.aliases = reader.parse_string_array()! }
				'data_model' { spec.data_model = reader.parse_data_model()! }
				'endian' { spec.endian = reader.parse_string()! }
				'float_abi' { spec.float_abi = reader.parse_string()! }
				'libc' { spec.libc = reader.parse_string()! }
				'threads' { spec.threads = reader.parse_bool()! }
				'object_format' { spec.object_format = reader.parse_string()! }
				'entry' { spec.entry = reader.parse_string()! }
				'linker_script' { spec.linker_script = reader.parse_string()! }
				'platform_dir' { spec.platform_dir = reader.parse_string()! }
				'backend' { spec.backend = reader.parse_string()! }
				'profile' { spec.profile = reader.parse_string()! }
				'preludes' { spec.preludes = reader.parse_string_array()! }
				'defines' { spec.defines = reader.parse_string_array()! }
				'suffixes' { spec.suffixes = reader.parse_string_array()! }
				// Unknown keys are ignored in this phase; a schema bump handles
				// forward compatibility.
				else { reader.skip_value()! }
			}
			reader.skip_ws()
			if reader.pos >= reader.text.len {
				return reader.error('unterminated target manifest')
			}
			delimiter := reader.text[reader.pos]
			reader.pos++
			if delimiter == `}` {
				break
			}
			if delimiter != `,` {
				return reader.error('expected `,` or `}` after `${key}`')
			}
		}
	}
	reader.skip_ws()
	if reader.pos != reader.text.len {
		return reader.error('unexpected content after the target manifest')
	}
	return spec
}

// validate reports the schema v1 violations of a manifest, one readable message
// per problem. `base_dir` is the directory the manifest was read from: its
// relative paths must stay inside that directory.
pub fn (t &TargetSpec) validate(base_dir string) []string {
	mut problems := []string{}
	if t.schema != 1 {
		problems << 'schema must be 1, got ${t.schema}'
	}
	if t.name.trim_space() == '' {
		problems << 'name must not be empty'
	}
	if t.os.trim_space() == '' {
		problems << 'os must not be empty'
	}
	if t.arch.trim_space() == '' {
		problems << 'arch must not be empty'
	}
	if t.endian != '' && t.endian !in ['little', 'big'] {
		problems << 'endian must be `little` or `big`, got `${t.endian}`'
	}
	if t.float_abi != '' && t.float_abi !in ['hard', 'soft', 'softfp'] {
		problems << 'float_abi must be `hard`, `soft` or `softfp`, got `${t.float_abi}`'
	}
	if t.libc != '' && t.libc !in ['hosted', 'none', 'custom'] {
		problems << 'libc must be `hosted`, `none` or `custom`, got `${t.libc}`'
	}
	if t.object_format != '' && t.object_format !in ['elf', 'macho', 'coff', 'raw'] {
		problems << 'object_format must be `elf`, `macho`, `coff` or `raw`, got `${t.object_format}`'
	}
	dm := t.data_model
	if !data_model_is_unset(dm) {
		if dm.pointer <= 0 {
			problems << 'data_model.pointer must be greater than 0, got ${dm.pointer}'
		}
		if dm.long <= 0 {
			problems << 'data_model.long must be greater than 0, got ${dm.long}'
		}
		if dm.int <= 0 {
			problems << 'data_model.int must be greater than 0, got ${dm.int}'
		}
	}
	for path_field in [ManifestPath{'linker_script', t.linker_script},
		ManifestPath{'platform_dir', t.platform_dir}] {
		if problem := validate_manifest_path(base_dir, path_field.field, path_field.value) {
			problems << problem
		}
	}
	for prelude in t.preludes {
		if problem := validate_manifest_path(base_dir, 'preludes', prelude) {
			problems << problem
		}
	}
	return problems
}

// with_defaults returns a copy of the manifest with the schema v1 defaults
// applied. `host` supplies the values that default to the host: architecture,
// data model, and the widths a partial data model leaves unset.
//
// `char_signed` has no unset sentinel distinct from `false`, so it is inherited
// from the host only when the whole data model is omitted.
pub fn (t &TargetSpec) with_defaults(host TargetSpec) TargetSpec {
	family := if t.family == '' { t.os } else { t.family }
	arch := if t.arch == '' { host.arch } else { t.arch }
	triple := if t.triple == '' { target_triple(arch, t.os) } else { t.triple }
	mut data_model := t.data_model
	if data_model_is_unset(t.data_model) {
		data_model = host.data_model
	} else {
		if data_model.pointer == 0 {
			data_model.pointer = host.data_model.pointer
		}
		if data_model.long == 0 {
			data_model.long = host.data_model.long
		}
		if data_model.int == 0 {
			data_model.int = host.data_model.int
		}
	}
	return TargetSpec{
		schema:        t.schema
		name:          t.name
		os:            t.os
		family:        family
		arch:          arch
		triple:        triple
		aliases:       t.aliases
		data_model:    data_model
		endian:        if t.endian == '' { 'little' } else { t.endian }
		float_abi:     if t.float_abi == '' { 'hard' } else { t.float_abi }
		libc:          if t.libc == '' { 'hosted' } else { t.libc }
		threads:       t.threads
		object_format: if t.object_format == '' { 'elf' } else { t.object_format }
		entry:         if t.entry == '' { 'main' } else { t.entry }
		linker_script: t.linker_script
		platform_dir:  t.platform_dir
		backend:       if t.backend == '' { 'c' } else { t.backend }
		profile:       t.profile
		preludes:      t.preludes
		defines:       t.defines
		suffixes:      t.suffixes
	}
}

// to_json renders the specification as JSON, for `-dump-target`.
pub fn (t &TargetSpec) to_json() string {
	fields := [
		JsonField{'schema', '${t.schema}'},
		JsonField{'name', json_quote(t.name)},
		JsonField{'os', json_quote(t.os)},
		JsonField{'family', json_quote(t.family)},
		JsonField{'arch', json_quote(t.arch)},
		JsonField{'triple', json_quote(t.triple)},
		JsonField{'aliases', json_quote_array(t.aliases)},
		JsonField{'data_model', t.data_model.to_json()},
		JsonField{'endian', json_quote(t.endian)},
		JsonField{'float_abi', json_quote(t.float_abi)},
		JsonField{'libc', json_quote(t.libc)},
		JsonField{'threads', '${t.threads}'},
		JsonField{'object_format', json_quote(t.object_format)},
		JsonField{'entry', json_quote(t.entry)},
		JsonField{'linker_script', json_quote(t.linker_script)},
		JsonField{'platform_dir', json_quote(t.platform_dir)},
		JsonField{'backend', json_quote(t.backend)},
		JsonField{'profile', json_quote(t.profile)},
		JsonField{'preludes', json_quote_array(t.preludes)},
		JsonField{'defines', json_quote_array(t.defines)},
		JsonField{'suffixes', json_quote_array(t.suffixes)},
	]
	mut lines := []string{cap: fields.len}
	for field in fields {
		lines << '  ${json_quote(field.key)}: ${field.value}'
	}
	return '{\n${lines.join(',\n')}\n}'
}

// to_json renders the data model as JSON.
fn (dm DataModel) to_json() string {
	return '{ "pointer": ${dm.pointer}, "long": ${dm.long}, "int": ${dm.int}, "char_signed": ${dm.char_signed} }'
}

struct JsonField {
	key   string
	value string
}

struct ManifestPath {
	field string
	value string
}

// data_model_is_unset reports whether no data model field was given, so the
// whole model inherits from the host.
fn data_model_is_unset(dm DataModel) bool {
	return dm.pointer == 0 && dm.long == 0 && dm.int == 0 && !dm.char_signed
}

// target_triple derives a triple from the architecture and OS names. Toolchain
// selection, which owns canonical triples, is tracked in vlang/v#32356.
fn target_triple(arch string, os_name string) string {
	if arch == '' || os_name == '' {
		return ''
	}
	return '${arch}-${os_name}'
}

// validate_manifest_path checks that a manifest path is relative and stays
// inside the manifest directory once resolved against it.
fn validate_manifest_path(base_dir string, field string, value string) ?string {
	if value == '' {
		return none
	}
	if os.is_abs_path(value) {
		return '`${field}` must be relative to the manifest directory, got absolute path `${value}`'
	}
	base := os.norm_path(base_dir)
	resolved := os.norm_path(os.join_path(base, value))
	relative := os.path_rel(base, resolved) or {
		return '`${field}` path `${value}` escapes the manifest directory'
	}
	if relative == '..' || relative.starts_with('..${os.path_separator}') {
		return '`${field}` path `${value}` escapes the manifest directory'
	}
	return none
}

// json_quote writes a JSON string, escaping quotes, backslashes and control
// characters. Valid UTF-8 is kept as it is.
fn json_quote(value string) string {
	mut out := []u8{cap: value.len}
	out << `"`
	for c in value.bytes() {
		if c == `"` {
			out << '\\"'.bytes()
		} else if c == `\\` {
			out << '\\\\'.bytes()
		} else if c == 8 {
			out << '\\b'.bytes()
		} else if c == 9 {
			out << '\\t'.bytes()
		} else if c == 10 {
			out << '\\n'.bytes()
		} else if c == 12 {
			out << '\\f'.bytes()
		} else if c == 13 {
			out << '\\r'.bytes()
		} else if c < 0x20 {
			out << '\\u00${hex_digit(c >> 4).ascii_str()}${hex_digit(c & 0xF).ascii_str()}'.bytes()
		} else {
			out << c
		}
	}
	out << `"`
	return out.bytestr()
}

// json_quote_array writes a JSON array of strings.
fn json_quote_array(values []string) string {
	if values.len == 0 {
		return '[]'
	}
	return '[' + values.map(json_quote(it)).join(', ') + ']'
}

// hex_digit returns the lowercase hexadecimal digit for the low four bits of a value.
fn hex_digit(value u8) u8 {
	return '0123456789abcdef'[value & 0xF]
}

// JsonReader reads the subset of JSON that a target manifest uses. It keeps the
// byte offset so every error can name a line and column.
struct JsonReader {
	text string
mut:
	pos int
}

// error returns a parse error that names the current line and column.
fn (r &JsonReader) error(message string) IError {
	return r.error_at(message, r.pos)
}

// error_at returns a parse error that names the line and column of a byte offset.
fn (r &JsonReader) error_at(message string, pos int) IError {
	mut line := 0
	mut line_start := 0
	limit := if pos < r.text.len { pos } else { r.text.len }
	for i in 0 .. limit {
		if r.text[i] == `\n` {
			line++
			line_start = i + 1
		}
	}
	return error('${message} at line ${i64(line) + 1}, column ${i64(limit) - line_start + 1}')
}

// skip_ws consumes JSON whitespace: space, tab, line feed and carriage return.
fn (mut r JsonReader) skip_ws() {
	for r.pos < r.text.len {
		c := r.text[r.pos]
		if c != ` ` && c != `\t` && c != `\n` && c != `\r` {
			break
		}
		r.pos++
	}
}

// expect consumes the next non-whitespace byte, which must be `ch`.
fn (mut r JsonReader) expect(ch u8) ! {
	r.skip_ws()
	if r.pos >= r.text.len || r.text[r.pos] != ch {
		return r.error('expected `${ch.ascii_str()}`')
	}
	r.pos++
}

// parse_string reads a JSON string, decoding its escapes.
fn (mut r JsonReader) parse_string() !string {
	r.skip_ws()
	if r.pos >= r.text.len || r.text[r.pos] != `"` {
		return r.error('expected a string')
	}
	r.pos++
	mut out := []u8{}
	for r.pos < r.text.len {
		c := r.text[r.pos]
		r.pos++
		if c == `"` {
			return out.bytestr()
		}
		if c != `\\` {
			if c < 0x20 {
				return r.error('unescaped control character in string')
			}
			out << c
			continue
		}
		if r.pos >= r.text.len {
			return r.error('unterminated string escape')
		}
		escaped := r.text[r.pos]
		r.pos++
		match escaped {
			`"`, `\\`, `/` { out << escaped }
			`b` { out << 8 }
			`f` { out << 12 }
			`n` { out << 10 }
			`r` { out << 13 }
			`t` { out << 9 }
			`u` {
				mut code := r.hex4()!
				r.pos += 4
				if code >= 0xD800 && code <= 0xDBFF && r.pos < r.text.len - 1
					&& r.text[r.pos] == `\\` && r.text[r.pos + 1] == `u` {
					// A high surrogate is completed by the low surrogate after it.
					r.pos += 2
					low := r.hex4()!
					r.pos += 4
					if low >= 0xDC00 && low <= 0xDFFF {
						code = 0x10000 + ((code - 0xD800) << 10) + (low - 0xDC00)
					}
				}
				out << rune(int(code)).bytes()
			}
			else {
				return r.error('invalid escape `\\${escaped.ascii_str()}`')
			}
		}
	}
	return r.error('unterminated string')
}

// hex4 returns the value of the four hexadecimal digits of a `\u` escape at the current
// position, without consuming them.
fn (r &JsonReader) hex4() !u32 {
	if r.pos < 0 || r.pos > r.text.len || r.text.len - r.pos < 4 {
		return r.error('incomplete unicode escape')
	}
	mut value := u32(0)
	for i in 0 .. 4 {
		c := r.text[r.pos + i]
		digit := match c {
			`0`...`9` { c - `0` }
			`a`...`f` { c - `a` + 10 }
			`A`...`F` { c - `A` + 10 }
			else {
				return r.error_at('invalid unicode escape digit `${c.ascii_str()}`', r.pos + i + 1)
			}
		}
		value = (value << 4) | digit
	}
	return value
}

// parse_int reads a JSON integer. Manifest integer fields have no fraction or
// exponent.
fn (mut r JsonReader) parse_int() !int {
	r.skip_ws()
	start := r.pos
	if r.pos < r.text.len && r.text[r.pos] == `-` {
		r.pos++
	}
	digit_start := r.pos
	for r.pos < r.text.len && r.text[r.pos].is_digit() {
		r.pos++
	}
	if r.pos == digit_start {
		return r.error('expected an integer')
	}
	if r.pos < r.text.len && (r.text[r.pos] == `.` || r.text[r.pos] == `e` || r.text[r.pos] == `E`) {
		return r.error('expected an integer')
	}
	return r.text[start..r.pos].int()
}

// parse_bool reads `true` or `false`.
fn (mut r JsonReader) parse_bool() !bool {
	r.skip_ws()
	rest := if r.pos < r.text.len { r.text[r.pos..] } else { '' }
	if rest.starts_with('true') {
		r.pos += 4
		return true
	}
	if rest.starts_with('false') {
		r.pos += 5
		return false
	}
	return r.error('expected `true` or `false`')
}

// parse_string_array reads a JSON array of strings.
fn (mut r JsonReader) parse_string_array() ![]string {
	r.expect(`[`)!
	mut values := []string{}
	r.skip_ws()
	if r.pos < r.text.len && r.text[r.pos] == `]` {
		r.pos++
		return values
	}
	for {
		values << r.parse_string()!
		r.skip_ws()
		if r.pos >= r.text.len {
			return r.error('unterminated array')
		}
		delimiter := r.text[r.pos]
		r.pos++
		if delimiter == `]` {
			return values
		}
		if delimiter != `,` {
			return r.error('expected `,` or `]` in array')
		}
	}
}

// parse_data_model reads the nested data_model object.
fn (mut r JsonReader) parse_data_model() !DataModel {
	r.expect(`{`)!
	mut model := DataModel{}
	r.skip_ws()
	if r.pos < r.text.len && r.text[r.pos] == `}` {
		r.pos++
		return model
	}
	for {
		key := r.parse_string()!
		r.expect(`:`)!
		match key {
			'pointer' { model.pointer = r.parse_int()! }
			'long' { model.long = r.parse_int()! }
			'int' { model.int = r.parse_int()! }
			'char_signed' { model.char_signed = r.parse_bool()! }
			else { r.skip_value()! }
		}
		r.skip_ws()
		if r.pos >= r.text.len {
			return r.error('unterminated data_model object')
		}
		delimiter := r.text[r.pos]
		r.pos++
		if delimiter == `}` {
			return model
		}
		if delimiter != `,` {
			return r.error('expected `,` or `}` in data_model')
		}
	}
}

// skip_value consumes one JSON value of any shape, for keys this schema does
// not read.
fn (mut r JsonReader) skip_value() ! {
	r.skip_ws()
	if r.pos >= r.text.len {
		return r.error('expected a value')
	}
	mut depth := 0
	mut in_string := false
	mut consumed_scalar := false
	for r.pos < r.text.len {
		c := r.text[r.pos]
		if in_string {
			r.pos++
			if c == `\\` && r.pos < r.text.len {
				r.pos++
			} else if c == `"` {
				in_string = false
				if depth == 0 {
					return
				}
			}
			continue
		}
		if c == `"` {
			in_string = true
			r.pos++
		} else if c == `{` || c == `[` {
			depth++
			r.pos++
		} else if c == `}` || c == `]` {
			if depth <= 0 {
				return
			}
			depth--
			r.pos++
			if depth == 0 {
				return
			}
		} else if c == `,` || c == ` ` || c == `\t` || c == `\n` || c == `\r` {
			if depth == 0 && consumed_scalar {
				return
			}
			r.pos++
		} else {
			consumed_scalar = true
			r.pos++
		}
	}
	if depth != 0 || in_string {
		return r.error('unterminated value')
	}
}
