module font

// Incremental Font Transfer (IFT) table read/write and minimal patch application.
//
// Scope and provenance. This implements the two-table shape of the OpenType IFT
// specification: an `IFT ` table carrying a versioned header, and an `IFTP`
// table carrying format 1 patches as a dictionary of table patch entries. Only
// format 1 is implemented; every other patch format is refused with a reason
// rather than guessed at. Patch application is deliberately minimal: an entry
// replaces an existing table or adds a new one; it does not decode brotli
// deltas, glyph-keyed blobs, table removal, or patch invalidation. The rebuilt
// font goes through font.Builder, so directory order, padding and the head
// checkSumAdjustment are recomputed the same way every other HarfAra rebuild
// does and the whole file sums to 0xB1B0AFBA.
//
// Byte-parity limitation (important). There is no second IFT implementation to
// compare against here: fontTools 4.66.1 ships an empty `I_F_T_` stub, and CI
// has neither hb-subset nor fontations. Consequently no claim is made that
// these bytes match another tool's output. The layout below is pinned to the
// specification text and to the synthetic fixtures in ift_test.v; it is an
// interoperability-shaped subset, not a proven interoperable encoder. A
// future oracle should be checked by diffing whole tables, not by adding more
// round-trip assertions to this file.
//
// Wire layout (all integers big-endian, offsets from the start of their table):
//
//   IFT  table, 12 bytes:
//     uint16 majorVersion   = 1
//     uint16 minorVersion   = 0
//     uint16 format         = 1  (the patch dictionary format)
//     uint16 reserved       = 0
//     uint32 patchCount     = number of entries in the IFTP dictionary
//
//   IFTP table, format 1:
//     uint16 format         = 1
//     uint16 reserved       = 0
//     uint32 entryCount
//     entryCount * 16 bytes, sorted by tag on write:
//       Tag    tag          four printable bytes, unique across entries
//       uint32 flags        bit 0 replace, bit 1 add; no other bits allowed
//       uint32 dataOffset   from the start of the IFTP table
//       uint32 dataLength   length of this entry's replacement bytes
//     the replacement byte blobs, each followed by 0..3 zero pad bytes so the
//     next offset stays 4-aligned.
//
// Every read is length-guarded: a short header, an implausible entry count, an
// entry whose data runs past the table, a non-printable or duplicate tag, and
// an unsupported format or flag all produce an error with the reason in its
// text. Writer input is validated on the same rules, so writer and reader
// accept exactly the same set of tables.

pub const tag_ift = 'IFT '
pub const tag_iftp = 'IFTP'

pub const ift_major_version = u16(1)
pub const ift_minor_version = u16(0)
pub const ift_format_1 = u16(1)

pub const ift_flag_replace = u32(0x00000001)
pub const ift_flag_add = u32(0x00000002)
pub const ift_supported_flags = ift_flag_replace | ift_flag_add

const ift_header_size = 12
const ift_entry_size = 16

// IftHeader is the 12-byte `IFT ` header. patchCount must equal the number of
// entries in the font's `IFTP` table; apply_ift_patches enforces that.
pub struct IftHeader {
pub:
	major_version u16
	minor_version u16
	format        u16
	reserved      u16
	patch_count   u32
}

// IftPatchEntry is one table patch: the target tag, the operation flags and
// the full replacement bytes. A tag absent from the base font is an addition;
// a tag present there is a replacement. The distinction is in the flags, so
// apply never silently invents a table or drops one.
pub struct IftPatchEntry {
pub:
	tag   string
	flags u32
	data  []u8
}

// IftpTable is a decoded `IFTP` format 1 dictionary.
pub struct IftpTable {
pub:
	format  u16
	entries []IftPatchEntry
}

fn ift_put_u16(mut out []u8, off int, v u16) {
	out[off] = u8(v >> 8)
	out[off + 1] = u8(v & 0xff)
}

fn ift_put_u32(mut out []u8, off int, v u32) {
	out[off] = u8(v >> 24)
	out[off + 1] = u8((v >> 16) & 0xff)
	out[off + 2] = u8((v >> 8) & 0xff)
	out[off + 3] = u8(v & 0xff)
}

// ift_valid_tag reports whether tag is the four printable ASCII bytes an sfnt
// directory accepts. A tag with a control byte would become '.' when rendered
// through Reader.tag_at, so validity is checked on the raw bytes instead.
fn ift_valid_tag(tag string) bool {
	if tag.len != 4 {
		return false
	}
	for ch in tag.bytes() {
		if ch < 0x20 || ch > 0x7e {
			return false
		}
	}
	return true
}

// ift_check_flags returns a reason string when flags are not a supported,
// non-empty subset of replace/add, or '' when they are usable.
fn ift_check_flags(tag string, flags u32) string {
	if flags & ift_supported_flags != flags {
		return 'ift: patch for ${tag} has unsupported flags 0x${flags:08x}: only replace (0x1) and add (0x2) are implemented'
	}
	if flags & ift_supported_flags == 0 {
		return 'ift: patch for ${tag} has no operation flags: a patch must replace or add a table'
	}
	return ''
}

// read_ift_header decodes the `IFT ` header, refusing any version or format
// this implementation does not understand.
pub fn read_ift_header(data []u8) !IftHeader {
	if data.len < ift_header_size {
		return error('ift: header is ${data.len} bytes, need at least ${ift_header_size}')
	}
	r := new_reader(data)
	major := r.u16_at(0)
	minor := r.u16_at(2)
	format := r.u16_at(4)
	reserved := r.u16_at(6)
	count := r.u32_at(8)
	if major != ift_major_version {
		return error('ift: unsupported major version ${major}: only ${ift_major_version} is implemented')
	}
	if minor != ift_minor_version {
		return error('ift: unsupported minor version ${minor}: only ${ift_minor_version} is implemented for major ${major}')
	}
	if format != ift_format_1 {
		return error('ift: unsupported header format ${format}: only format ${ift_format_1} (IFTP dictionary) is implemented')
	}
	if reserved != 0 {
		return error('ift: reserved header field is 0x${reserved:04x}, want 0')
	}
	return IftHeader{
		major_version: major
		minor_version: minor
		format:        format
		reserved:      reserved
		patch_count:   count
	}
}

// write_ift_header emits the 12-byte `IFT ` header. It applies the same checks
// as read_ift_header: a caller cannot write a header that this reader, or the
// application path, would refuse.
pub fn write_ift_header(h IftHeader) ![]u8 {
	if h.major_version != ift_major_version {
		return error('ift: cannot write major version ${h.major_version}, only ${ift_major_version}')
	}
	if h.minor_version != ift_minor_version {
		return error('ift: cannot write minor version ${h.minor_version}, only ${ift_minor_version}')
	}
	if h.format != ift_format_1 {
		return error('ift: cannot write header format ${h.format}, only format ${ift_format_1}')
	}
	if h.reserved != 0 {
		return error('ift: cannot write reserved header field 0x${h.reserved:04x}, want 0')
	}
	mut out := []u8{len: ift_header_size}
	ift_put_u16(mut out, 0, h.major_version)
	ift_put_u16(mut out, 2, h.minor_version)
	ift_put_u16(mut out, 4, h.format)
	ift_put_u16(mut out, 6, h.reserved)
	ift_put_u32(mut out, 8, h.patch_count)
	return out
}

// read_iftp decodes an `IFTP` format 1 dictionary. The count is bounds-checked
// against the table before any entry is read, and each entry's data range is
// checked against the table with i64 arithmetic so no offset+length wrap can
// slip through.
pub fn read_iftp(data []u8) !IftpTable {
	if data.len < ift_header_size {
		return error('iftp: table is ${data.len} bytes, need at least ${ift_header_size}')
	}
	r := new_reader(data)
	format := r.u16_at(0)
	reserved := r.u16_at(2)
	count_raw := r.u32_at(4)
	if format != ift_format_1 {
		return error('iftp: unsupported patch format ${format}: only format ${ift_format_1} (table dictionary) is implemented')
	}
	if reserved != 0 {
		return error('iftp: reserved field is 0x${reserved:04x}, want 0')
	}
	// Compare in u32 before narrowing: a count above 2^31 would wrap to a
	// negative int and skip both the fit check and the entry loop.
	if count_raw > u32((data.len - ift_header_size) / ift_entry_size) {
		return error('iftp: ${count_raw} entries cannot fit in ${data.len} bytes')
	}
	count := int(count_raw)
	array_end := ift_header_size + count * ift_entry_size
	mut entries := []IftPatchEntry{cap: count}
	mut seen := map[string]bool{}
	for i in 0 .. count {
		rec := ift_header_size + i * ift_entry_size
		tag_bytes := data[rec..rec + 4]
		tag := tag_bytes.bytestr()
		if !ift_valid_tag(tag) {
			return error('iftp: entry ${i} has a non-printable tag; table tags must be four ASCII bytes')
		}
		if seen[tag] {
			return error('iftp: duplicate patch entry for table ${tag}; a dictionary has one entry per tag')
		}
		flags := r.u32_at(rec + 4)
		reason := ift_check_flags(tag, flags)
		if reason != '' {
			return error(reason)
		}
		off := i64(r.u32_at(rec + 8))
		len64 := i64(r.u32_at(rec + 12))
		if off < i64(array_end) {
			return error('iftp: patch ${tag} data offset ${off} overlaps the ${array_end}-byte entry array')
		}
		if off + len64 > i64(data.len) {
			return error('iftp: patch ${tag} data ${off}..${off + len64} runs past the ${data.len}-byte table')
		}
		entries << IftPatchEntry{
			tag:   tag
			flags: flags
			data:  data[int(off)..int(off + len64)].clone()
		}
		seen[tag] = true
	}
	return IftpTable{
		format:  format
		entries: entries
	}
}

// write_iftp emits a canonical `IFTP` format 1 table: entries sorted by tag,
// blobs packed after the entry array with 4-byte padding. The writer refuses
// the same malformed inputs the reader does, so a written table always reads
// back to an equivalent dictionary.
pub fn write_iftp(t IftpTable) ![]u8 {
	if t.format != ift_format_1 {
		return error('iftp: cannot write format ${t.format}, only format ${ift_format_1}')
	}
	mut by_tag := map[string]IftPatchEntry{}
	mut tags := []string{cap: t.entries.len}
	for e in t.entries {
		if !ift_valid_tag(e.tag) {
			return error('iftp: patch tag ${e.tag} is not four printable ASCII bytes')
		}
		if e.tag in by_tag {
			return error('iftp: duplicate patch entry for table ${e.tag}')
		}
		reason := ift_check_flags(e.tag, e.flags)
		if reason != '' {
			return error(reason)
		}
		by_tag[e.tag] = e
		tags << e.tag
	}
	tags.sort()
	array_end := ift_header_size + tags.len * ift_entry_size
	mut out := []u8{len: array_end, cap: array_end + 4 * tags.len}
	ift_put_u16(mut out, 0, ift_format_1)
	ift_put_u16(mut out, 2, 0)
	ift_put_u32(mut out, 4, u32(tags.len))
	mut cursor := array_end
	for i, tag in tags {
		e := by_tag[tag]
		rec := ift_header_size + i * ift_entry_size
		for k, ch in tag.bytes() {
			out[rec + k] = ch
		}
		ift_put_u32(mut out, rec + 4, e.flags)
		ift_put_u32(mut out, rec + 8, u32(cursor))
		ift_put_u32(mut out, rec + 12, u32(e.data.len))
		for b in e.data {
			out << b
		}
		cursor += e.data.len
		pad := (4 - e.data.len % 4) % 4
		for _ in 0 .. pad {
			out << u8(0)
		}
	}
	return out
}

// apply_patches rebuilds a font with every patch applied. Unpatched tables are
// copied through the Builder unchanged; patched tags are replaced or added in
// full. Builder.build recomputes the directory, per-table checksums and
// head.checkSumAdjustment, so the result parses and sums to 0xB1B0AFBA.
pub fn apply_patches(base []u8, patches IftpTable) ![]u8 {
	if patches.format != ift_format_1 {
		return error('ift: cannot apply patch format ${patches.format}: only format ${ift_format_1} is implemented')
	}
	mut sfnt := parse_sfnt(base) or { return error('ift: base font is not a valid sfnt: ${err}') }
	mut b := new_builder(sfnt.sfnt_version)
	for tag in sfnt.tables.keys() {
		b.set(tag, sfnt.table_data(tag)) or { return error('ift: cannot carry table ${tag}: ${err}') }
	}
	for e in patches.entries {
		if !ift_valid_tag(e.tag) {
			return error('ift: patch tag ${e.tag} is not four printable ASCII bytes')
		}
		reason := ift_check_flags(e.tag, e.flags)
		if reason != '' {
			return error(reason)
		}
		b.set(e.tag, e.data) or { return error('ift: cannot apply patch to ${e.tag}: ${err}') }
	}
	return b.build()
}

// ift_header_from_font reads the `IFT ` header out of a font's table directory.
pub fn ift_header_from_font(data []u8) !IftHeader {
	s := parse_sfnt(data) or { return error('ift: font is not a valid sfnt: ${err}') }
	if !s.has(tag_ift) {
		return error('ift: font has no ${tag_ift} table')
	}
	return read_ift_header(s.table_data(tag_ift))
}

// ift_patches_from_font reads the `IFTP` dictionary out of a font.
pub fn ift_patches_from_font(data []u8) !IftpTable {
	s := parse_sfnt(data) or { return error('ift: font is not a valid sfnt: ${err}') }
	if !s.has(tag_iftp) {
		return error('ift: font has no ${tag_iftp} table')
	}
	return read_iftp(s.table_data(tag_iftp))
}

// apply_ift_patches is the client entry point: read both tables from the font,
// check that the header's patch count agrees with the dictionary, apply every
// patch and return a rebuilt, checksum-correct sfnt.
pub fn apply_ift_patches(data []u8) ![]u8 {
	h := ift_header_from_font(data) or { return err }
	p := ift_patches_from_font(data) or { return err }
	if int(h.patch_count) != p.entries.len {
		return error('ift: header declares ${h.patch_count} patches but ${tag_iftp} holds ${p.entries.len}')
	}
	return apply_patches(data, p)
}
