module device

// Only a selected expression requests file I/O. The byte span is relative
// to its own source file unless the path starts with @VEXEROOT/.
struct EmbedPath {
	start u32
	len   u32
	root  bool
}

fn embed_path(src []u8, tokens []Token, i u32) EmbedPath {
	if tokens[i].kind != `$` || !spelling(src, tokens[i + 1], 'embed_file')
		|| tokens[i + 2].kind != `(` || tokens[i + 3].kind != u32(Kind.string_lit)
		|| tokens[i + 4].kind != `)` || tokens[i + 5].kind != `.`
		|| !spelling(src, tokens[i + 6], 'to_string') || tokens[i + 7].kind != `(`
		|| tokens[i + 8].kind != `)` {
		return EmbedPath{0, 0, false}
	}
	t := tokens[i + 3]
	mut start := t.start + 1
	stop := t.end - 1
	if src[t.start] == `r` { start++ }
	root := start + 10 <= stop && src[start] == `@` && src[start + 9] == `/`
		&& spelling(src, Token{start + 1, start + 9, u32(Kind.name)}, 'VEXEROOT')
	if root { start += 10 }
	if start >= stop || src[start] == `/` || src[start] == `@` { return EmbedPath{0, 0, false} }
	mut j := start
	for j < stop {
		if src[j] == 0 || src[j] == 92 || src[j] == `$` || src[j] == 10 || src[j] == 13 {
			return EmbedPath{0, 0, false}
		}
		j++
	}
	return EmbedPath{start, stop - start, root}
}

// After the source offsets and module ids come a record count, payload
// word count, pairs of (path position, word offset), and padded strings.
// Source positions remain stable across import and embed requests.
const embed_request = u32(24)
const invalid_embed = u32(25)

fn embed_offset(files []u32, count u32, pos u32) u32 {
	base := 2 * count + 1
	mut j := u32(0)
	for j < files[base] {
		at := base + 2 + 2 * j
		if files[at] == pos { return files[at + 1] }
		j++
	}
	return 0xffffffff
}

// The final dispatch copies disjoint words into the tail of __text.
// These bytes are never interpreted as source tokens or instructions.
fn write_embeds(files []u32, count u32, mut output []u32, end u32, id u32, workers u32) {
	base := 2 * count + 1
	words := files[base + 1]
	data := base + 2 + 2 * files[base]
	mut j := id
	for j < words {
		output[end - words + j] = files[data + j]
		j += workers
	}
}

// Two fixups use the low 23 bits for an offset into at most 32 MiB.
// ADR alone cannot reach a payload more than 1 MiB away.
const embed_low = u32(0xfc000000)
const embed_high = u32(0xfd000000)

fn embed_address(mut a ArrayCode, offset u32) {
	put(mut a, 0x10000000) // adr x0, .
	put(mut a, embed_low | offset)
	put(mut a, embed_high | offset)
	put(mut a, 0x8b29c000) // add x0, x0, w9, sxtw
	put(mut a, push)
}

fn embed_fixup(op u32, pc u32, base u32) u32 {
	target := base + (op & 0xffffff)
	if (op & 0xff000000) == embed_high {
		return 0x72a00009 | (((target - pc + 2) >> 14) << 5)
	}
	return 0x52800009 | (((target - pc + 1) & 0x3fff) << 7)
}
