module crdt

import strings

// TextCRDT is a collaborative text sequence CRDT built on RGA[rune]. Positions
// and lengths are rune indices, so edits never split a UTF-8 code point.
// Concurrent insertions at the same position are ordered deterministically by
// replica identity and logical clock, and deletions keep tombstones so they
// survive merges and stay valid anchors for concurrent insertions.
pub struct TextCRDT {
mut:
	rga RGA[rune]
}

// new_text_crdt creates a new empty TextCRDT with a randomly generated replica identity.
pub fn new_text_crdt() TextCRDT {
	return TextCRDT{
		rga: new_rga[rune]()
	}
}

// new_text_crdt_with_id creates a new empty TextCRDT with the given replica identity.
pub fn new_text_crdt_with_id(id string) TextCRDT {
	return TextCRDT{
		rga: new_rga_with_id[rune](id)
	}
}

// id returns the replica identity of this TextCRDT.
pub fn (t &TextCRDT) id() string {
	return t.rga.id()
}

// len returns the number of runes in the text.
pub fn (t &TextCRDT) len() int {
	return t.rga.len()
}

// is_empty reports whether the text contains no runes.
pub fn (t &TextCRDT) is_empty() bool {
	return t.rga.is_empty()
}

// to_string returns the current text as a contiguous UTF-8 string.
pub fn (t &TextCRDT) to_string() string {
	runes := t.rga.values()
	mut builder := strings.new_builder(runes.len)
	builder.write_runes(runes)
	return builder.str()
}

// insert inserts text at rune position index, between 0 and len(), and errors
// when index is out of bounds. Inserting an empty string is a no-op.
pub fn (mut t TextCRDT) insert(index int, text string) ! {
	total := t.len()
	if index < 0 || index > total {
		return error('crdt: TextCRDT insert index ${index} out of bounds for length ${total}')
	}
	for i, r in text.runes() {
		t.rga.insert(index + i, r)!
	}
}

// delete removes length runes starting at rune position index. It errors when
// the range is outside [0, len()]. Deleting zero runes is a no-op.
pub fn (mut t TextCRDT) delete(index int, length int) ! {
	total := t.len()
	if index < 0 || length < 0 || index > total || length > total - index {
		return error('crdt: TextCRDT delete range [${index}, ${index + length}) is out of bounds for length ${total}')
	}
	for _ in 0 .. length {
		t.rga.delete_at(index)!
	}
}

// merge combines another TextCRDT into this one. Merging is commutative,
// associative, and idempotent.
pub fn (mut t TextCRDT) merge(other &TextCRDT) {
	t.rga.merge(&other.rga)
}

// == checks whether two TextCRDTs have identical internal RGA state: ordered
// nodes, tombstones, and live runes.
pub fn (l &TextCRDT) == (r &TextCRDT) bool {
	return l.rga == r.rga
}
