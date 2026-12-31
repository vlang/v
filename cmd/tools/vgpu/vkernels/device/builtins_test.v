module device

fn retained_declaration(input string, group u32) string {
	mut src := input.bytes()
	src << [u8(0), 0, 0, 0]
	mut tokens := []Token{len: src.len}
	end := u32(input.len)
	tokenize(src, mut tokens, 0, end)
	if !builtin_declarations(src, mut tokens, 0, end, group) { return '' }
	mut parts := []string{}
	for t in tokens {
		if t.kind == 0 {
			assert t.start == end
			break
		}
		parts << input[t.start..t.end]
	}
	return parts.join(' ')
}

fn test_builtin_declarations_keep_only_requested_public_types() {
	src := 'module builtin
import strings
struct Hidden { flags ArrayFlags }
pub enum ChanState { closed }
@[flag]
pub enum ArrayFlags { first second }
pub fn unrelated() { if true {} }
pub enum AttributeKind { plain number = 7 }
pub struct VAttribute { pub: kind AttributeKind }'
	assert retained_declaration(src, array_types) == 'module builtin @ [ flag ] pub enum ArrayFlags { first second }'
	assert retained_declaration(src, attribute_types) == 'module builtin pub enum AttributeKind { plain number = 7 } pub struct VAttribute { pub : kind AttributeKind }'
	assert retained_declaration(src, interpolation_types) == ''
	assert retained_declaration('module other pub enum ChanState { closed }', channel_types) == ''
	assert retained_declaration('module builtin pub enum ChanState {', channel_types) == ''
}

fn test_builtin_requests_across_imports() {
	// Offsets (including the end sentinel) followed by the three module tags.
	files := [u32(0), 8, 16, 24, 0, builtin_scope | channel_types, u32(2)]
	mut work := []u32{len: 24}
	work[1] = channel_types
	work[17] = channel_types | attribute_types
	assert missing_builtins(files, work, 3) == attribute_types
	work[17] = channel_types
	assert missing_builtins(files, work, 3) == 0
}
