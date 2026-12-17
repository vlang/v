module layout

// Word and sentence engine pins: exact boundary arrays for the rule families,
// plus the break-fix knobs showing they move the answer.

// tb_cps builds runes from code points so the source stays ASCII.
fn tb_cps(values []int) []rune {
	mut out := []rune{cap: values.len}
	for v in values {
		out << rune(v)
	}
	return out
}

fn tb_word(values []int, opt WordOpts) []bool {
	return word_breaks(tb_cps(values), word_tables(), opt)
}

fn tb_sentence(values []int, opt SentenceOpts) []bool {
	return sentence_breaks(tb_cps(values), sentence_tables(), opt)
}

fn test_tables_decode() {
	assert word_tables().wb.len > 0
	assert word_tables().ep.len > 0
	assert sentence_tables().sb.len > 0
}

fn test_word_breaks_letters_and_spaces() {
	// h e l l o space w o r l d
	assert tb_word([0x68, 0x65, 0x6C, 0x6C, 0x6F, 0x20, 0x77, 0x6F, 0x72, 0x6C, 0x64],
		WordOpts{}) == [true, false, false, false, false, true, true, false, false, false, false,
		true]
	// No text still has the one boundary.
	assert tb_word([], WordOpts{}) == [true]
}

fn test_word_breaks_wb4_and_knob() {
	// a, combining acute: WB4 holds the Extend to its base.
	assert tb_word([0x61, 0x301], WordOpts{}) == [true, false, true]
	// Neutered, the mark parts.
	assert tb_word([0x61, 0x301], WordOpts{
		skip_wb4: true
	}) == [true, true, true]
}

fn test_word_breaks_regional_indicators() {
	assert tb_word([0x1F1E6, 0x1F1E7], WordOpts{}) == [true, false, true]
	assert tb_word([0x1F1E6, 0x1F1E7, 0x1F1E8], WordOpts{}) == [true, false, true, true]
	// With the RIs decoded as Other, every boundary between them breaks.
	assert tb_word([0x1F1E6, 0x1F1E7], WordOpts{
		drop_ri: true
	}) == [true, true, true]
}

fn test_word_breaks_emoji_zwj() {
	// Woman, ZWJ, woman: WB4 holds the joiner, WB3c the pictograph after it.
	assert tb_word([0x1F469, 0x200D, 0x1F469], WordOpts{}) == [true, false, false, true]
}

fn test_word_breaks_space_run_and_quotes() {
	// WSegSpace holds to WSegSpace: a  b
	assert tb_word([0x61, 0x20, 0x20, 0x62], WordOpts{}) == [true, true, false, true, true]
	// Hebrew letter plus single quote is WB7a.
	assert tb_word([0x05D0, 0x27], WordOpts{}) == [true, false, true]
	// Hebrew letter, double quote, Hebrew letter: WB7b then WB7c.
	assert tb_word([0x05D0, 0x22, 0x05D1], WordOpts{}) == [true, false, false, true]
}

fn test_word_breaks_numeric_runs() {
	// 3.14 is one numeric run through the MidNum full stop.
	assert tb_word([0x33, 0x2E, 0x31], WordOpts{}) == [true, false, false, true]
	// A letter and a digit are one word in either order.
	assert tb_word([0x61, 0x31], WordOpts{}) == [true, false, true]
	assert tb_word([0x31, 0x61], WordOpts{}) == [true, false, true]
	// Katakana holds to Katakana.
	assert tb_word([0x30A2, 0x30A4], WordOpts{}) == [true, false, true]
	// ExtendNumLet joins letters on both sides.
	assert tb_word([0x61, 0x5F, 0x62], WordOpts{}) == [true, false, false, true]
	// A colon between letters is MidLetter: both sides hold.
	assert tb_word([0x61, 0x3A, 0x62], WordOpts{}) == [true, false, false, true]
}

fn test_sentence_breaks_basic() {
	// "Hi. Bye"
	assert tb_sentence([0x48, 0x69, 0x2E, 0x20, 0x42, 0x79, 0x65], SentenceOpts{}) == [
		true,
		false,
		false,
		false,
		true,
		false,
		false,
		true,
	]
	// No text still has the one boundary.
	assert tb_sentence([], SentenceOpts{}) == [true]
	// A CRLF is one break, not two.
	assert tb_sentence([0x0D, 0x0A], SentenceOpts{}) == [true, false, true]
}

fn test_sentence_breaks_terminator_rules() {
	// SB6: ATerm holds to a digit, so 3.14 stays one sentence.
	assert tb_sentence([0x33, 0x2E, 0x31, 0x34], SentenceOpts{}) == [true, false, false, false,
		true]
	// SB7: an upper-case letter after ATerm holds when nothing sits between
	// them, so "A.B" does not break.
	assert tb_sentence([0x41, 0x2E, 0x42], SentenceOpts{}) == [true, false, false, true]
	// A space between them hands the decision to SB11: "A. B" breaks after
	// the space.
	assert tb_sentence([0x41, 0x2E, 0x20, 0x42], SentenceOpts{}) == [true, false, false, true,
		true]
}

fn test_sentence_breaks_sb8a_and_knob() {
	// ". !" - a terminator, a space, another terminator: SB8a holds.
	assert tb_sentence([0x2E, 0x20, 0x21], SentenceOpts{}) == [true, false, false, true]
	// Neutered, SB11 breaks after the space run instead.
	assert tb_sentence([0x2E, 0x20, 0x21], SentenceOpts{
		skip_sb8a: true
	}) == [true, false, true, true]
}
