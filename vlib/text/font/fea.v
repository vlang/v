module font

// Feature compiler core: a small FEA subset compiled to GSUB and GPOS.
// This is the writer-side counterpart of the GSUB/GPOS readers
// in gsub.v and gpos.v, and it shares their byte discipline: every offset is
// from the table that owns the field, every list carries an explicit count,
// and no table is written that the readers would refuse.
//
// What is accepted here is deliberately narrow: `languagesystem <script4>
// <lang4>;`, glyph-class declarations (`@Name = [ A B ... ];`), `feature
// <tag4> { ... } <tag4>;` and `lookup <name> { ... } <name>;`, with `#` to end
// of line. Since 14.3b a `sub <glyph-or-class> by <glyph-or-class>;` rule in a
// feature or named lookup block is emitted as GSUB type 1 SingleSubst: format
// 1 when every rule in that lookup has the same glyph delta, format 2 with an
// explicit substitute list when the deltas differ. Since 14.3c a `sub A B [..]
// by C;` rule with two or more single-glyph operands on the left and one glyph
// on the right is emitted as GSUB type 4 LigatureSubst format 1: coverage holds
// the first glyphs in ascending order, one LigatureSet sits at each coverage
// index, and each set writes its rules longest-first. Since 14.3d a `sub
// A' lookup L1 B;` or `sub A B' lookup L1;` rule with one marked glyph and one
// context glyph is emitted as GSUB type 6 ChainContextSubst format 3: the
// marked glyph is the input position, the context glyph is the lookahead or
// backtrack, and the record names the declared lookup to run at that position.
// The referenced lookup is still emitted as its own standalone rule. A `lookup
// <name>;` line in a feature block names a declared lookup for that feature.
// Since 14.3e a `pos <glyph> <n>;` or `pos <glyph> <x> <y> <ax> <ay>;` rule is
// emitted as GPOS type 1 SinglePos format 1: one value record over a sorted
// coverage, with valueFormat naming only the nonzero fields. A plain integer
// writes xAdvance (valueFormat 0x4); the angle-bracket form needs all four
// slots, in xPlacement/yPlacement/xAdvance/yAdvance bit order. Since 14.3f a
// `pos <glyphA> <glyphB> <n>;` rule is emitted as GPOS type 2 PairPos format 1:
// sorted first-glyph coverage, one PairSet per coverage index whose records
// are sorted by second glyph and written interleaved as (secondGlyph, Value1,
// Value2), with valueFormat2 zero. Contextual `pos A' lookup L1 B;` has its
// own compiler in font/fea_contextpos.v (compile_fea_contextpos) because it
// emits a ChainContextPos with a nested lookup; compile_fea still refuses it
// so a caller cannot mistake a scaffold for one carrying rules.
// a pos, ligature or context, a third glyph operand, more than one glyph on a
// ligature's right, a missing mark, or several marks/context glyphs — is
// refused rather than dropped, so a caller cannot mistake a scaffolding-only
// font for one that carries rules. A lookup holds one rule type: mixing
// single, pair, ligature and contextual rules in it is refused instead of
// inventing a second subtable of a different type. A `sub` and a `pos` rule in one source
// are refused as mixed kinds before that, because the two tables need different
// lookup types.
//
// The scaffold every table gets is the smallest one the readers accept. An
// empty LookupList is refused by both new_gsub and new_gpos (a font with no
// lookups has nothing to apply), so this slice gives every declared lookup
// one subtable, and invents one lookup when the source declares none. A
// lookup with no `sub` rules keeps the legal no-op subtable: GSUB type 1
// SingleSubst format 1 and GPOS type 1 SinglePos format 1, each covering glyph
// 0 with a zero delta / zero value. parse_single_subst rejects a zero-glyph
// coverage (it returns none for an empty range list), which is why the
// coverage holds one glyph rather than none; a covered glyph mapped to itself
// is the engine's "no change" answer in both `Gsub.apply` and `Gsub.apply_at`,
// and a zero ValueRecord is the GPOS equivalent.
//
// Both tables are emitted for every compilable source. Since 14.3e a source
// with `pos` rules puts SinglePos subtables in GPOS and mirrors that lookup
// count with GSUB no-ops; since 14.3f those subtables may be PairPos f1
// instead. A source with `sub` rules does the reverse, as it did in 14.3d. With no rules in the source there is nothing that says which table
// a block belongs to, so duplicating the scaffolding is more honest than
// guessing from a feature tag.
//
// Script and language tags are normalized to the case the engine resolves:
// scripts lowercase (`DFLT` becomes `dflt`) and tagged languages uppercase.
// Without that, a `languagesystem DFLT dflt;` font parses but no
// `lookups_for_lang('DFLT', '', tag)` call can find its script, because the
// resolver lowercases the caller's name before comparing.

// FeaResult is the pair of table bodies a caller feeds to Builder.set under
// 'GSUB' and 'GPOS'. Either half may be absent in a later slice that has
// rules to choose a table; 14.3a fills both.
pub struct FeaResult {
pub:
	gsub ?[]u8
	gpos ?[]u8
}

// FeaToken is one lexical unit with its byte offset in the source, kept so a
// syntax error can name where it happened.
struct FeaToken {
	text string
	at   int
}

// FeaLangSystem is one `languagesystem` declaration. A `dflt` language is
// written as the script's default LangSys; any other tag becomes a tagged
// LangSys record beside it, which is where `lookups_for_lang` looks for a
// named language.
struct FeaLangSystem {
	script string
	lang   string
}

// FeaStatement is one rule inside a feature or lookup block. kind is 'sub',
// 'pos', 'lookup' or 'other'; 'other' covers the rest of the FEA grammar this
// slice does not compile. The kinds are kept so a mixed source can be refused
// for that reason first, which is the more useful diagnostic. scope/scope_index
// say which declaration the rule came from: a feature's `sub` rules get their
// own lookup, while a named lookup's rules go into that lookup.
struct FeaStatement {
	kind   string
	tokens []string
mut:
	scope       string
	scope_index int
}

// FeaRulePair is one glyph-to-glyph mapping a `sub` rule asks for. Coverage
// indices are assigned after sorting by source gid, because OpenType coverage
// format 1 requires its glyph array in ascending order.
struct FeaRulePair {
	from u16
	to   u16
}

// FeaLigRule is one multi-glyph `sub ... by ...;` rule before it is grouped
// into a set. first is the glyph at coverage position zero; components are the
// glyphs that follow it, in the order the source wrote them. The engine's
// LigatureRule stores only the latter because its set already knows the first.
struct FeaLigRule {
	first      u16
	glyph      u16
	components []u16
}

// FeaLigSet is one coverage-indexed LigatureSet: every rule starting with the
// same glyph, longest first.
struct FeaLigSet {
	first u16
	rules []FeaLigRule
}

// FeaChainRule is one contextual rule before it is written as a ChainContextSubst
// format 3 subtable. input holds only the marked glyph: the other glyph in the
// source is a lookahead when it follows the mark and a backtrack when it
// precedes it, which is what feaLib writes and what the engine matches. The
// record therefore always names sequence index zero, at the one input glyph.
struct FeaChainRule {
	position int
	lookup   u16
mut:
	backtrack []u16
	input     []u16
	lookahead []u16
}

// FeaSubtable is the one subtable each lookup carries in this slice. For a
// SingleSubst, format 1 stores a signed delta over a coverage and format 2
// stores one explicit substitute per covered glyph, indexed by coverage index.
// lookup_type 0 means SingleSubst (1); gsub_lookup_ligature means the ligature
// writer below, which uses format 1 of GSUB type 4 and fills ligatures instead
// of gids/subs; gsub_lookup_chain_context fills the chain fields and writes
// format 3 of GSUB type 6. The shapes are mutually exclusive within one lookup.
// is_gpos selects the GPOS reading of the format-1 third field: valueFormat
// instead of deltaGlyphID, followed by one ValueRecord before the coverage.
struct FeaSubtable {
	format      int
	delta       i16
	gids        []u16
	subs        []u16
	ligatures   []FeaLigSet
	lookup_type u16
	chain       FeaChainRule
	is_gpos     bool
	// is_pair selects PairPos f1 on the GPOS half. gids still holds the sorted
	// first-glyph coverage, so coverage-index i owns pair_sets[i].
	is_pair bool
	// value_format2 is always zero here: a pair adjustment moves the first
	// glyph, and the second glyph's ValueRecord is absent.
	value_format2 u16
	value_format  u16
	// values is xPlacement, yPlacement, xAdvance, yAdvance in value-format bit
	// order. Only the fields named by value_format are written, so a field that
	// is zero and absent stays absent rather than growing the record.
	values [4]i16
	// pair_rules are the records of a PairPos f1 subtable, grouped by first
	// glyph and then sorted by second glyph at write time.
	pair_rules []FeaPairRule
}

// FeaParser walks a token stream and collects the declarations in source
// order. The order is load bearing: feature and lookup indices in the
// emitted tables are declaration indices.
struct FeaParser {
mut:
	tokens       []FeaToken
	pos          int
	glyphs       map[string]u16
	classes      map[string][]u16
	seen_lookup  map[string]bool
	lookups      []string
	features     []string
	lang_systems []FeaLangSystem
	statements   []FeaStatement
}

// fea_is_punct reports whether b is one of the punctuation bytes the grammar
// uses. The apostrophe is one of them since 14.3d: it is the contextual mark
// and has to be its own token so `A'` does not become a different glyph name.
// Since 14.3e the angle brackets of a value record are punctuation too, so
// `<-5` becomes `<` and `-5` rather than one unrecognised glyph name.
// Anything else can be part of a name, which keeps glyph names such as `A.alt`
// and lookup names such as `liga_1` whole.
fn fea_is_punct(b u8) bool {
	return b == `{` || b == `}` || b == `;` || b == `[` || b == `]` || b == `=` || b == `'` || b == `<`
		|| b == `>`
}

// fea_tokenize splits source into names, punctuation and comments. A `#`
// ends the line even when it follows a name without a space, and no string or
// escape syntax is needed for this subset.
fn fea_tokenize(text string) []FeaToken {
	mut out := []FeaToken{}
	mut i := 0
	for i < text.len {
		b := text[i]
		if b == ` ` || b == `\t` || b == `\r` || b == `\n` {
			i++
			continue
		}
		if b == `#` {
			for i < text.len && text[i] != `\n` {
				i++
			}
			continue
		}
		if fea_is_punct(b) {
			out << FeaToken{ text: text[i..i + 1], at: i }
			i++
			continue
		}
		start := i
		for i < text.len {
			c := text[i]
			if c == ` ` || c == `\t` || c == `\r` || c == `\n` || c == `#` || fea_is_punct(c) {
				break
			}
			i++
		}
		out << FeaToken{ text: text[start..i], at: start }
	}
	return out
}

// peek answers the next token's text, or '' at end of source.
fn (mut p FeaParser) peek() string {
	if p.pos < p.tokens.len {
		return p.tokens[p.pos].text
	}
	return ''
}

// next consumes one token. An empty text at end of source is handled by the
// caller, which is where the right "expected X" message can be produced.
fn (mut p FeaParser) next() FeaToken {
	if p.pos < p.tokens.len {
		t := p.tokens[p.pos]
		p.pos++
		return t
	}
	return FeaToken{ at: -1 }
}

// expect consumes one literal token or refuses the source.
fn (mut p FeaParser) expect(want string) !FeaToken {
	t := p.next()
	if t.text != want {
		where := if t.at >= 0 { ' at byte ${t.at}' } else { ' at end of source' }
		return error('fea: expected "${want}"${where}, found "${t.text}"')
	}
	return t
}

// expect_tag consumes a four-byte OpenType tag. Tags may contain a trailing
// space ('latn', 'DFLT'), so the check is on length and printable ASCII
// rather than on letters only.
fn (mut p FeaParser) expect_tag() !string {
	t := p.next()
	if t.text.len != 4 {
		return error('fea: tag "${t.text}" is ${t.text.len} bytes, want 4')
	}
	for i in 0 .. 4 {
		b := t.text[i]
		if b < 0x20 || b > 0x7e {
			return error('fea: tag "${t.text}" has a non-text byte')
		}
	}
	return t.text
}

// expect_lang_tag consumes a language-system tag. OpenType writes several of
// these as three letters plus a trailing space ('TRK '), which tokenizes as
// three bytes; a one- or two-byte token is not a tag and is refused.
fn (mut p FeaParser) expect_lang_tag() !string {
	t := p.next()
	if t.text.len < 3 || t.text.len > 4 {
		return error('fea: tag "${t.text}" is ${t.text.len} bytes, want 3 or 4')
	}
	for i in 0 .. t.text.len {
		b := t.text[i]
		if b < 0x20 || b > 0x7e {
			return error('fea: tag "${t.text}" has a non-text byte')
		}
	}
	return if t.text.len == 4 { t.text } else { '${t.text} ' }
}

// expect_name consumes a lookup name, which unlike a tag is variable length.
fn (mut p FeaParser) expect_name(kind string) !string {
	t := p.next()
	if t.text.len == 0 || t.text.starts_with('@') || fea_is_name_punct(t.text) {
		return error('fea: ${kind} name is missing or malformed')
	}
	return t.text
}

fn fea_is_name_punct(s string) bool {
	for i in 0 .. s.len {
		if fea_is_punct(s[i]) {
			return true
		}
	}
	return false
}

// parse walks the top level: language systems, classes, features and
// lookups. Any other token is malformed rather than skipped, so a truncated
// or misspelled declaration cannot quietly compile into an empty table.
fn (mut p FeaParser) parse() ! {
	for p.pos < p.tokens.len {
		tok := p.next()
		if tok.text == 'languagesystem' {
			p.parse_langsystem()!
		} else if tok.text == 'feature' {
			p.parse_feature()!
		} else if tok.text == 'lookup' {
			p.parse_lookup()!
		} else if tok.text.starts_with('@') {
			p.parse_class(tok.text)!
		} else {
			return error('fea: unexpected token "${tok.text}" at byte ${tok.at}')
		}
	}
	// A source with no languagesystem still needs a script for the readers to
	// resolve anything, and DFLT/dflt is the generic answer.
	if p.lang_systems.len == 0 {
		p.lang_systems << FeaLangSystem{ script: 'DFLT', lang: 'dflt' }
	}
}

fn (mut p FeaParser) parse_langsystem() ! {
	script := p.expect_lang_tag()!
	lang := p.expect_lang_tag()!
	p.expect(';')!
	p.lang_systems << FeaLangSystem{
		script: script
		lang:   lang
	}
}

// parse_class validates every glyph name against the caller's glyph order.
// A class that names a glyph the font does not have is an error even though
// 14.3a does not emit class-based rules: carrying it forward would let a
// later slice build a lookup against a gid that does not exist.
fn (mut p FeaParser) parse_class(cls string) ! {
	p.expect('=')!
	p.expect('[')!
	mut gids := []u16{}
	for p.peek() != '' && p.peek() != ']' {
		name := p.next()
		if name.text.starts_with('@') {
			if name.text !in p.classes {
				return error('fea: unknown class ${name.text} in ${cls}')
			}
			for gid in p.classes[name.text] {
				gids << gid
			}
			continue
		}
		if name.text !in p.glyphs {
			return error('fea: unknown glyph name "${name.text}" in class ${cls}')
		}
		gids << p.glyphs[name.text]
	}
	p.expect(']')!
	p.expect(';')!
	if cls in p.classes {
		return error('fea: duplicate class ${cls}')
	}
	p.classes[cls] = gids
}

fn (mut p FeaParser) parse_feature() ! {
	tag := p.expect_tag()!
	idx := p.features.len
	p.expect('{')!
	mut body := []FeaStatement{}
	for p.peek() != '' && p.peek() != '}' {
		mut s := p.parse_statement()!
		s.scope = 'feature'
		s.scope_index = idx
		body << s
	}
	p.expect('}')!
	end := p.expect_tag()!
	if end != tag {
		return error('fea: feature ${tag} closed by ${end}')
	}
	p.expect(';')!
	p.features << tag
	for s in body {
		p.statements << s
	}
}

fn (mut p FeaParser) parse_lookup() ! {
	name := p.expect_name('lookup')!
	if name in p.seen_lookup {
		return error('fea: duplicate lookup name ${name}')
	}
	p.seen_lookup[name] = true
	idx := p.lookups.len
	p.expect('{')!
	mut body := []FeaStatement{}
	for p.peek() != '' && p.peek() != '}' {
		mut s := p.parse_statement()!
		s.scope = 'lookup'
		s.scope_index = idx
		body << s
	}
	p.expect('}')!
	end := p.expect_name('lookup')!
	if end != name {
		return error('fea: lookup ${name} closed by ${end}')
	}
	p.expect(';')!
	p.lookups << name
	for s in body {
		p.statements << s
	}
}

// parse_statement collects one `;`-terminated rule. Braces inside a rule
// would mean nested blocks, which this subset does not have, so they are
// malformed rather than consumed. Names in `sub`/`pos` rules are validated
// against the glyph order for the same reason class members are.
fn (mut p FeaParser) parse_statement() !FeaStatement {
	mut toks := []string{}
	for {
		t := p.next()
		if t.at < 0 {
			return error('fea: unterminated rule at end of source')
		}
		if t.text == ';' {
			break
		}
		if t.text == '{' || t.text == '}' {
			return error('fea: malformed rule: unexpected "${t.text}" at byte ${t.at}')
		}
		toks << t.text
	}
	if toks.len == 0 {
		return error('fea: empty rule at byte ${p.tokens[p.pos - 1].at}')
	}
	mut kind := 'other'
	if toks[0] == 'sub' {
		kind = 'sub'
	} else if toks[0] == 'pos' {
		kind = 'pos'
	} else if toks[0] == 'lookup' && toks.len == 2 {
		kind = 'lookup'
	}
	if kind == 'sub' || kind == 'pos' {
		mut i := 1
		for i < toks.len {
			tok := toks[i]
			// A contextual `lookup <name>` names a lookup, not a glyph. Its
			// existence is checked when tables are assigned, so a forward
			// reference is judged the same as a backward one.
			if (kind == 'sub' || kind == 'pos') && tok == 'lookup' {
				if i + 1 >= toks.len || fea_is_name_punct(toks[i + 1]) || fea_is_rule_word(toks[i + 1]) {
					return error('fea: lookup name is missing or malformed')
				}
				i += 2
				continue
			}
			// A pos value record is bracketed by angle tokens; the four
			// numbers inside are checked when the record is parsed.
			if kind == 'pos' && (tok == '<' || tok == '>') {
				i++
				continue
			}
			if tok == '[' || tok == ']' || fea_is_number(tok) || fea_is_rule_word(tok) {
				i++
				continue
			}
			if tok.starts_with('@') {
				if tok !in p.classes {
					return error('fea: unknown class ${tok} in rule')
				}
				i++
				continue
			}
			if tok !in p.glyphs {
				return error('fea: unknown glyph name "${tok}" in rule')
			}
			i++
		}
	}
	// A mark with no `lookup` reference is not contextual FEA, it is a marked
	// name this subset does not know; keep the older glyph-name diagnostic for
	// it (e.g. `sub A B' by C;`), while rules that do name a lookup are left to
	// the contextual reader to validate.
	if kind == 'sub' && "'" in toks && 'lookup' !in toks {
		for i, tok in toks {
			if tok == "'" && i > 0 {
				bad := toks[i - 1] + "'"
				return error('fea: unknown glyph name "${bad}" in rule')
			}
		}
	}
	return FeaStatement{
		kind:   kind
		tokens: toks
	}
}

fn fea_is_number(s string) bool {
	if s.len == 0 {
		return false
	}
	mut i := 0
	if s[0] == `-` || s[0] == `+` {
		i++
	}
	if i >= s.len {
		return false
	}
	for i < s.len {
		if s[i] < `0` || s[i] > `9` {
			return false
		}
		i++
	}
	return true
}

fn fea_is_rule_word(s string) bool {
	return match s {
		'by', 'from', 'to', 'lookup', 'ignore', 'context', 'subtable', 'enumerate', 'NULL', "'" {
			true
		}
		else { false }
	}
}

// FeaOperand is one side of a `sub` rule. A bracketed list or a @class is a
// class, a lone glyph name is not; next is the token index just past it.
struct FeaOperand {
	is_class bool
	gids     []u16
	next     int
}

fn fea_operand(p &FeaParser, toks []string, at int) !FeaOperand {
	if at >= toks.len {
		return error('fea: missing operand in sub rule')
	}
	tok := toks[at]
	if tok == '[' {
		mut gids := []u16{}
		mut i := at + 1
		for i < toks.len && toks[i] != ']' {
			name := toks[i]
			if name.starts_with('@') {
				if name !in p.classes {
					return error('fea: unknown class ${name} in sub rule')
				}
				for gid in p.classes[name] {
					gids << gid
				}
			} else {
				if name !in p.glyphs {
					return error('fea: unknown glyph name "${name}" in sub rule')
				}
				gids << p.glyphs[name]
			}
			i++
		}
		if i >= toks.len {
			return error('fea: unterminated glyph class in sub rule')
		}
		return FeaOperand{
			is_class: true
			gids:     gids
			next:     i + 1
		}
	}
	if tok.starts_with('@') {
		if tok !in p.classes {
			return error('fea: unknown class ${tok} in sub rule')
		}
		return FeaOperand{
			is_class: true
			gids:     p.classes[tok]
			next:     at + 1
		}
	}
	if tok !in p.glyphs {
		return error('fea: unknown glyph name "${tok}" in sub rule')
	}
	mut gids := []u16{}
	gids << p.glyphs[tok]
	return FeaOperand{
		gids: gids
		next: at + 1
	}
}

// fea_sub_pairs flattens one `sub ... by ...;` rule into glyph pairs. A
// single glyph on the right maps every source glyph to it (which an f2
// subtable can express); a class on the right must match the source length,
// and a class on the right of a single source is not a single substitution.
fn fea_sub_pairs(p &FeaParser, toks []string) ![]FeaRulePair {
	// `by` is the separator, not a fixed token index: on the left it follows
	// either one glyph name or a whole bracketed class.
	mut by := -1
	for i, tok in toks {
		if tok == 'by' {
			by = i
			break
		}
	}
	if by < 2 || by + 1 >= toks.len {
		return error('fea: unsupported sub rule form')
	}
	lhs := fea_operand(p, toks, 1)!
	rhs := fea_operand(p, toks, by + 1)!
	if lhs.next != by || rhs.next != toks.len {
		return error('fea: unsupported sub rule form')
	}
	if !lhs.is_class && rhs.is_class {
		return error('fea: class vs single mismatch in sub rule')
	}
	if lhs.is_class && rhs.is_class && lhs.gids.len != rhs.gids.len {
		return error('fea: unequal list lengths in sub rule')
	}
	mut out := []FeaRulePair{}
	if !rhs.is_class {
		for from in lhs.gids {
			out << FeaRulePair{
				from: from
				to:   rhs.gids[0]
			}
		}
		return out
	}
	for i, from in lhs.gids {
		out << FeaRulePair{
			from: from
			to:   rhs.gids[i]
		}
	}
	return out
}

// fea_sub_ligature flattens a multi-glyph `sub A B [..] by C;` rule. It returns
// an empty rule when the left side has only one operand, which leaves that rule
// to the SingleSubst path (including the accepted `[A B] by C` list form). Once there
// are two or more operands both sides have to be single glyphs: a class cannot
// name one position of a ligature pattern, and a class on the right would be
// several different ligatures from the same source run, which this compiler
// cannot write as one lookup type 4 subtable. A trailing `lookup` or context
// word likewise leaves tokens past the right operand and is refused.
fn fea_sub_ligature(p &FeaParser, toks []string) !FeaLigRule {
	mut by := -1
	for i, tok in toks {
		if tok == 'by' {
			by = i
			break
		}
	}
	if by < 2 || by + 1 >= toks.len {
		return error('fea: unsupported sub rule form')
	}
	mut operands := []FeaOperand{}
	mut at := 1
	for at < by {
		op := fea_operand(p, toks, at)!
		operands << op
		at = op.next
	}
	if operands.len < 2 {
		return FeaLigRule{}
	}
	for op in operands {
		if op.is_class {
			return error('fea: class operand in ligature rule')
		}
	}
	rhs := fea_operand(p, toks, by + 1)!
	if rhs.is_class || rhs.next != toks.len {
		return error('fea: single glyph RHS required in ligature rule')
	}
	mut components := []u16{}
	for i, op in operands {
		if i == 0 {
			continue
		}
		components << op.gids[0]
	}
	return FeaLigRule{
		first:      operands[0].gids[0]
		glyph:      rhs.gids[0]
		components: components
	}
}

// fea_is_chain_rule reports whether a `sub` rule uses the 14.3d contextual
// syntax. Either the mark or the lookup reference is enough: a rule with a
// mark but no lookup, or a lookup but no mark, is still handled here so it can
// be refused with a contextual diagnostic rather than falling through to the
// single/ligature readers.
fn fea_is_chain_rule(toks []string) bool {
	for tok in toks {
		if tok == "'" || tok == 'lookup' {
			return true
		}
	}
	return false
}

// fea_sub_chain flattens `sub A' lookup L1 B;` and `sub A B' lookup L1;` into
// one format-3 chain rule. The narrow form written here has exactly two input
// glyphs, one mark and one context glyph; the mark decides whether the context
// sits after the input (lookahead) or before it (backtrack). FEA's `ignore`
// rules, several marks and longer contexts belong to later slices and are
// refused rather than silently compiled into a shorter pattern.
fn fea_sub_chain(p &FeaParser, toks []string, by_name map[string]int) !FeaChainRule {
	mut marks := 0
	mut mark_at := -1
	mut lookups := 0
	for i, tok in toks {
		if tok == "'" {
			marks++
			mark_at = i
		} else if tok == 'lookup' {
			lookups++
		}
	}
	if marks == 0 {
		return error('fea: contextual rule has no marked glyph')
	}
	if marks != 1 {
		return error('fea: multiple marked glyphs in contextual rule')
	}
	if lookups != 1 {
		return error('fea: contextual rule needs exactly one lookup reference')
	}
	if mark_at < 2 || mark_at + 2 >= toks.len || toks[mark_at + 1] != 'lookup' {
		return error('fea: lookup must follow the marked glyph')
	}
	name := toks[mark_at + 2]
	if name !in by_name {
		return error('fea: unknown lookup ${name}')
	}
	mut gids := []u16{}
	mut position := -1
	for i := 1; i < toks.len; i++ {
		if i == mark_at || i == mark_at + 1 || i == mark_at + 2 {
			continue
		}
		tok := toks[i]
		if tok.starts_with('@') || tok == '[' || tok == ']' {
			return error('fea: class operand in contextual rule')
		}
		if tok !in p.glyphs {
			return error('fea: unknown glyph name "${tok}" in contextual rule')
		}
		gids << p.glyphs[tok]
		if i + 1 == mark_at {
			position = gids.len - 1
		}
	}
	if gids.len != 2 {
		return error('fea: exactly one context glyph required in contextual rule')
	}
	if position < 0 {
		return error('fea: marked glyph is missing from the context')
	}
	mut rule := FeaChainRule{
		input:    [gids[position]]
		position: 0
		lookup:   u16(by_name[name])
	}
	if position == 0 {
		rule.lookahead << gids[1]
	} else {
		rule.backtrack << gids[0]
	}
	return rule
}

// fea_make_chain_subtable checks the glyph ids before they become coverage
// entries. The writer below emits one coverage per position, each with a
// single glyph, so there is no sorting to do here.
fn fea_make_chain_subtable(rule FeaChainRule, glyph_count int) !FeaSubtable {
	for gid in rule.backtrack {
		if int(gid) >= glyph_count {
			return error('fea: contextual glyph is outside the glyph order')
		}
	}
	for gid in rule.input {
		if int(gid) >= glyph_count {
			return error('fea: contextual glyph is outside the glyph order')
		}
	}
	for gid in rule.lookahead {
		if int(gid) >= glyph_count {
			return error('fea: contextual glyph is outside the glyph order')
		}
	}
	return FeaSubtable{
		lookup_type: gsub_lookup_chain_context
		chain:       rule
	}
}

// fea_check_kind keeps one lookup to one subtable shape. Contextual rules get
// their own diagnostic because a chain lookup cannot also hold a single or a
// ligature rule; the older single/ligature message is kept for the other mix.
fn fea_check_kind(kinds map[int]string, idx int, want string) ! {
	if idx !in kinds || kinds[idx] == want {
		return
	}
	if kinds[idx] == 'chain' || want == 'chain' {
		return error('fea: mixed contextual and other rules in one lookup')
	}
	if (kinds[idx] == 'position' || kinds[idx] == 'pair') && (want == 'position' || want == 'pair') {
		return error('fea: mixed single and pair positioning rules in one lookup')
	}
	return error('fea: mixed single and ligature rules in one lookup')
}

// fea_make_ligature_subtable groups rules by their first glyph and orders both
// levels the way the reader expects: firsts ascending so coverage index i owns
// set i, and rules longest-first so the engine's first match is the longest.
// Same-length rules get a stable tie-break on the target and then the
// components, so restating the source in a different order cannot move bytes.
fn fea_make_ligature_subtable(rules []FeaLigRule, glyph_count int) !FeaSubtable {
	mut by_first := map[u16][]FeaLigRule{}
	for rule in rules {
		if int(rule.first) >= glyph_count || int(rule.glyph) >= glyph_count {
			return error('fea: ligature glyph is outside the glyph order')
		}
		for component in rule.components {
			if int(component) >= glyph_count {
				return error('fea: ligature component is outside the glyph order')
			}
		}
		mut existing := by_first[rule.first]
		existing << rule
		by_first[rule.first] = existing
	}
	mut firsts := []u16{}
	for first in by_first.keys() {
		firsts << first
	}
	firsts.sort()
	mut sets := []FeaLigSet{}
	for first in firsts {
		mut group := by_first[first].clone()
		group.sort_with_compare(fn (a &FeaLigRule, b &FeaLigRule) int {
			if a.components.len != b.components.len {
				return b.components.len - a.components.len
			}
			if a.glyph != b.glyph {
				return int(a.glyph) - int(b.glyph)
			}
			for i, component in a.components {
				if i >= b.components.len {
					break
				}
				if component != b.components[i] {
					return int(component) - int(b.components[i])
				}
			}
			return 0
		})
		sets << FeaLigSet{
			first: first
			rules: group
		}
	}
	return FeaSubtable{
		ligatures:   sets
		lookup_type: gsub_lookup_ligature
	}
}

// fea_noop_subtable is the 14.3a subtable: SingleSubst f1 with a one-glyph
// coverage of .notdef and a zero delta. Its third field reads as valueFormat 0
// on the GPOS half, where a zero-width ValueRecord follows, so the same bytes
// are a no-op in both tables. Keeping that shape also keeps the 14.3a byte pins.
fn fea_noop_subtable() FeaSubtable {
	mut gids := []u16{}
	gids << u16(0)
	return FeaSubtable{
		format: 1
		gids:   gids
	}
}

// fea_make_subtable folds a lookup's pairs into one subtable. Equal deltas
// become f1 with a sorted coverage; differing deltas become f2, whose
// substitute list is indexed by the same coverage order. The no-op case keeps
// gid 0 covered because parse_single_subst refuses an empty coverage.
fn fea_make_subtable(pairs []FeaRulePair, glyph_count int) !FeaSubtable {
	if pairs.len == 0 {
		return fea_noop_subtable()
	}
	mut by_from := map[u16]u16{}
	for pair in pairs {
		if int(pair.to) >= glyph_count {
			return error('fea: substitution target is outside the glyph order')
		}
		if pair.from in by_from && by_from[pair.from] != pair.to {
			return error('fea: conflicting substitutions for the same glyph')
		}
		by_from[pair.from] = pair.to
	}
	mut gids := []u16{}
	for gid in by_from.keys() {
		gids << gid
	}
	gids.sort()
	delta := i32(by_from[gids[0]]) - i32(gids[0])
	mut uniform := true
	for gid in gids[1..] {
		if i32(by_from[gid]) - i32(gid) != delta {
			uniform = false
			break
		}
	}
	if uniform {
		// deltaGlyphID is signed 16-bit, so a uniform rule whose target is
		// too far from its source cannot be written as f1. Refuse it rather
		// than wrap the delta into a different glyph.
		if delta < -32768 || delta > 32767 {
			return error('fea: delta out of gid range in sub rule')
		}
		for gid in gids {
			to := i32(gid) + delta
			if to < 0 || to > 0xffff {
				return error('fea: delta out of gid range in sub rule')
			}
		}
		return FeaSubtable{
			format: 1
			delta:  i16(delta)
			gids:   gids
		}
	}
	mut subs := []u16{len: gids.len}
	for i, gid in gids {
		subs[i] = by_from[gid]
	}
	return FeaSubtable{
		format: 2
		gids:   gids
		subs:   subs
	}
}

// FeaPosRule is one accepted `pos` rule: a single covered glyph and one
// ValueRecord. values is in value-format bit order, so the writer only has to
// walk the format bits to lay the record out.
struct FeaPosRule {
	gid u16
mut:
	vf     u16
	values [4]i16
}

// FeaPairRule is one `pos <first> <second> <n>;` rule. The two glyphs name a
// pair rather than a coverage: the first is the glyph that moves, the second
// identifies which PairSet record carries the adjustment. The
// value-format bits describe the record the same way they do for SinglePos.
struct FeaPairRule {
	first u16
mut:
	second u16
	vf     u16
	values [4]i16
}

// FeaPosItem is the parsed form of either kind of `pos` rule this slice
// accepts. Keeping both shapes in one return value lets the caller refuse a
// lookup that mixes them before any subtable is written.
struct FeaPosItem {
mut:
	is_pair bool
	single  FeaPosRule
	pair    FeaPairRule
}

// FeaValueRecord is the four value slots of an angle-bracket record together
// with the bits that name the nonzero ones.
struct FeaValueRecord {
mut:
	vf     u16
	values [4]i16
}

// fea_pos_number parses one already-validated decimal before it is narrowed.
// i16 conversion wraps silently on this compiler, so the range is checked
// first and an oversized value is refused instead of becoming a different
// adjustment.
fn fea_pos_number(tok string) !i16 {
	n := tok.i64()
	if n < -32768 || n > 32767 {
		return error('fea: value out of i16 range in pos rule')
	}
	return i16(n)
}

// fea_pos_glyph resolves one glyph operand of a `pos` rule. A class operand,
// whether written as `[A B]` or `@K`, would need PairPos format 2; this slice
// writes format 1 only, so it is refused with that reason instead of being
// shortened to its first glyph.
fn fea_pos_glyph(p &FeaParser, tok string) !u16 {
	if tok.starts_with('@') || tok == '[' {
		return error('fea: class operands in pos rules are not supported')
	}
	if tok !in p.glyphs {
		return error('fea: unknown glyph name "${tok}" in rule')
	}
	return p.glyphs[tok]
}

// fea_pos_record_values reads the four slots of an angle-bracket record.
// feaLib requires all four (`pos A <10 20>;` is a syntax error there), so a
// short record is refused rather than padded with zeros.
fn fea_pos_record_values(toks []string, at int) !FeaValueRecord {
	mut rec := FeaValueRecord{}
	for i in 0 .. 4 {
		tok := toks[at + i]
		if !fea_is_number(tok) {
			return error('fea: value record needs four slots in pos rule')
		}
		value := fea_pos_number(tok)!
		rec.values[i] = value
		if value != 0 {
			rec.vf |= u16(1 << i)
		}
	}
	return rec
}

// fea_pos_record reads one `pos` rule after tokenization. Three forms are
// accepted: `pos <glyph> <n>;`, `pos <glyph> <x> <y> <ax> <ay>;` and the
// two-glyph `pos <first> <second> <n>;` (or the same with a four-slot value
// record). A trailing context, a third operand, a `from` form or a marked
// glyph is refused rather than quietly shortened.
fn fea_pos_record(p &FeaParser, toks []string) !FeaPosItem {
	if toks.len < 3 {
		return error('fea: unsupported pos rule form')
	}
	first := fea_pos_glyph(p, toks[1])!
	if toks[2] == '<' {
		if toks.len != 8 || toks[7] != '>' {
			return error('fea: value record needs four slots in pos rule')
		}
		rec := fea_pos_record_values(toks, 3)!
		return FeaPosItem{
			single: FeaPosRule{
				gid:    first
				vf:     rec.vf
				values: rec.values
			}
		}
	}
	if fea_is_number(toks[2]) {
		if toks.len != 3 {
			return error('fea: unsupported pos rule form')
		}
		mut values := [4]i16{}
		values[2] = fea_pos_number(toks[2])!
		return FeaPosItem{
			single: FeaPosRule{
				gid:    first
				vf:     u16(0x0004)
				values: values
			}
		}
	}
	if fea_is_rule_word(toks[2]) || toks[2] == "'" || toks[2] == ']' {
		return error('fea: unsupported pos rule form')
	}
	second := fea_pos_glyph(p, toks[2])!
	mut pair := FeaPairRule{
		first: first
	}
	pair.second = second
	if toks.len == 4 && fea_is_number(toks[3]) {
		pair.values[2] = fea_pos_number(toks[3])!
		pair.vf = u16(0x0004)
		return FeaPosItem{
			is_pair: true
			pair:    pair
		}
	}
	if toks.len == 9 && toks[3] == '<' && toks[8] == '>' {
		rec := fea_pos_record_values(toks, 4)!
		pair.values = rec.values
		pair.vf = rec.vf
		return FeaPosItem{
			is_pair: true
			pair:    pair
		}
	}
	if toks.len > 3 && toks[3] == '<' {
		return error('fea: value record needs four slots in pos rule')
	}
	return error('fea: unsupported pos rule form')
}

// fea_make_pos_subtable turns one lookup's pos rules into SinglePos f1. f1
// carries a single value over its whole coverage, so rules that disagree about
// the record cannot share a subtable and are refused; equal ones are folded
// into a sorted coverage. The no-op case keeps gid 0 covered because the
// readers refuse an empty coverage.
fn fea_make_pos_subtable(rules []FeaPosRule, glyph_count int) !FeaSubtable {
	if rules.len == 0 {
		return fea_noop_subtable()
	}
	mut vf := rules[0].vf
	mut values := rules[0].values
	mut gids := []u16{}
	for rule in rules {
		if int(rule.gid) >= glyph_count {
			return error('fea: positioning glyph is outside the glyph order')
		}
		if rule.vf != vf {
			return error('fea: conflicting single positioning rules in one lookup')
		}
		for k in 0 .. 4 {
			if rule.values[k] != values[k] {
				return error('fea: conflicting single positioning rules in one lookup')
			}
		}
		if rule.gid !in gids {
			gids << rule.gid
		}
	}
	gids.sort()
	return FeaSubtable{
		format:       1
		gids:         gids
		is_gpos:      true
		value_format: vf
		values:       values
	}
}

// fea_make_pair_pos_subtable groups one lookup's pair rules into a PairPos f1
// subtable. The first glyphs become a sorted coverage; each covered glyph owns
// a PairSet whose records are sorted by second glyph so the layout is stable
// whatever order the source wrote the rules in. One valueFormat1 belongs to
// the whole subtable, so records that disagree about it are refused.
fn fea_make_pair_pos_subtable(rules []FeaPairRule, glyph_count int) !FeaSubtable {
	if rules.len == 0 {
		return fea_noop_subtable()
	}
	vf := rules[0].vf
	mut firsts := []u16{}
	mut by_first := map[u16][]FeaPairRule{}
	for rule in rules {
		if int(rule.first) >= glyph_count || int(rule.second) >= glyph_count {
			return error('fea: positioning glyph is outside the glyph order')
		}
		if rule.vf != vf {
			return error('fea: conflicting pair positioning value formats in one lookup')
		}
		if rule.first !in by_first {
			by_first[rule.first] = []FeaPairRule{}
		}
		mut group := by_first[rule.first]
		group << rule
		by_first[rule.first] = group
		if rule.first !in firsts {
			firsts << rule.first
		}
	}
	firsts.sort()
	mut pairs := []FeaPairRule{}
	for first in firsts {
		group := by_first[first].clone()
		group.sort_with_compare(fn (a &FeaPairRule, b &FeaPairRule) int {
			return int(a.second) - int(b.second)
		})
		for i, rule in group {
			if i > 0 && rule.second == group[i - 1].second {
				for k in 0 .. 4 {
					if rule.values[k] != group[i - 1].values[k] {
						return error('fea: conflicting pair positioning rules in one lookup')
					}
				}
				continue
			}
			pairs << rule
		}
	}
	return FeaSubtable{
		format:        1
		gids:          firsts
		lookup_type:   gpos_lookup_pair
		is_gpos:       true
		is_pair:       true
		value_format:  vf
		value_format2: u16(0)
		pair_rules:    pairs
	}
}

// compile_fea parses a FEA subset and compiles it to a GSUB table and a GPOS
// table. glyph_order is the same kind of parameter a cmap writer takes:
// names are matched verbatim and their array index is the gid, so `A` at index
// 4 means glyph 4 everywhere in the emitted tables.
//
// Named lookups keep their declaration indices. A feature's own `sub` rules
// get one extra lookup appended after the named ones, in feature declaration
// order; a contextual rule gets its own lookup too, so a feature can name both
// a referenced lookup and the chain that calls it. The feature names just the
// lookups it references (or its own rules' lookups). A feature with no rules
// keeps the 14.3a behavior of naming every lookup, which keeps an empty block
// useful as a scaffold. A `pos` rule takes that same path on the GPOS half; the
// source is rejected if it also carries `sub` rules.
pub fn compile_fea(text string, glyph_order []string) !FeaResult {
	if glyph_order.len == 0 {
		return error('fea: glyph order is empty')
	}
	mut glyphs := map[string]u16{}
	for i, name in glyph_order {
		if name.len == 0 {
			return error('fea: glyph order has an empty name at ${i}')
		}
		if i > 0xffff {
			return error('fea: glyph order has more than 65535 entries')
		}
		if name in glyphs {
			return error('fea: duplicate glyph name "${name}" in glyph order')
		}
		glyphs[name] = u16(i)
	}
	mut p := FeaParser{
		tokens: fea_tokenize(text)
		glyphs: glyphs
	}
	p.parse()!
	mut sub_rules := false
	mut pos_rules := false
	for s in p.statements {
		if s.kind == 'sub' {
			sub_rules = true
		}
		if s.kind == 'pos' {
			pos_rules = true
		}
	}
	if sub_rules && pos_rules {
		return error('fea: mixed GSUB/GPOS rule kinds')
	}

	mut by_name := map[string]int{}
	for i, name in p.lookups {
		by_name[name] = i
	}
	mut lookup_pairs := map[int][]FeaRulePair{}
	mut feature_pairs := map[int][]FeaRulePair{}
	mut lookup_ligs := map[int][]FeaLigRule{}
	mut feature_ligs := map[int][]FeaLigRule{}
	mut lookup_chains := map[int]FeaChainRule{}
	mut feature_chains := map[int]FeaChainRule{}
	mut lookup_pos := map[int][]FeaPosRule{}
	mut feature_pos := map[int][]FeaPosRule{}
	mut lookup_pair := map[int][]FeaPairRule{}
	mut feature_pair := map[int][]FeaPairRule{}
	mut lookup_kinds := map[int]string{}
	mut feature_kinds := map[int]string{}
	mut feature_refs := map[int][]u16{}
	for s in p.statements {
		if s.kind == 'sub' {
			// A lookup has one type. Recording the kind per declaration makes a
			// mix of rule shapes an error instead of silently emitting only the
			// last subtable's shape for both.
			if fea_is_chain_rule(s.tokens) {
				chain := fea_sub_chain(&p, s.tokens, by_name)!
				if s.scope == 'lookup' {
					idx := by_name[p.lookups[s.scope_index]]
					fea_check_kind(lookup_kinds, idx, 'chain')!
					if idx in lookup_chains {
						return error('fea: multiple contextual rules in one lookup')
					}
					lookup_kinds[idx] = 'chain'
					lookup_chains[idx] = chain
				} else {
					idx := s.scope_index
					fea_check_kind(feature_kinds, idx, 'chain')!
					if idx in feature_chains {
						return error('fea: multiple contextual rules in one lookup')
					}
					feature_kinds[idx] = 'chain'
					feature_chains[idx] = chain
				}
				continue
			}
			lig := fea_sub_ligature(&p, s.tokens)!
			if lig.components.len > 0 {
				if s.scope == 'lookup' {
					idx := by_name[p.lookups[s.scope_index]]
					fea_check_kind(lookup_kinds, idx, 'ligature')!
					lookup_kinds[idx] = 'ligature'
					lookup_ligs[idx] << lig
				} else {
					idx := s.scope_index
					fea_check_kind(feature_kinds, idx, 'ligature')!
					feature_kinds[idx] = 'ligature'
					feature_ligs[idx] << lig
				}
			} else {
				pairs := fea_sub_pairs(&p, s.tokens)!
				if s.scope == 'lookup' {
					idx := by_name[p.lookups[s.scope_index]]
					fea_check_kind(lookup_kinds, idx, 'single')!
					lookup_kinds[idx] = 'single'
					for pair in pairs {
						lookup_pairs[idx] << pair
					}
				} else {
					idx := s.scope_index
					fea_check_kind(feature_kinds, idx, 'single')!
					feature_kinds[idx] = 'single'
					for pair in pairs {
						feature_pairs[idx] << pair
					}
				}
			}
		} else if s.kind == 'lookup' {
			if s.scope != 'feature' {
				return error('fea: rule kind not yet supported')
			}
			name := s.tokens[1]
			if name !in by_name {
				return error('fea: unknown lookup ${name}')
			}
			idx := u16(by_name[name])
			if idx !in feature_refs[s.scope_index] {
				feature_refs[s.scope_index] << idx
			}
		} else if s.kind == 'pos' {
			item := fea_pos_record(&p, s.tokens)!
			want := if item.is_pair { 'pair' } else { 'position' }
			if s.scope == 'lookup' {
				idx := by_name[p.lookups[s.scope_index]]
				fea_check_kind(lookup_kinds, idx, want)!
				lookup_kinds[idx] = want
				if item.is_pair {
					lookup_pair[idx] << item.pair
				} else {
					lookup_pos[idx] << item.single
				}
			} else {
				idx := s.scope_index
				fea_check_kind(feature_kinds, idx, want)!
				feature_kinds[idx] = want
				if item.is_pair {
					feature_pair[idx] << item.pair
				} else {
					feature_pos[idx] << item.single
				}
			}
		} else {
			if s.tokens.len > 0 && s.tokens[0] == 'ignore' {
				return error('fea: unsupported ignore rule')
			}
			return error('fea: rule kind not yet supported')
		}
	}

	mut tables := []FeaSubtable{}
	for i in 0 .. p.lookups.len {
		if i in lookup_chains {
			tables << fea_make_chain_subtable(lookup_chains[i], glyph_order.len)!
		} else if lookup_ligs[i].len > 0 {
			tables << fea_make_ligature_subtable(lookup_ligs[i], glyph_order.len)!
		} else {
			tables << fea_make_subtable(lookup_pairs[i], glyph_order.len)!
		}
	}
	mut feature_lookup := map[int][]u16{}
	for j in 0 .. p.features.len {
		if feature_pairs[j].len > 0 || feature_ligs[j].len > 0 {
			feature_lookup[j] << u16(tables.len)
			if feature_ligs[j].len > 0 {
				tables << fea_make_ligature_subtable(feature_ligs[j], glyph_order.len)!
			} else {
				tables << fea_make_subtable(feature_pairs[j], glyph_order.len)!
			}
		}
		if j in feature_chains {
			feature_lookup[j] << u16(tables.len)
			tables << fea_make_chain_subtable(feature_chains[j], glyph_order.len)!
		}
	}
	if tables.len == 0 {
		tables << fea_noop_subtable()
	}
	mut gsub_feature_lookups := [][]u16{len: p.features.len}
	for j in 0 .. p.features.len {
		mut refs := feature_refs[j]
		if j in feature_lookup {
			for li in feature_lookup[j] {
				refs << li
			}
		}
		if refs.len == 0 {
			for i in 0 .. tables.len {
				refs << u16(i)
			}
		}
		gsub_feature_lookups[j] = refs
	}

	// GPOS has its own lookup list. Without pos rules it mirrors GSUB's count
	// with no-op subtables, as it did in 14.3d. With pos rules the named
	// lookups keep their declaration indices and a feature's own rules get one
	// lookup appended after them, exactly as GSUB does for sub rules; GSUB then
	// mirrors that count with no-ops so both halves stay parseable.
	mut gpos_tables := []FeaSubtable{}
	mut gpos_feature_lookup := map[int][]u16{}
	if pos_rules {
		for i in 0 .. p.lookups.len {
			if lookup_kinds[i] == 'pair' {
				gpos_tables << fea_make_pair_pos_subtable(lookup_pair[i], glyph_order.len)!
			} else {
				gpos_tables << fea_make_pos_subtable(lookup_pos[i], glyph_order.len)!
			}
		}
		for j in 0 .. p.features.len {
			if feature_pos[j].len > 0 || feature_pair[j].len > 0 {
				gpos_feature_lookup[j] << u16(gpos_tables.len)
				if feature_kinds[j] == 'pair' {
					gpos_tables << fea_make_pair_pos_subtable(feature_pair[j], glyph_order.len)!
				} else {
					gpos_tables << fea_make_pos_subtable(feature_pos[j], glyph_order.len)!
				}
			}
		}
	} else {
		for _ in tables {
			gpos_tables << fea_noop_subtable()
		}
	}
	if gpos_tables.len == 0 {
		gpos_tables << fea_noop_subtable()
	}
	mut gpos_feature_lookups := [][]u16{len: p.features.len}
	for j in 0 .. p.features.len {
		mut refs := []u16{}
		if pos_rules {
			for li in feature_refs[j] {
				refs << li
			}
			if j in gpos_feature_lookup {
				for li in gpos_feature_lookup[j] {
					refs << li
				}
			}
		}
		if refs.len == 0 {
			for i in 0 .. gpos_tables.len {
				refs << u16(i)
			}
		}
		gpos_feature_lookups[j] = refs
	}
	if pos_rules {
		mut scaffold := []FeaSubtable{}
		for _ in gpos_tables {
			scaffold << fea_noop_subtable()
		}
		tables = scaffold.clone()
		for j in 0 .. p.features.len {
			mut refs := []u16{}
			for i in 0 .. tables.len {
				refs << u16(i)
			}
			gsub_feature_lookups[j] = refs
		}
	}

	gsub := fea_build(p.lang_systems, p.features, tables, gsub_feature_lookups)
	gpos := fea_build(p.lang_systems, p.features, gpos_tables, gpos_feature_lookups)
	return FeaResult{
		gsub: gsub
		gpos: gpos
	}
}

// fea_chain_header_size is the format-3 fixed part: format, the three counts
// and their coverage-offset arrays, a record count and one 4-byte record. The
// coverage tables follow it, in backtrack/input/lookahead order.
fn fea_chain_header_size(rule FeaChainRule) int {
	return 10 + 2 * (rule.backtrack.len + rule.input.len + rule.lookahead.len) + 4
}

fn fea_chain_coverage_size(gids []u16) int {
	// One format-1 coverage per position, each carrying exactly one glyph:
	// format, glyphCount, glyph id. An empty list contributes nothing.
	return 6 * gids.len
}

// fea_write_chain_coverages writes one format-1 coverage per glyph position.
// A contextual rule names a single glyph at each position, so a coverage is
// always format 1 with one glyph; keeping the writer in one place means the
// size calculation and the bytes cannot disagree about that.
fn fea_write_chain_coverages(mut out []u8, at int, gids []u16) {
	for k, gid in gids {
		p := at + k * 6
		build_w16(mut out, p, 1) // coverage format 1
		build_w16(mut out, p + 2, 1) // glyphCount
		build_w16(mut out, p + 4, gid)
	}
}

// fea_write_chain3 writes a ChainingContextSubst format 3 subtable. The field
// order is load-bearing and is NOT the one type 5 Context f3 uses: format,
// backtrack count and offsets, input count and offsets, lookahead count and
// offsets, then the SubstLookupRecord array. Every coverage offset is relative
// to the start of this subtable, not to the lookup or the offset-array entry.
fn fea_write_chain3(mut out []u8, at int, rule FeaChainRule) {
	nback := rule.backtrack.len
	ninput := rule.input.len
	nlook := rule.lookahead.len
	build_w16(mut out, at, 3)
	mut cov := at + fea_chain_header_size(rule)
	back_count_at := at + 2
	input_count_at := back_count_at + 2 + 2 * nback
	look_count_at := input_count_at + 2 + 2 * ninput
	rec_count_at := look_count_at + 2 + 2 * nlook
	build_w16(mut out, back_count_at, u16(nback))
	build_w16(mut out, input_count_at, u16(ninput))
	build_w16(mut out, look_count_at, u16(nlook))
	for k in 0 .. nback {
		build_w16(mut out, back_count_at + 2 + 2 * k, u16(cov - at))
		cov += 6 // one format-1 coverage, as in fea_chain_coverage_size
	}
	for k in 0 .. ninput {
		build_w16(mut out, input_count_at + 2 + 2 * k, u16(cov - at))
		cov += 6 // one format-1 coverage, as in fea_chain_coverage_size
	}
	for k in 0 .. nlook {
		build_w16(mut out, look_count_at + 2 + 2 * k, u16(cov - at))
		cov += 6 // one format-1 coverage, as in fea_chain_coverage_size
	}
	build_w16(mut out, rec_count_at, 1)
	build_w16(mut out, rec_count_at + 2, u16(rule.position))
	build_w16(mut out, rec_count_at + 4, rule.lookup)
	cov = at + fea_chain_header_size(rule)
	fea_write_chain_coverages(mut out, cov, rule.backtrack)
	cov += fea_chain_coverage_size(rule.backtrack)
	fea_write_chain_coverages(mut out, cov, rule.input)
	cov += fea_chain_coverage_size(rule.input)
	fea_write_chain_coverages(mut out, cov, rule.lookahead)
}

// fea_pair_records_for returns the records of one PairSet, already sorted by
// second glyph. The coverage index names the first glyph; the records are
// indexed by their place in that set's own array.
fn fea_pair_records_for(sub FeaSubtable, first u16) []FeaPairRule {
	mut out := []FeaPairRule{}
	for rule in sub.pair_rules {
		if rule.first == first {
			out << rule
		}
	}
	return out
}

// fea_pair_pos_size is the whole f1 subtable: a 10-byte header, one offset per
// PairSet, each set's count and interleaved (secondGlyph, Value1, Value2)
// records, then the format-1 coverage of first glyphs. valueFormat2 is zero,
// so a record's second ValueRecord occupies no bytes at all.
fn fea_pair_pos_size(sub FeaSubtable) int {
	n := sub.gids.len
	record_size := 2 + pair_value_size(sub.value_format)
	mut total := 10 + 2 * n + 4 + 2 * n
	for first in sub.gids {
		total += 2 + fea_pair_records_for(sub, first).len * record_size
	}
	return total
}

// fea_write_pair_pos writes PairPos f1. PairSet offsets are from the subtable,
// and the coverage sits after every set, so its offset is the running cursor
// rather than a fixed stride. Records are interleaved, not two arrays: each
// second glyph is immediately followed by its own ValueRecord.
fn fea_write_pair_pos(mut out []u8, at int, sub FeaSubtable) {
	n := sub.gids.len
	vf := sub.value_format
	cov_at := fea_pair_pos_size(sub) + at - (4 + 2 * n)
	build_w16(mut out, at, 1) // PairPos format 1
	build_w16(mut out, at + 2, u16(cov_at - at))
	build_w16(mut out, at + 4, vf)
	build_w16(mut out, at + 6, sub.value_format2)
	build_w16(mut out, at + 8, u16(n))
	mut set_at := at + 10 + 2 * n
	for i, first in sub.gids {
		build_w16(mut out, at + 10 + 2 * i, u16(set_at - at))
		records := fea_pair_records_for(sub, first)
		build_w16(mut out, set_at, u16(records.len))
		mut p := set_at + 2
		for rule in records {
			build_w16(mut out, p, rule.second)
			p += 2
			for k, bit in [u16(0x0001), u16(0x0002), u16(0x0004), u16(0x0008)] {
				if vf & bit != 0 {
					build_w16(mut out, p, u16(u32(i32(rule.values[k])) & 0xffff))
					p += 2
				}
			}
		}
		set_at = p
	}
	build_w16(mut out, cov_at, 1) // coverage format 1
	build_w16(mut out, cov_at + 2, u16(n))
	for k, gid in sub.gids {
		build_w16(mut out, cov_at + 4 + 2 * k, gid)
	}
}

// fea_build lays one layout table out in a fixed order: header, LookupList,
// ScriptList, FeatureList, then the lookup/subtable bodies, then scripts and
// their LangSys records, then features. With one script and one feature this
// puts the three header offsets at 14/22/10, the same positions the scoping
// pass measured on a minimal single-lookup font. The order is fixed so the
// same source always emits the same bytes, which is what the byte pins below
// hold. Subtable sizes vary with coverage size and format, so each lookup's
// body is placed from a running total rather than a single fixed stride.
fn fea_build(langs []FeaLangSystem, features []string, tables []FeaSubtable, feature_lookups [][]u16) []u8 {
	nscripts := langs.len
	nfeatures := features.len
	nlookups := tables.len
	mut sub_ats := []int{len: nlookups}
	mut total_sub := 0
	for i, sub in tables {
		n := sub.gids.len
		sub_ats[i] = total_sub
		if sub.lookup_type == gsub_lookup_chain_context {
			c := sub.chain
			total_sub += fea_chain_header_size(c)
			total_sub += fea_chain_coverage_size(c.backtrack)
			total_sub += fea_chain_coverage_size(c.input)
			total_sub += fea_chain_coverage_size(c.lookahead)
			continue
		}
		if sub.lookup_type == gsub_lookup_ligature {
			// f1 header (format/coverageOffset/setCount) + set offsets,
			// format-1 coverage of the first glyphs, then one set per glyph.
			total_sub += 10 + 4 * sub.ligatures.len
			for set in sub.ligatures {
				total_sub += 2 + 2 * set.rules.len // ligatureCount + set-relative offsets
				for rule in set.rules {
					// ligatureGlyph, componentCount and count-1 components.
					total_sub += 4 + 2 * rule.components.len
				}
			}
			continue
		}
		if sub.is_pair {
			total_sub += fea_pair_pos_size(sub)
			continue
		}
		if sub.is_gpos {
			// SinglePos f1: format, coverage offset, valueFormat, one
			// ValueRecord whose width comes from the format, then coverage.
			total_sub += 10 + 2 * n + pair_value_size(sub.value_format)
			continue
		}
		// f1 is a 6-byte header plus a format-1 coverage (4 + 2n bytes).
		// f2 is a 6-byte header, 2n substitute ids, then the same coverage.
		total_sub += if sub.format == 1 { 10 + 2 * n } else { 10 + 4 * n }
	}
	ll_at := 10
	sl_at := ll_at + 2 + 2 * nlookups
	fl_at := sl_at + 2 + 6 * nscripts
	lookup_base := fl_at + 2 + 6 * nfeatures
	sub_base := lookup_base + 8 * nlookups
	mut script_at := sub_base + total_sub
	mut script_ats := []int{len: nscripts}
	mut default_ats := []int{len: nscripts}
	mut tagged_ats := []int{len: nscripts}
	mut tagged := []bool{len: nscripts}
	for i, lang in langs {
		is_tagged := ascii_lower(lang.lang) != 'dflt'
		tagged[i] = is_tagged
		extra := if is_tagged { 6 } else { 0 }
		default_count := if is_tagged { 0 } else { nfeatures }
		script_ats[i] = script_at
		default_ats[i] = script_at + 4 + extra
		// A LangSys is 6 bytes of header plus two bytes per feature index.
		tagged_ats[i] = default_ats[i] + 6 + 2 * default_count
		script_at = tagged_ats[i] + if is_tagged { 6 + 2 * nfeatures } else { 0 }
	}
	feature_base := script_at
	mut max_refs := 1
	for refs in feature_lookups {
		if refs.len > max_refs {
			max_refs = refs.len
		}
	}
	feature_size := 4 + 2 * max_refs
	mut feature_ats := []int{len: nfeatures}
	for j in 0 .. nfeatures {
		feature_ats[j] = feature_base + j * feature_size
	}
	mut out := []u8{len: feature_base + nfeatures * feature_size}

	build_w16(mut out, 0, 1) // majorVersion
	build_w16(mut out, 2, 0) // minorVersion
	build_w16(mut out, 4, u16(sl_at))
	build_w16(mut out, 6, u16(fl_at))
	build_w16(mut out, 8, u16(ll_at))

	build_w16(mut out, ll_at, u16(nlookups))
	for i, sub in tables {
		lookup_at := lookup_base + 8 * i
		build_w16(mut out, ll_at + 2 + 2 * i, u16(lookup_at - ll_at))
		// lookupType 1 is SingleSubst (or SinglePos on the GPOS half); a
		// ligature rule writes type 4 and a contextual rule type 6. A zero in
		// the subtable means the 14.3a/14.3b single shape, so the scaffold
		// stays type 1.
		build_w16(mut out, lookup_at, if sub.lookup_type == 0 { u16(1) } else { sub.lookup_type })
		build_w16(mut out, lookup_at + 2, 0) // lookupFlag
		build_w16(mut out, lookup_at + 4, 1) // subTableCount
		at := sub_base + sub_ats[i]
		// With one lookup this is 8, which is the offset the 14.3a/b pin
		// records. With several lookups the subtables all sit after the whole
		// header array, so the offset has to name this lookup's own body:
		// a constant 8 would point lookup 0 at lookup 1's header.
		build_w16(mut out, lookup_at + 6, u16(at - lookup_at))
		if sub.lookup_type == gsub_lookup_chain_context {
			fea_write_chain3(mut out, at, sub.chain)
			continue
		}
		if sub.is_pair {
			fea_write_pair_pos(mut out, at, sub)
			continue
		}
		if sub.lookup_type == gsub_lookup_ligature {
			nsets := sub.ligatures.len
			cov_at := at + 6 + 2 * nsets
			sets_at := cov_at + 4 + 2 * nsets
			build_w16(mut out, at, 1) // LigatureSubst format 1
			build_w16(mut out, at + 2, u16(cov_at - at))
			build_w16(mut out, at + 4, u16(nsets))
			// A set offset is from the subtable; a ligature offset is from
			// its set. Mixing the two bases is the classic misread here.
			mut set_cursor := sets_at
			for si, set in sub.ligatures {
				build_w16(mut out, at + 6 + 2 * si, u16(set_cursor - at))
				build_w16(mut out, set_cursor, u16(set.rules.len))
				mut lig_cursor := set_cursor + 2 + 2 * set.rules.len
				for li, rule in set.rules {
					build_w16(mut out, set_cursor + 2 + 2 * li, u16(lig_cursor - set_cursor))
					build_w16(mut out, lig_cursor, rule.glyph)
					build_w16(mut out, lig_cursor + 2, u16(rule.components.len + 1))
					for k, component in rule.components {
						build_w16(mut out, lig_cursor + 4 + 2 * k, component)
					}
					lig_cursor += 4 + 2 * rule.components.len
				}
				set_cursor = lig_cursor
			}
			// Coverage is format 1 and its i-th glyph owns set i.
			build_w16(mut out, cov_at, 1)
			build_w16(mut out, cov_at + 2, u16(nsets))
			for si, set in sub.ligatures {
				build_w16(mut out, cov_at + 4 + 2 * si, set.first)
			}
			continue
		}
		n := sub.gids.len
		cov_at := if sub.is_gpos {
			at + 6 + pair_value_size(sub.value_format)
		} else if sub.format == 1 {
			at + 6
		} else {
			at + 6 + 2 * n
		}
		build_w16(mut out, at, u16(sub.format))
		build_w16(mut out, at + 2, u16(cov_at - at))
		if sub.is_gpos {
			// The third field is valueFormat here, and the ValueRecord that
			// follows holds exactly the fields its bits name, in bit order.
			build_w16(mut out, at + 4, sub.value_format)
			mut p := at + 6
			for k, bit in [u16(0x0001), u16(0x0002), u16(0x0004), u16(0x0008)] {
				if sub.value_format & bit != 0 {
					build_w16(mut out, p, u16(u32(i32(sub.values[k])) & 0xffff))
					p += 2
				}
			}
		} else if sub.format == 1 {
			// The third field is deltaGlyphID in GSUB and valueFormat in GPOS.
			build_w16(mut out, at + 4, u16(u32(i32(sub.delta)) & 0xffff))
		} else {
			build_w16(mut out, at + 4, u16(n))
			for k, to in sub.subs {
				build_w16(mut out, at + 6 + 2 * k, to)
			}
		}
		build_w16(mut out, cov_at, 1) // coverage format 1
		build_w16(mut out, cov_at + 2, u16(n))
		for k, gid in sub.gids {
			build_w16(mut out, cov_at + 4 + 2 * k, gid)
		}
	}

	build_w16(mut out, sl_at, u16(nscripts))
	for i, lang in langs {
		rec := sl_at + 2 + 6 * i
		// The engine resolves script names lowercased and language names
		// uppercased, so the writer normalizes the declaration the same way.
		// In particular a `DFLT` declaration is stored as `dflt`, which is
		// what `lookups_for_lang('DFLT', ...)` asks for.
		fea_write_tag(mut out, rec, ascii_lower(lang.script))
		build_w16(mut out, rec + 4, u16(script_ats[i] - sl_at))
		at := script_ats[i]
		build_w16(mut out, at, u16(default_ats[i] - at))
		count := if tagged[i] { 1 } else { 0 }
		build_w16(mut out, at + 2, u16(count))
		if count == 1 {
			// ot_lang_tag trims the pad, so put it back before writing the
			// four-byte LangSysRecord tag.
			mut lang_tag := ot_lang_tag(lang.lang)
			if lang_tag.len == 3 {
				lang_tag = '${lang_tag} '
			}
			fea_write_tag(mut out, at + 4, lang_tag)
			build_w16(mut out, at + 8, u16(tagged_ats[i] - at))
		}
		default_at := default_ats[i]
		build_w16(mut out, default_at, 0) // lookupOrder
		build_w16(mut out, default_at + 2, u16(0xffff)) // requiredFeatureIndex
		default_count := if tagged[i] { 0 } else { nfeatures }
		build_w16(mut out, default_at + 4, u16(default_count))
		for j in 0 .. default_count {
			build_w16(mut out, default_at + 6 + 2 * j, u16(j))
		}
		if count == 1 {
			tat := tagged_ats[i]
			build_w16(mut out, tat, 0)
			build_w16(mut out, tat + 2, u16(0xffff))
			build_w16(mut out, tat + 4, u16(nfeatures))
			for j in 0 .. nfeatures {
				build_w16(mut out, tat + 6 + 2 * j, u16(j))
			}
		}
	}

	build_w16(mut out, fl_at, u16(nfeatures))
	for j, tag in features {
		rec := fl_at + 2 + 6 * j
		fea_write_tag(mut out, rec, tag)
		build_w16(mut out, rec + 4, u16(feature_ats[j] - fl_at))
		at := feature_ats[j]
		build_w16(mut out, at, 0) // featureParams
		refs := feature_lookups[j]
		build_w16(mut out, at + 2, u16(refs.len))
		for k, li in refs {
			build_w16(mut out, at + 4 + 2 * k, li)
		}
	}
	return out
}

// fea_write_tag copies a validated four-byte tag into its record. The source
// tokenizer and expect_tag have already checked the length and the printable
// range, so no substitution of non-text bytes is needed here.
fn fea_write_tag(mut out []u8, at int, tag string) {
	for i in 0 .. 4 {
		out[at + i] = tag[i]
	}
}
