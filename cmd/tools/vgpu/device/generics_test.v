module device

fn expand_test_file(input string) Generics {
	mut src := input.bytes()
	src << [u8(0), 0, 0, 0]
	n := u32(src.len)
	mut g := Generics{
		src:    src
		files:  [u32(0), n, 0]
		tokens: []Token{len: src.len}
		work:   []u32{len: src.len * 8}
		count:  1
		n:      n
	}
	tokenize(src, mut g.tokens, 0, n - 4)
	g.work[0] = file_features(src, g.tokens, 0) & template_flag
	specialize_templates(mut g)
	return g
}

fn test_forwarded_type_pairs() {
	g := expand_test_file('module main
struct Pair[K,V] { a K b V }
fn (p Pair[A,B]) get() B { return p.b }
fn build[X,Y](x X,y Y) Pair[X,Y] { return Pair[X,Y]{x,y} }
fn main() {
	x := build[int,string](1,"a")
	y := Pair[int, string]{2,"b"}
	z := Pair[string,int]{"c",3}
}')
	assert g.err == 0
	assert g.next - g.instances == 3 * instance_words
	mut spans := []Token{}
	for t in g.tokens {
		if t.kind == 0 { break }
		if t.kind == u32(Kind.instance_range) {
			assert t.start < t.end
			assert t.end <= 8 * g.n
			for prev in spans {
				assert t.start >= prev.end || t.end <= prev.start
			}
			spans << t
		}
	}
	assert spans.len == 5
}

fn test_invalid_templates() {
	assert expand_test_file('struct Pair[A,A] { x A }').err == 3
	assert expand_test_file('struct Pair[A,B] { x A').err == 6
	assert expand_test_file('struct Pair[A,B] {} struct Pair[X,Y] {}').err == 4
	assert expand_test_file('fn (x Missing[K,V]) get() K {return x.k}').err == 3
	assert expand_test_file('fn main(){ x := [a,b] }').err == 0
}

fn test_generic_bounds_and_arity() {
	assert expand_test_file('struct Pair[A,B] { a A b B } fn main(){ x := Pair[int, int, int]{} }').err == 3
	assert expand_test_file('struct Box[A] { a A } fn (b Box[A,B]) get() A { return b.a }').err == 3
	assert expand_test_file('struct Box[A] { a A }
fn main(){
	a := Box[int]{}
	b := Box[bool]{}
	c := Box[u8]{}
	d := Box[string]{}
	e := Box[u32]{}
}').err == 11
	g := expand_test_file('struct Nine[A,B,C,D,E,F,G,H,I] { last I }
fn main(){ a := Nine[int,int,int,int,int,int,int,int,string]{} }')
	assert g.err == 0
	assert g.tokens.any(spelling(g.src, it, 'string'))
}

fn test_unused_generic_structs() {
	g := expand_test_file('module main
@[heap]
struct Shard[K,V] { values map[K]V }
pub struct Table[K,V] { shards []&Shard[K,V] }
fn new_table[K,V]() &Table[K,V] { return &Table[K,V]{} }
fn (t &Table[K,V]) len() int {return t.shards.len}
fn main() {}')
	assert g.err == 0
	assert g.next == g.instances
	assert spelling(g.src, g.tokens[2], 'fn')
	assert spelling(g.src, g.tokens[3], 'main')
	assert g.tokens[8].kind == u32(Kind.eof)
}
