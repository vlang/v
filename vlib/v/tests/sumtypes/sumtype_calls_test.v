struct Foo {
}

type Expr = BinExpr | BoolExpr | DeclExprA | DeclExprB | Foo | UnaryExpr

type DeclExpr = DeclExprA | DeclExprB

struct BoolExpr {
	foo int
}

struct BinExpr {
	name string
}

struct DeclExprA {
	name string
}

struct DeclExprB {
	name string
}

fn expr1() Expr {
	mut e := Expr{}
	e = BinExpr{
		name: 'binexpr'
	}
	return e
	// return BinExpr{}
}

fn expr() Expr {
	return BinExpr{}
}

struct UnaryExpr {
}

fn handle_expr(e Expr) {
}

fn handle_decl_expr(de DeclExpr) {
}

fn parse_bool() BoolExpr {
	return BoolExpr{}
}

fn test_sum_type_cast() {
	a := expr1()
	b := a as BinExpr
	assert b.name == 'binexpr'
}

fn test_sum_types() {
	b := parse_bool()
	handle_expr(b)
	handle_expr(parse_bool())

	de := DeclExprA{}
	handle_expr(de)
	handle_decl_expr(de)
	handle_expr(DeclExprA{})
	handle_decl_expr(DeclExprA{})
}

struct Empty {}

struct Node[T] {
	value T
	next  &Chain[T]
}

type Chain[T] = Empty | Node[T]

fn get[T](chain Chain[T]) T {
	return match chain {
		Empty { 0 }
		Node[T] { chain.value }
	}
}

fn test_generic_chain_argument_coercion() {
	end := Chain[f64](Empty{})
	chain := Node{0.2, &end}
	assert get(chain) == 0.2
}
