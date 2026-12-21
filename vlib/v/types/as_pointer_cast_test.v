module types

import v.parser
import v.pref

fn as_pointer_cast_checker(source string) &TypeChecker {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('as_pointer_cast.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	return tc
}

fn test_as_cast_does_not_implicitly_dereference_struct_pointer() {
	tc := as_pointer_cast_checker('module main
struct Node { value int }
fn main() {
    n := Node{1}
    p := &n
    _ := p as Node
}
')
	assert tc.errors.len == 1, tc.errors.str()
	assert tc.errors[0].msg.contains('cannot cast non-sum type'), tc.errors.str()
}

fn test_as_cast_does_not_dereference_smartcast_optional_pointer_field() {
	tc := as_pointer_cast_checker('module main
struct Node { value int }
struct Holder { node ?&Node }
fn main() {
    h := Holder{node: &Node{1}}
    if h.node != none {
        _ := h.node as Node
    }
}
')
	assert tc.errors.len == 1, tc.errors.str()
	assert tc.errors[0].msg.contains('cannot cast non-sum type'), tc.errors.str()
}

fn test_as_cast_preserves_same_type_values_and_sum_pointer_projection() {
	tc := as_pointer_cast_checker('module main
struct Node { value int }
struct Empty {}
type Tree = Empty | Node
fn copy_node(mut n Node) Node { return n as Node }
fn main() {
    mut n := Node{1}
    p := &n
    _ := n as Node
    _ := (*p) as Node
    _ := copy_node(mut n)
    tree := Tree(n)
    tree_pointer := &tree
    _ := tree_pointer as Node
    if tree is Node {
        _ := tree as Node
    }
}
')
	assert tc.errors.len == 0, tc.errors.str()
}

fn test_as_cast_preserves_pointer_alias_without_dereferencing() {
	tc := as_pointer_cast_checker('module main
struct Node { value int }
type NodePtr = &Node
fn main() {
    p := NodePtr(&Node{1})
    q := p as NodePtr
    _ := q.value
}
')
	assert tc.errors.len == 0, tc.errors.str()
}

fn test_as_cast_preserves_indexed_and_parenthesized_interface_smartcasts() {
	tc := as_pointer_cast_checker('module main
struct Node { value int }
interface Value { value int }
fn main() {
    values := [Value(Node{1})]
    if values[0] is Node {
        got := values[0] as Node
        assert got.value == 1
    }
    value := Value(Node{2})
    if value is Node {
        got := (value) as Node
        assert got.value == 2
    }
}
')
	assert tc.errors.len == 0, tc.errors.str()
}
