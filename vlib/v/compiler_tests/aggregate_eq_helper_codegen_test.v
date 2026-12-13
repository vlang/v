import os
import strings

fn interface_eq_source(depth int) string {
	mut source := strings.new_builder(4096)
	source.writeln('module main\n')
	for level in 0 .. depth {
		source.writeln('interface Node${level} {\n\tm() int\n}\n')
		for implementer in 0 .. 4 {
			source.writeln('struct N${level}x${implementer} {')
			if level + 1 < depth {
				source.writeln('\tnext Node${level + 1} = Node${level + 1}(N${level + 1}x0{})')
			} else {
				source.writeln('\tv int')
			}
			source.writeln('}\n')
			source.writeln('fn (n N${level}x${implementer}) m() int {\n\treturn ${implementer}\n}\n')
		}
	}
	source.writeln('struct Wrap {\n\tv Node0\n}\n')
	source.writeln('fn main() {\n\tmut keep := []voidptr{}')
	for level in 0 .. depth {
		for implementer in 0 .. 4 {
			source.writeln('\tkeep << voidptr(&Node${level}(N${level}x${implementer}{}))')
		}
	}
	source.writeln('\tw1 := Wrap{Node0(N0x0{})}')
	source.writeln('\tw2 := Wrap{Node0(N0x1{})}')
	source.writeln('\tprintln(w1 == w2)\n\tprintln(keep.len)\n}')
	return source.str()
}

fn test_nested_interface_equality_codegen_grows_linearly() {
	root := os.join_path(os.vtmp_dir(), 'interface_eq_size_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	mut sizes := []int{}
	for depth in [3, 5] {
		os.write_file(src, interface_eq_source(depth))!
		compile := os.exec([@VEXE, '-nocache', '-o', c_file, src])
		assert compile.exit_code == 0, compile.output
		c := os.read_file(c_file)!
		sizes << c.len
	}
	// Expanding all four implementers inline at each level added over 500 KB
	// between these depths. Shared helpers keep the extra two levels small.
	assert sizes[1] - sizes[0] < 200_000, 'generated C sizes at depths 3 and 5: ${sizes}'
}

const interface_eq_semantic_source = "module main

interface Outer {
	outer()
}

interface Inner {
	inner()
}

struct Leaf {
	text string
}

fn (l Leaf) inner() {}

struct OtherLeaf {
	text string
}

fn (l OtherLeaf) inner() {}

struct CustomLeaf {
	key     string
	ignored string
}

fn (l CustomLeaf) inner() {}

fn (left CustomLeaf) == (right CustomLeaf) bool {
	return left.key == right.key
}

struct Branch {
	value Inner
}

fn (b Branch) outer() {}

struct Wrap {
	value Outer
}

fn wrap(value Inner) Wrap {
	return Wrap{Branch{value}}
}

interface CycleValue {
	cycle()
}

struct CycleWrap {
	value CycleValue
}

struct CycleLeaf {
	text string
}

fn (l CycleLeaf) cycle() {}

struct CycleBranch {
	value CycleValue
}

fn (b CycleBranch) cycle() {}

struct CycleLink {
	value CycleValue
}

struct OptionalCycleBranch {
	next ?&CycleLink
}

fn (b OptionalCycleBranch) cycle() {}

fn main() {
	left := wrap(Leaf{'same'.clone()})
	right := wrap(Leaf{['sa', 'me'].join('')})
	assert left == right
	assert left != wrap(Leaf{'different'})
	assert left != wrap(OtherLeaf{'same'})
	assert wrap(CustomLeaf{'key', 'left'}) == wrap(CustomLeaf{'key', 'right'})
	assert Wrap{} == Wrap{}
	assert left != Wrap{}

	shared := CycleValue(CycleLeaf{'same'.clone()})
	distinct := CycleValue(CycleLeaf{'same'.clone()})
	cycle_left := CycleWrap{CycleValue(CycleBranch{shared})}
	cycle_same := CycleWrap{CycleValue(CycleBranch{shared})}
	cycle_distinct := CycleWrap{CycleValue(CycleBranch{distinct})}
	// Repeated interface types retain the existing comparison of their boxes.
	assert cycle_left == cycle_same
	assert cycle_left != cycle_distinct

	optional_left := CycleWrap{CycleValue(OptionalCycleBranch{next: &CycleLink{shared}})}
	optional_same := CycleWrap{CycleValue(OptionalCycleBranch{next: &CycleLink{shared}})}
	optional_distinct := CycleWrap{CycleValue(OptionalCycleBranch{next: &CycleLink{distinct}})}
	// Optional pointers compare their pointees and must retain the cycle guard.
	assert optional_left == optional_same
	assert optional_left != optional_distinct
	assert CycleWrap{CycleValue(OptionalCycleBranch{})} == CycleWrap{CycleValue(OptionalCycleBranch{})}
	println('ok')
}
"

fn test_interface_equality_helpers_preserve_values_and_cycles() {
	root := os.join_path(os.vtmp_dir(), 'interface_eq_semantics_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	bin := os.join_path(root, 'main')
	os.write_file(src, interface_eq_semantic_source)!
	compile := os.exec([@VEXE, '-nocache', '-o', bin, src])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const struct_eq_vexe = @VEXE

const struct_eq_source = "module main

struct Leaf {
	name   string
	values []int
}

struct Branch {
	left  Leaf
	right ?&Leaf
	tags  map[string]int
}

struct Tree {
mut:
	root     Branch
	branches []Branch
	id       int
}

struct Point {
	x int
	y int
}

struct NeverCompared {
	inner Branch
}

// Big is larger than tcc's arm64 backend can pass by value.
struct Big {
mut:
	bytes [5000]u8
	leaf  Leaf
}

fn unused_compare(a NeverCompared, b NeverCompared) bool {
	return a == b
}

fn main() {
	leaf := Leaf{
		name:   'a'
		values: [1, 2]
	}
	other := Leaf{
		name:   'a'
		values: [1, 2]
	}
	t1 := Tree{
		root:     Branch{
			left:  leaf
			right: &other
			tags:  {
				'k': 1
			}
		}
		branches: [Branch{
			left: leaf
		}]
		id:       7
	}
	t2 := Tree{
		root:     Branch{
			left:  other
			right: &leaf
			tags:  {
				'k': 1
			}
		}
		branches: [Branch{
			left: other
		}]
		id:       7
	}
	mut t3 := t2
	t3.branches = [Branch{
		left: Leaf{
			name: 'b'
		}
	}]
	p1 := Point{1, 2}
	p2 := Point{1, 2}
	never := NeverCompared{}
	mut big1 := &Big{
		leaf: leaf
	}
	mut big2 := &Big{
		leaf: other
	}
	println(t1 == t2)
	println(t1 != t3)
	println(t1.root == t2.root)
	println(p1 == p2)
	println(never.inner.left.name.len)
	println(big1 == big2)
	big2.bytes[4999] = 1
	println(big1 == big2)
	big1.bytes[4999] = 1
	big1.leaf = Leaf{
		values: [3]
	}
	println(big1 == big2)
}
"

fn struct_eq_paths() (string, string, string) {
	dir := os.join_path(os.vtmp_dir(), 'struct_eq_helper_codegen_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	return os.join_path(dir, 'main.v'), os.join_path(dir, 'main.c'), os.join_path(dir, 'main')
}

// struct_eq_c_function returns the body of a generated helper, skipping its prototype.
fn struct_eq_c_function(source string, name string) string {
	mut pos := 0
	for {
		start := source.index_after('bool ${name}(', pos) or { return '' }
		line_end := source.index_after('\n', start) or { return '' }
		if source[start..line_end].trim_space().ends_with('{') {
			end := source.index_after('\n}\n', line_end) or { return '' }
			return source[line_end..end]
		}
		pos = line_end
	}
	return ''
}

fn test_struct_equality_compares_nested_aggregates_through_helpers() {
	src, c_file, _ := struct_eq_paths()
	os.write_file(src, struct_eq_source) or { panic(err) }
	compile := os.exec([struct_eq_vexe, '-nocache', '-o', c_file, src])
	assert compile.exit_code == 0, compile.output
	c := os.read_file(c_file) or { panic(err) }
	tree := struct_eq_c_function(c, '__v3_struct_eq_Tree__v3_program')
	branch := struct_eq_c_function(c, '__v3_struct_eq_Branch__v3_program')
	leaf := struct_eq_c_function(c, '__v3_struct_eq_Leaf__v3_program')
	assert tree.len > 0, 'missing Tree helper'
	assert branch.len > 0, 'missing Branch helper'
	assert leaf.len > 0, 'missing Leaf helper'
	// Helpers take both structs by reference instead of copying them.
	assert c.contains('bool __v3_struct_eq_Tree__v3_program(main__Tree* __struct_eq_a, main__Tree* __struct_eq_b)')
	// Each helper compares its own fields and calls the helper of a nested struct
	// instead of expanding the nested fields again.
	assert tree.contains('__v3_struct_eq_Branch__v3_program(')
	assert !tree.contains('values') && !tree.contains('tags')
	assert branch.contains('__v3_struct_eq_Leaf__v3_program(')
	assert !branch.contains('values')
	assert leaf.contains('values')
	// A flat struct stays inline, and a struct compared only in an unused
	// function gets no helper.
	assert !c.contains('__v3_struct_eq_Point')
	assert !c.contains('__v3_struct_eq_NeverCompared')
}

fn test_struct_equality_through_helpers_keeps_deep_semantics() {
	src, _, bin := struct_eq_paths()
	os.write_file(src, struct_eq_source) or { panic(err) }
	compile := os.exec([struct_eq_vexe, '-nocache', '-o', bin, src])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	// Different `right` pointers to equal leaves compare equal by value.
	assert run.output.trim_space().split_into_lines() == ['true', 'true', 'true', 'true', '0',
		'true', 'false', 'false']
}
