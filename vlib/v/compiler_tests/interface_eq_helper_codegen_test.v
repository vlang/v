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
