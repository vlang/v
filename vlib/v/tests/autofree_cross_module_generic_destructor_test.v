import os

// A generic container instantiated with a type from another module must call
// that type's destructor with the type's own module prefix, not the
// container's (issue 34588).
const box_module_source = 'module box

pub struct Box[T] {
pub mut:
	value T
}
'

const box_app_source = 'import box

struct Resource {
	id int
}

@[unsafe]
fn (mut r Resource) free() {
	println("resource freed")
}

fn main() {
	{
		b := box.Box[Resource]{
			value: Resource{id: 7}
		}
		println(b.value.id)
	}
	println("after")
}
'

fn test_cross_module_generic_destructor_uses_the_element_module() {
	root := os.join_path(os.vtmp_dir(), 'autofree_cross_module_generic_${os.getpid()}')
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'modules', 'box'))!
	os.mkdir_all(os.join_path(root, 'app'))!
	os.write_file(os.join_path(root, 'modules', 'box', 'box.v'), box_module_source)!
	os.write_file(os.join_path(root, 'app', 'main.v'), box_app_source)!
	path := '${os.join_path(root, 'modules')}|@vlib|@vmodules'
	out := os.exec([@VEXE, '-ownership', '-autofree', '-gc', 'none', '-path', path, 'run',
		os.join_path(root, 'app', 'main.v')])
	assert out.exit_code == 0, out.output
	assert out.output.contains('resource freed'), out.output
}
