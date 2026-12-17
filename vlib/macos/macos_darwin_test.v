module macos

import os
import v.cmdexec

$if macos {
	#flag darwin -framework AppKit

	fn test_point_and_range_constructors() {
		p := point(12.5, -3.25)
		assert p.x == 12.5
		assert p.y == -3.25
		r := range(4, 7)
		assert r.location == 4
		assert r.length == 7
	}

	fn test_typed_range_message_senders() {
		pool := autorelease_pool_new()
		defer {
			release(pool)
		}
		value := msg_id_range(get_class('NSValue'), 'valueWithRange:', range(2, 5))
		result := msg_range(value, 'rangeValue')
		assert result.location == 2
		assert result.length == 5

		text := msg_id_range(nsstring('hello'), 'substringWithRange:', range(1, 3))
		assert utf8_string(text) == 'ell'
		assert responds_to(text, 'substringWithRange:')
		assert msg_bool_id(text, 'isEqualToString:', nsstring('ell'))
	}

	fn test_typed_point_message_senders() {
		pool := autorelease_pool_new()
		defer {
			release(pool)
		}
		shadow := new('NSShadow')
		defer {
			release(shadow)
		}
		msg_void_point(shadow, 'setShadowOffset:', point(1.5, -2.5))
		result := msg_point(shadow, 'shadowOffset')
		assert result.x == 1.5
		assert result.y == -2.5
	}
}

fn test_tcc_bridge_accepts_sdk_with_unguarded_block_declaration() ! {
	tcc_root := os.join_path(@VEXEROOT, 'thirdparty', 'tcc')
	tcc := os.join_path(tcc_root, 'tcc.exe')
	sdk := cmdexec.macos_sdk_root()
	if !os.is_file(tcc) || sdk == '' {
		eprintln('skipping: bundled tcc and a macOS SDK are required')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'objc_bridge_blocks_${os.getpid()}')
	os.mkdir_all(os.join_path(dir, 'objc'))!
	defer { os.rmdir_all(dir) or {} }
	// Older SDKs expose this Blocks declaration even to plain C compilers.
	os.write_file(os.join_path(dir, 'objc', 'runtime.h'), '#ifndef V_TEST_OBJC_RUNTIME_H\n#define V_TEST_OBJC_RUNTIME_H\n#include_next <objc/runtime.h>\nvoid objc_enumerateClasses(const void *image, const char *namePrefix, Protocol *conformingTo, Class subclassing, void (^block)(Class aClass, BOOL *stop));\n#endif\n')!
	source := os.join_path(dir, 'bridge.c')
	os.write_file(source, '#include "${@VEXEROOT}/vlib/macos/objc_bridge.h"\n#include <objc/runtime.h>\n#ifdef objc_enumerateClasses\n#error bridge leaked objc_enumerateClasses macro\n#endif\n')!
	build := cmdexec.run(tcc, ['-B${tcc_root}', '-I${tcc_root}/include', '-I${dir}',
		'-I${sdk}/usr/include', '-c', source, '-o', os.join_path(dir, 'bridge.o')])
	assert build.exit_code == 0, build.output
}
