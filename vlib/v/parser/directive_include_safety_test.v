module parser

import v.pref

fn parse_directive_source(source string) &Parser {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('include_directive_case.v', source)
	return p
}

fn test_include_directive_rejects_traversal_and_absolute_paths() {
	bad := [
		'#include "../../../etc/passwd"\nfn main() {}',
		'#include "/etc/passwd"\nfn main() {}',
		'#include "@VMODROOT/../../outside.h"\nfn main() {}',
		'#include "a.h" "b.h"\nfn main() {}',
	]
	for source in bad {
		p := parse_directive_source(source)
		assert p.diagnostics.any(it.message == 'invalid or unsafe `#include` directive'), p.diagnostics.str()
	}
}

fn test_include_directive_accepts_normal_and_system_includes() {
	good := [
		'#include <stdint.h>\nfn main() {}',
		'#include "local.h" // trailing comment\nfn main() {}',
		'#include "sqlite3.h" # The header is missing. Please install it.\nfn main() {}',
		'# include "sub/other.h" // trailing\nfn main() {}',
		'#include linux <sys/timerfd.h>\nfn main() {}',
		'#include "@VMODROOT/include/helper.h"\nfn main() {}',
		'#include "@VEXEROOT/vlib/builtin/x.h"\nfn main() {}',
	]
	for source in good {
		p := parse_directive_source(source)
		assert p.diagnostics.len == 0, '${source}: ${p.diagnostics.str()}'
	}
}
