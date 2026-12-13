module c

import os
import v.cmdexec

// OpenBSD's <netdb.h> orders `struct addrinfo` like glibc and musl (`ai_addr` before
// `ai_canonname`), unlike Apple, FreeBSD, NetBSD and DragonFly, and defines EAI_SYSTEM
// as -11, like glibc. With the other BSDs' layout, `net` read every resolved address
// from the canonical name pointer.
fn test_headerless_addrinfo_follows_each_platform_netdb_h() {
	$if !macos && !linux {
		return
	}
	mut g := FlatGen.new()
	g.headerless_addrinfo_struct()
	code := g.sb.str()
	addr_first := 'unsigned int ai_addrlen; void* ai_addr; char* ai_canonname;'
	canonname_first := 'unsigned int ai_addrlen; char* ai_canonname; void* ai_addr;'
	cases := {
		'__OpenBSD__':   addr_first
		'__linux__':     addr_first
		'__APPLE__':     canonname_first
		'__FreeBSD__':   canonname_first
		'__NetBSD__':    canonname_first
		'__DragonFly__': canonname_first
	}
	preprocessed := preprocess_netdb_test_cases(code, cases.keys())
	for macro, order in cases {
		output := preprocessed[macro]
		assert output.contains(order), '${macro}: ${output}'
	}
}

fn test_headerless_eai_system_follows_each_platform_netdb_h() {
	$if !macos && !linux {
		return
	}
	mut g := FlatGen.new()
	g.headerless_platform_constants()
	code := g.sb.str() + '\nint eai_system = EAI_SYSTEM;\n'
	cases := {
		'__OpenBSD__':   '-11'
		'__linux__':     '-11'
		'__APPLE__':     '11'
		'__FreeBSD__':   '11'
		'__NetBSD__':    '11'
		'__DragonFly__': '11'
	}
	preprocessed := preprocess_netdb_test_cases(code, cases.keys())
	for macro, value in cases {
		output := preprocessed[macro]
		assert output.contains('int eai_system = ${value};'), '${macro}: ${output}'
	}
}

fn preprocess_netdb_test_cases(code string, macros []string) map[string]string {
	root := os.join_path(os.vtmp_dir(), 'openbsd_netdb_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	mut sources := []string{cap: macros.len}
	for macro in macros {
		source := os.join_path(root, '${macro}.c')
		// Each input starts with its own preprocessor state. The markers
		// associate the combined output with the input that produced it.
		os.write_file(source, '#define ${macro} 1\nnetdb_begin_${macro}\n${code}\nnetdb_end_${macro}\n') or {
			panic(err)
		}
		sources << source
	}
	result := cmdexec.run('cc', ['-E', '-P', '-undef', ...sources])
	assert result.exit_code == 0, result.output
	mut outputs := map[string]string{}
	for macro in macros {
		begin := 'netdb_begin_${macro}\n'
		end := '\nnetdb_end_${macro}'
		assert result.output.contains(begin), '${macro}: ${result.output}'
		output := result.output.all_after(begin)
		assert output.contains(end), '${macro}: ${result.output}'
		outputs[macro] = output.all_before(end)
	}
	return outputs
}
