import encoding.binary
import os

fn freestanding_tls_header(data []u8) int {
	assert data.len >= 64
	assert data[..4] == [u8(0x7f), `E`, `L`, `F`]
	assert data[4] == 2 && data[5] == 1
	start := int(binary.little_endian_u64_at(data, 32))
	stride := int(binary.little_endian_u16_at(data, 54))
	count := int(binary.little_endian_u16_at(data, 56))
	mut tls := -1
	for i in 0 .. count {
		entry := start + stride * i
		assert entry >= 0 && entry + 56 <= data.len
		typ := binary.little_endian_u32_at(data, entry)
		assert typ != 3, 'freestanding output must not have an ELF interpreter'
		if typ == 7 { tls = entry }
		if typ == 2 {
			offset := int(binary.little_endian_u64_at(data, entry + 8))
			length := int(binary.little_endian_u64_at(data, entry + 32))
			for j := 0; j + 16 <= length; j += 16 {
				assert binary.little_endian_u64_at(data, offset + j) != 1, 'freestanding output must not have DT_NEEDED libraries'
			}
		}
	}
	assert tls >= 0
	return tls
}

fn test_linux_freestanding_tls_initialization_clone_and_invalid_images() ! {
	$if linux && (amd64 || arm64) {
		work := os.join_path(os.vtmp_dir(), 'freestanding_tls_${os.getpid()}')
		os.mkdir_all(work)!
		defer { os.rmdir_all(work) or {} }
		source := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'freestanding_tls', 'main.v')
		base := [@VEXE, '-freestanding', '-ldflags', '-static', '-gc', 'none', '-enable-globals',
			'-d', 'vlibc']
		msan_job := os.getenv('GITHUB_JOB') == 'sanitize-memory-clang'
		// Exercise the TLS offset with production optimization in the MSan shard.
		roles := if msan_job { ['default', 'offset'] } else { ['default', 'offset', 'prod'] }
		mut original := []u8{}
		mut tls := -1
		for role in roles {
			program := os.join_path(work, role)
			mut command := base.clone()
			if role == 'prod' || (msan_job && role == 'offset') { command << '-prod' }
			if role == 'offset' {
				linker := $if arm64 {
					// AArch64 GNU ld assumes PT_TLS starts at an aligned address.
					// LLD applies the first-byte offset to its TLS relocations.
					os.find_abs_path_of_executable('ld.lld') or {
						eprintln('The AArch64 TLS offset fixture requires ld.lld')
						continue
					}
					'-fuse-ld=lld '
				} $else {
					''
				}
				script := os.join_path(os.dir(source), 'offset.ld')
				// This fixture places TLS among readonly sections deliberately;
				// suppress the linker's unrelated default RELRO grouping.
				command << ['-ldflags', '${linker}-Wl,-T,${script} -Wl,-z,norelro']
			}
			command << ['-o', program, source]
			compiled := os.exec(command)
			assert compiled.exit_code == 0, '${role}: ${compiled.output}'
			data := os.read_bytes(program)!
			header := freestanding_tls_header(data)
			assert binary.little_endian_u64_at(data, header + 48) >= 64
			if role == 'offset' {
				assert binary.little_endian_u64_at(data, header + 16) % 64 == 32
			}
			result := os.exec([program])
			assert result.exit_code == 0, '${role}: ${result.output}'
			assert result.output.trim_space() == 'freestanding TLS passed'
			if role == 'default' {
				original = data.clone()
				tls = header
			}
		}
		for role in ['filesz', 'alignment', 'overflow', 'mapping_failure'] {
			offset, replacement := match role {
				'filesz' {
					tls + 32, binary.little_endian_u64_at(original, tls + 40) + 1
				}
				'alignment' { tls + 48, u64(3) }
				'overflow' { tls + 40, ~u64(0) }
				else { tls + 40, u64(1) << 62 }
			}
			previous := binary.little_endian_u64_at(original, offset)
			binary.little_endian_put_u64_at(mut original, replacement, offset)
			program := os.join_path(work, role)
			os.write_file_array(program, original)!
			// Restore the field so the next fixture starts from the default image.
			binary.little_endian_put_u64_at(mut original, previous, offset)
			os.chmod(program, 0o700)!
			result := os.exec([program])
			assert result.exit_code == 127, '${role}: ${result.output}'
			assert result.output.contains('unable to initialize freestanding TLS'), '${role}: ${result.output}'
		}
		rejected := os.exec([...base, '-cc', 'tcc', '-o', os.join_path(work, 'unsupported'), source])
		assert rejected.exit_code != 0
		assert rejected.output.contains('-freestanding requires a C compiler with native TLS support'), rejected.output
	}
}

fn test_freestanding_shared_library_uses_host_threads_tls() ! {
	$if linux && (amd64 || arm64) {
		work := os.join_path(os.vtmp_dir(), 'freestanding_tls_host_${os.getpid()}')
		os.mkdir_all(work)!
		defer { os.rmdir_all(work) or {} }
		fixtures := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'testdata', 'freestanding_tls')
		library := os.join_path(work, 'libtls.so')
		compiled := os.exec([@VEXE, '-freestanding', '-gc', 'none', '-enable-globals', '-shared',
			'-o', library, os.join_path(fixtures, 'library.v')])
		assert compiled.exit_code == 0, compiled.output
		host := os.join_path(work, 'host')
		linked := os.exec(['cc', '-pthread', '-o', host, os.join_path(fixtures, 'host.c'), '-ldl'])
		assert linked.exit_code == 0, linked.output
		result := os.exec([host, library])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'host threads TLS passed'
	}
}
