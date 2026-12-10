module main

import os
import crypto.sha256
import testing
import v.util.vtest
import v.pref

struct SelfTestShard {
	index int
	count int = 1
}

fn self_test_shard_from_env() !SelfTestShard {
	count_text := os.getenv('VTEST_SELF_SHARD_COUNT')
	index_text := os.getenv('VTEST_SELF_SHARD_INDEX')
	if count_text == '' && index_text == '' {
		return SelfTestShard{}
	}
	count := count_text.int()
	index := index_text.int()
	if count < 1 || count.str() != count_text || index < 0 || index.str() != index_text
		|| index >= count {
		return error('VTEST_SELF_SHARD_INDEX and VTEST_SELF_SHARD_COUNT must be decimal integers with 0 <= index < count')
	}
	return SelfTestShard{
		index: index
		count: count
	}
}

fn self_test_shard_for_file(path string, count int) int {
	// Checkout-relative paths give every runner the same assignment.
	relative_path := path[vroot.len + 1..].replace('\\', '/')
	digest := sha256.sum256(relative_path.bytes())
	mut hash := u64(0)
	for byte in digest[..8] {
		hash = (hash << 8) | u64(byte)
	}
	return int(hash % u64(count))
}

struct SelfTestChunk {
	key            string
	files          []SelfTestShardFile
	weight         int
	needs_autofree bool
}

struct SelfTestShardFile {
	path           string
	source         string
	weight         int
	needs_autofree bool
}

struct SelfTestShardPlan {
	assignments map[string]int
	sources     map[string]string
}

// self_test_shards assigns `files`, every test file of the checkout below the tested
// folders, to `count` shards. The runner builds the tests of one module in one folder
// into shared binaries of up to testing.test_module_batch_size() files (other tests in
// binaries of up to testing.test_batch_size() files), compiling the module
// once for each. Shards get whole chunks in decreasing order of weight. The
// weight is normally the file count and includes estimated runtime for
// instrumented tests. When sharing the autofree compiler, pin its probes together and
// reserve the cost of building it once. All runners compute the same assignment and
// keep the sources for their own shard so the test session can reuse them.
fn self_test_shards(files []string, shard SelfTestShard, estimate_cost bool, share_autofree bool) SelfTestShardPlan {
	main_chunk_size := if testing.test_batch_size() > 1 { testing.test_batch_size() } else { 1 }
	module_chunk_size := if testing.test_module_batch_size() > 1 {
		testing.test_module_batch_size()
	} else {
		1
	}
	mut sorted := files.clone()
	sorted.sort()
	mut groups := map[string][]SelfTestShardFile{}
	mut group_keys := []string{}
	for file in sorted {
		source := os.read_file(file) or { '' }
		module_name := self_test_source_module(source)
		group := if module_name in ['', 'main'] {
			vtest.test_import_group(source)
		} else {
			''
		}
		key := os.dir(file[vroot.len + 1..]).replace('\\', '/') + '\n' + group + '\n' + module_name
		if key !in groups {
			group_keys << key
		}
		groups[key] << SelfTestShardFile{
			path:           file
			source:         source
			weight:         if estimate_cost { testing.test_file_weight(source) } else { 1 }
			needs_autofree: share_autofree && testing.test_file_starts_autofree_compiler(source)
		}
	}
	mut chunks := []SelfTestChunk{}
	for key in group_keys {
		group := groups[key]
		// The key ends with the module of the files: none, or `main`, for programs.
		key_module := key.all_after_last('\n')
		chunk_size := if key_module in ['', 'main'] { main_chunk_size } else { module_chunk_size }
		for start := 0; start < group.len; start += chunk_size {
			end := if start + chunk_size < group.len { start + chunk_size } else { group.len }
			files_in_chunk := group[start..end]
			mut weight := 0
			for file in files_in_chunk {
				weight += file.weight
			}
			chunks << SelfTestChunk{
				key:            '${key}#${start / chunk_size}'
				files:          files_in_chunk
				weight:         weight
				needs_autofree: files_in_chunk.any(it.needs_autofree)
			}
		}
	}
	chunks.sort_with_compare(fn (a &SelfTestChunk, b &SelfTestChunk) int {
		if a.needs_autofree != b.needs_autofree {
			return if a.needs_autofree { -1 } else { 1 }
		}
		if a.weight != b.weight {
			return b.weight - a.weight
		}
		return compare_strings(a.key, b.key)
	})
	mut loads := []int{len: shard.count}
	if chunks.len > 0 && chunks[0].needs_autofree {
		loads[0] = testing.test_unit_compiler_build_weight
	}
	mut assignments := map[string]int{}
	mut sources := map[string]string{}
	for chunk in chunks {
		mut target := 0
		if !chunk.needs_autofree {
			for index in 1 .. shard.count {
				if loads[index] < loads[target] {
					target = index
				}
			}
		}
		loads[target] += chunk.weight
		for file in chunk.files {
			assignments[file.path] = target
			if target == shard.index && file.source != '' {
				sources[file.path] = file.source
			}
		}
	}
	return SelfTestShardPlan{
		assignments: assignments
		sources:     sources
	}
}

// self_test_source_module returns the module declared in the test source, or '' if absent.
fn self_test_source_module(source string) string {
	// The clause comes before any code: read lines only up to the first other one.
	mut start := 0
	for start < source.len {
		end := source.index_after_('\n', start)
		line_end := if end < 0 { source.len } else { end }
		clean := source[start..line_end].trim_space()
		start = line_end + 1
		if clean.len == 0 || clean.starts_with('//') || clean.starts_with('@[') {
			continue
		}
		if clean.starts_with('module ') {
			return clean.all_after('module ').all_before('//').trim_space()
		}
		break
	}
	return ''
}

// self_test_may_select reports whether a runner can select the file at `path` as a test
// (see self_test_matches_filename) on some host.
fn self_test_may_select(path string) bool {
	name := os.file_name(path)
	return name.ends_with('.v') && name.contains('_test.')
}

struct Config {
	run_just_essential     bool   = '${os.getenv('VTEST_JUST_ESSENTIAL')}${os.getenv('VTEST_SANDBOXED_PACKAGING')}' != ''
	is_musl_ci             bool   = os.getenv('V_CI_MUSL') != ''
	is_ubuntu_musl_ci      bool   = os.getenv('V_CI_UBUNTU_MUSL') != ''
	is_sandboxed_packaging bool   = os.getenv('VTEST_SANDBOXED_PACKAGING') != ''
	github_job             string = os.getenv('GITHUB_JOB')
mut:
	test_dirs         []string = ['cmd', 'vlib']
	is_asan_compiler  bool
	is_msan_compiler  bool
	is_ubsan_compiler bool
	// Options relating to the v command itself (passed in the prefix) `v [...args] test-self`.
	werror             bool
	sanitize_memory    bool
	sanitize_address   bool
	sanitize_undefined bool
}

const vroot = os.dir(os.real_path(os.getenv_opt('VEXE') or { @VEXE }))

const temporarily_disabled_self_test_vlib_dirs = ['v/compiler_tests']

const essential_list = [
	'cmd/tools/vvet/vet_test.v',
	'cmd/tools/vdoc/document/doc_test.v',
	'vlib/arrays/arrays_test.v',
	'vlib/bitfield/bitfield_test.v',
	//
	'vlib/builtin/int_test.v',
	'vlib/builtin/array_test.v',
	'vlib/builtin/float_test.v',
	'vlib/builtin/byte_test.v',
	'vlib/builtin/rune_test.v',
	'vlib/builtin/builtin_test.c.v',
	'vlib/builtin/map_of_floats_test.v',
	'vlib/builtin/string_int_test.v',
	'vlib/builtin/utf8_test.v',
	'vlib/builtin/map_test.v',
	'vlib/builtin/string_test.v',
	'vlib/builtin/sorting_test.v',
	'vlib/builtin/gated_array_string_test.v',
	'vlib/builtin/isnil_test.v',
	'vlib/builtin/string_match_glob_test.v',
	'vlib/builtin/string_strip_margin_test.v',
	//
	'vlib/cli/command_test.v',
	'vlib/crypto/md5/md5_test.v',
	'vlib/dl/dl_test.v',
	'vlib/encoding/base64/base64_test.v',
	'vlib/encoding/utf8/validate/encoding_utf8_test.v',
	'vlib/encoding/utf8/utf8_util_test.v',
	'vlib/flag/flag_test.v',
	'vlib/json2/tests/json_module_compatibility_test/json_decode_test.v',
	'vlib/math/math_test.v',
	'vlib/net/tcp_test.v',
	'vlib/net/http/http_test.v',
	'vlib/net/http/server_test.v',
	'vlib/net/http/request_test.v',
	'vlib/io/io_test.v',
	'vlib/io/os_file_reader_test.v',
	'vlib/os/process_test.v',
	'vlib/os/file_test.v',
	'vlib/os/notify/notify_test.c.v',
	'vlib/os/filepath_test.v',
	'vlib/os/environment_test.v',
	'vlib/os/glob_test.v',
	'vlib/os/os_test.c.v',
	'vlib/rand/random_numbers_test.v',
	'vlib/rand/wyrand/wyrand_test.v',
	'vlib/runtime/runtime_test.v',
	'vlib/semver/semver_test.v',
	'vlib/sync/stdatomic/atomic_test.v',
	'vlib/sync/thread_test.v',
	'vlib/sync/waitgroup_test.v',
	'vlib/sync/pool/pool_test.v',
	'vlib/strings/builder_test.v',
	'vlib/strconv/atof_test.c.v',
	'vlib/strconv/atoi_test.v',
	'vlib/strconv/f32_f64_to_string_test.v',
	'vlib/strconv/format_test.v',
	'vlib/strconv/number_to_base_test.v',
	'vlib/time/time_test.v',
	'vlib/toml/tests/toml_test.v',
	'vlib/v/compiler_errors_test.v',
	'vlib/v/slow_tests/inout/compiler_test.v',
	'vlib/json2/tests/json2_test.v',
]
const skip_with_fsanitize_memory = [
	'do_not_remove',
	'cmd/tools/vpm/dependency_test.v', // known flaky, for fsanitize_memory, due to using mbedtls
	'cmd/tools/vpm/install_test.v', // known flaky, for fsanitize_memory, due to using mbedtls
	'cmd/tools/vpm/install_version_input_test.v', // known flaky, for fsanitize_memory, due to using mbedtls
	'cmd/tools/vpm/install_version_test.v', // known flaky, for fsanitize_memory, due to using mbedtls
	'cmd/tools/vpm/update_test.v', // known flaky, for fsanitize_memory, due to using mbedtls
	// These integration tests enter uninstrumented EGL/Mesa drivers, whose internal
	// allocations MSan cannot track (libEGL fails in scandir64 during initialization).
	// Keep CPU canvas tests instrumented; canvas CI, ASan and UBSan still run these.
	'vlib/gg/canvas/gpu_context_linux_test.c.v',
	'vlib/gg/canvas/gpu_surface_linux_test.v',
	'vlib/gg/canvas/gpu_surface_test.v',
	'vlib/net/tcp_simple_client_server_test.v',
	'vlib/net/http/cookie_test.v',
	'vlib/net/http/http_test.v',
	'vlib/net/http/http_proxy_test.v',
	'vlib/net/http/http_proxy_origin_form_test.v', // -d use_openssl: uninstrumented libcrypto trips MSan in OPENSSL_init_ssl
	'vlib/net/http/status_test.v',
	'vlib/net/http/header_test.v',
	'vlib/net/http/server_test.v',
	'vlib/net/http/transport_test.v', // mbedtls TLS 1.3 handshake trips MSan in thirdparty bignum code
	'vlib/net/mbedtls/mbedtls_head_with_content_length_test.v',
	'vlib/net/ssl/ssl_read_all_test.v',
	'vlib/net/udp_test.v',
	'vlib/net/tcp_test.v',
	'vlib/context/onecontext/onecontext_test.v', // spawn + channels + IError default field; tripped by MSan padding tracking
	'vlib/orm/orm_test.v',
	'vlib/orm/orm_sql_or_blocks_test.v',
	'vlib/orm/orm_create_and_drop_test.v',
	'vlib/orm/orm_dynamic_test.v',
	'vlib/orm/orm_insert_test.v',
	'vlib/orm/orm_insert_reserved_name_test.v',
	'vlib/orm/orm_sum_type_insert_test.v',
	'vlib/orm/orm_fn_calls_test.v',
	'vlib/orm/orm_last_id_test.v',
	'vlib/orm/orm_string_interpolation_in_where_test.v',
	'vlib/orm/orm_interface_test.v',
	'vlib/orm/orm_mut_db_test.v',
	'vlib/orm/orm_null_test.v',
	'vlib/orm/orm_result_test.v',
	'vlib/orm/orm_custom_operators_test.v',
	'vlib/orm/orm_fk_test.v',
	'vlib/orm/orm_nested_struct_test.v',
	'vlib/orm/orm_references_test.v',
	'vlib/orm/orm_option_array_test.v',
	'vlib/orm/orm_option_time_test.v',
	'vlib/orm/orm_order_by_custom_field_test.v',
	'vlib/orm/orm_serial_attribute_test.v',
	'vlib/orm/orm_option_subselect_test.v',
	'vlib/orm/orm_save_test.v',
	'vlib/orm/orm_upsert_test.v',
	'vlib/orm/orm_func_test.v',
	'vlib/db/driver_test.v', // MSan flags uninstrumented sqlite3BtreeOpen in libsqlite3.so
	'vlib/db/sqlite/sqlite_test.v',
	'vlib/db/sqlite/sqlite_orm_test.v',
	'vlib/db/sqlite/sqlite_comptime_field_test.v',
	'vlib/db/sqlite/parent_child_test.v',
	'vlib/db/sqlite/sqlite_vfs_lowlevel_test.v',
	'vlib/db/sqlite/sqlite_f32_test.v',
	'vlib/v/tests/orm_enum_test.v',
	'vlib/v/tests/orm_sub_struct_test.v',
	'vlib/v/tests/orm_sub_array_struct_test.v',
	'vlib/v/tests/orm_generic_struct_select_test.v',
	'vlib/v/tests/orm_joined_tables_select_test.v',
	'vlib/v/tests/orm_if_expr_value_test.v',
	'vlib/v/tests/orm_option_field_issue_18333_test.v',
	'vlib/v/tests/sql_statement_inside_fn_call_test.v',
	'vlib/v/tests/orm_stmt_wrong_return_checking_test.v',
	'vlib/v/tests/orm_table_name_test.v',
	'vlib/v/tests/orm_array_field_test.v',
	'vlib/v/tests/orm_bulk_insert_update_test.v', // MSan flags uninstrumented sqlite3BtreeOpen in libsqlite3.so
	'vlib/v/tests/orm_handle_error_for_select_from_not_created_table_test.v',
	'vlib/v/tests/orm_create_several_tables_test.v',
	'vlib/v/tests/orm_update_test.v',
	'vlib/v/tests/orm_or_test.v',
	'vlib/net/http/request_test.v',
	'vlib/net/http/response_test.v',
	'vlib/net/websocket/websocket_test.v',
	'vlib/net/smtp/smtp_test.v',
	'vlib/v/tests/websocket_logger_interface_should_compile_test.v',
	'vlib/v/tests/fns/fn_literal_type_test.v',
	'vlib/v/tests/unions/union_implementing_interface_test.v',
	'vlib/x/async/timeout_test.v', // spawn + channels + IError default field; tripped by MSan padding tracking
	'vlib/x/sessions/tests/db_store_test.v',
]
const skip_with_fsanitize_address = [
	'do_not_remove',
	'vlib/compress/zstd/zstd_test.v', // ASan reports leaks from zstd library
	'vlib/crypto/argon2/argon2_test.v', // ASan flags large alloc on test setup
	'vlib/gg/text_rendering_test.v', // depends on freetype/font assets not available under sanitize CI
	'vlib/net/mbedtls/mbedtls_read_timeout_test.v', // network timing test, ASan-incompatible
	'vlib/net/websocket/websocket_test.v',
	'vlib/orm/orm_create_and_drop_test.v',
	'vlib/orm/orm_insert_test.v',
	'vlib/orm/orm_insert_reserved_name_test.v',
	'vlib/orm/orm_sum_type_insert_test.v',
	'vlib/orm/orm_references_test.v',
	'vlib/v/tests/websocket_client_default_read_timeout_test.v', // network timing
	'vlib/v/tests/websocket_logger_interface_should_compile_test.v',
	'vlib/v/tests/orm_enum_test.v',
	'vlib/v/tests/orm_sub_array_struct_test.v',
	'vlib/v/tests/orm_handle_error_for_select_from_not_created_table_test.v',
	'vlib/v/tests/orm_create_several_tables_test.v',
	'vlib/v/tests/orm_update_test.v',
	'vlib/v/tests/orm_or_test.v',
	'vlib/v/tests/shared_library_system_link_test.v', // ASan keeps Boehm GC symbols visible, breaking the export-symbol assertion
	'vlib/veb/sse/sse_test.v', // long-lived event stream + sockets, ASan flake
]
const skip_with_fsanitize_undefined = [
	'do_not_remove',
	'vlib/crypto/argon2/argon2_test.v', // UBSan flags shift in argon2 reference impl
	'vlib/orm/orm_create_and_drop_test.v',
	'vlib/orm/orm_insert_test.v',
	'vlib/orm/orm_insert_reserved_name_test.v',
	'vlib/orm/orm_sum_type_insert_test.v',
	'vlib/orm/orm_references_test.v',
	'vlib/v/tests/orm_enum_test.v',
	'vlib/v/tests/orm_sub_array_struct_test.v',
	'vlib/v/tests/orm_handle_error_for_select_from_not_created_table_test.v',
	'vlib/v/tests/orm_create_several_tables_test.v',
	'vlib/v/tests/orm_update_test.v',
	'vlib/v/tests/orm_or_test.v',
	'vlib/v/tests/project_with_cpp_code/compiling_cpp_files_with_a_cplusplus_compiler_test.c.v', // fails compilation with: undefined reference to vtable for __cxxabiv1::__function_type_info'
	'vlib/v/tests/shared_library_system_link_test.v', // UBSan keeps Boehm GC symbols visible, breaking the export-symbol assertion
	'vlib/yaml/yaml_conformance_test.v', // upstream libyaml-style integer overflow flagged by UBSan
]
const skip_on_ubuntu_musl = [
	'do_not_remove',
	'vlib/arrays/parallel/parallel_test.v',
	'vlib/builtin/js/array_test.js.v',
	// crypto.ecdsa (and net.quic, which imports it -- added for
	// https://github.com/vlang/v/issues/27675) needs Ubuntu's system
	// OpenSSL dev headers, which are built against glibc. Fixing the -I
	// flag (ecdsa.c.v was pointing one directory too deep, `.../openssl`
	// instead of `.../include` -- masked everywhere else by /usr/include
	// being on every other compiler's implicit default search path, which
	// musl-gcc's -nostdinc removes) only gets past the __has_include()
	// check; the actual headers then transitively pull in glibc's own
	// <stdio.h>/<time.h>/<limits.h>, which conflict at the type level
	// with musl's parallel headers already active via musl-gcc's own
	// -isystem wrapper (confirmed directly: __gnuc_va_list/__time64_t
	// undefined, va_list/__BYTE_ORDER redefined incompatibly). Same root
	// cause as the pg/sqlite entry below -- a glibc-targeted dev package
	// is not usable from a musl-gcc build without a musl-native OpenSSL.
	// Add any NEW net.quic/crypto.ecdsa test file here too.
	'vlib/crypto/ecdsa/ecdsa_p256_ecdh_test.v',
	'vlib/net/quic/coalesce_test.v',
	'vlib/net/quic/crypto_stream_test.v',
	'vlib/net/quic/frame_test.v',
	'vlib/net/quic/handshake_confirm_test.v',
	'vlib/net/quic/header_protection_test.v',
	'vlib/net/quic/header_test.v',
	'vlib/net/quic/initial_exchange_test.v',
	'vlib/net/quic/initial_secrets_test.v',
	'vlib/net/quic/key_update_test.v',
	'vlib/net/quic/packet_number_space_test.v',
	'vlib/net/quic/packet_number_test.v',
	'vlib/net/quic/packet_protection_test.v',
	'vlib/net/quic/retry_test.v',
	'vlib/net/quic/tls13_certificate_chain_test.v',
	'vlib/net/quic/tls13_certificate_test.v',
	'vlib/net/quic/tls13_client_hello_test.v',
	'vlib/net/quic/tls13_handshake_test.v',
	'vlib/net/quic/tls13_keyschedule_test.v',
	'vlib/net/quic/tls13_messages_test.v',
	'vlib/net/quic/tls13_quiche_vector_test.v',
	'vlib/net/quic/tls13_server_hello_test.v',
	'vlib/net/quic/transport_parameters_test.v',
	'vlib/net/quic/varint_test.v', // pure V, no OpenSSL of its own -- but V compiles net.quic as one package, so a sibling file's #include failure still fails this file's build
	'vlib/net/quic/version_negotiation_test.v',
	'vlib/db/pg_sqlite_consistency_test.v', // pg + sqlite dev headers pull in glibc-only sys/cdefs.h on musl-gcc
	'vlib/db/sqlite/sqlite_test.v',
	'vlib/db/sqlite/sqlite_orm_test.v',
	'vlib/db/sqlite/sqlite_comptime_field_test.v',
	'vlib/db/sqlite/sqlite_vfs_lowlevel_test.v',
	'vlib/db/sqlite/parent_child_test.v',
	'vlib/db/sqlite/sqlite_f32_test.v',
	'vlib/gg/draw_rect_empty_test.v', // sokol.sapp needs X11/Xlib.h, not installed in the musl Docker image
	'vlib/gg/text_rendering_test.v',
	'vlib/gg/multiwindow_render_runtime_contract_test.v', // same sokol.sapp/X11/Xlib.h gap as the two entries above
	'vlib/gg/multiwindow_services_contract_test.v',
	'vlib/gg/multiwindow_gl_readback_helpers_d_gg_multiwindow_test.v',
	'vlib/gg/multiwindow_wayland_services_d_gg_multiwindow_test.v',
	'vlib/x/multiwindow/service_native_win32_no_flag_test.v',
	'vlib/orm/orm_test.v',
	'vlib/orm/orm_sql_or_blocks_test.v',
	'vlib/orm/orm_create_and_drop_test.v',
	'vlib/orm/orm_dynamic_test.v',
	'vlib/orm/orm_insert_test.v',
	'vlib/orm/orm_insert_reserved_name_test.v',
	'vlib/orm/orm_sum_type_insert_test.v',
	'vlib/orm/orm_fn_calls_test.v',
	'vlib/orm/orm_null_test.v',
	'vlib/orm/orm_last_id_test.v',
	'vlib/orm/orm_string_interpolation_in_where_test.v',
	'vlib/orm/orm_interface_test.v',
	'vlib/orm/orm_mut_db_test.v',
	'vlib/orm/orm_result_test.v',
	'vlib/orm/orm_custom_operators_test.v',
	'vlib/orm/orm_fk_test.v',
	'vlib/orm/orm_nested_struct_test.v',
	'vlib/orm/orm_references_test.v',
	'vlib/orm/orm_option_array_test.v',
	'vlib/orm/orm_option_time_test.v',
	'vlib/orm/orm_order_by_custom_field_test.v',
	'vlib/orm/orm_serial_attribute_test.v',
	'vlib/orm/orm_option_subselect_test.v',
	'vlib/orm/orm_func_test.v',
	'vlib/orm/orm_module_table_prefix/orm_module_table_prefix_test.v',
	'vlib/orm/orm_where_in_test.v',
	'vlib/v/tests/concurrency/shared_nested_lock_runtime_test.v', // nested shared lock times out on the musl image
	'vlib/v/tests/orm_bulk_insert_update_test.v',
	'vlib/v/tests/orm_enum_test.v',
	'vlib/v/tests/orm_if_expr_value_test.v',
	'vlib/v/tests/orm_sub_struct_test.v',
	'vlib/v/tests/orm_sub_array_struct_test.v',
	'vlib/v/tests/orm_joined_tables_select_test.v',
	'vlib/v/tests/orm_stmt_wrong_return_checking_test.v',
	'vlib/v/tests/orm_table_name_test.v',
	'vlib/v/tests/orm_array_field_test.v',
	'vlib/v/tests/orm_handle_error_for_select_from_not_created_table_test.v',
	'vlib/v/tests/orm_create_several_tables_test.v',
	'vlib/v/tests/orm_update_test.v',
	'vlib/v/tests/orm_or_test.v',
	'vlib/v/tests/shared_library_system_link_test.v', // musl libc.so is not a regular DSO; -lc shared link fails with hidden atexit
	'vlib/v/tests/sql_statement_inside_fn_call_test.v',
	'vlib/v/tests/websocket_logger_interface_should_compile_test.v',
	'vlib/v/tests/fns/fn_literal_type_test.v',
	'vlib/clipboard/clipboard_test.v',
	'vlib/net/http/request_test.v',
	'vlib/net/http/http_proxy_test.v', // pulls in libssl headers that include glibc-only sys/cdefs.h
	'vlib/net/websocket/websocket_test.v',
	'vlib/net/http/header_test.v',
	'vlib/net/http/server_test.v',
	'vlib/net/http/response_test.v',
	'vlib/net/smtp/smtp_test.v',
	'vlib/net/http/cookie_test.v',
	'vlib/net/http/status_test.v',
	'vlib/x/sessions/tests/db_store_test.v',
	'vlib/veb/tests/veb_app_test.v',
	'vlib/ncurses/ncurses_test.v',
	'vlib/v/tests/fixed_array_update_c_struct_alias_test.v',
]

// On Linux, every file of gg.canvas includes EGL/OpenGL and FreeType headers. The musl
// Docker image has neither for musl-gcc (`EGL/egl.h: No such file or directory`), so
// none of the module's tests can compile there.
const skip_dirs_on_ubuntu_musl = [
	'vlib/sokol/audio', // requires musl-native ALSA headers
	'vlib/sokol/gfx', // sokol_app.h requires musl-native OpenGL and X11 headers
	'vlib/sokol/sapp', // the sapp module includes sokol_app.h, which needs X11/Xlib.h
	'vlib/gg/canvas',
]

// FastC's tests compile and link its C output with direct `cc`/`clang` calls and
// POSIX-only assumptions (no `-municode` for its `wmain`, `/` paths, ...). Until they
// are ported, they are not run on Windows; fastc_ci.yml still checks that FastC builds
// and runs a program there.
const skip_dirs_on_windows = ['v/gen/fastc']

fn Config.init(vargs []string, targs []string) !Config {
	mut cfg := Config{}
	for arg in vargs {
		match arg {
			'-Werror', '-cstrict' {
				cfg.werror = true
			}
			else {}
		}

		// Match -fsanitize prefix, since CI may pass combined values like
		// `-fsanitize=address,pointer-compare,pointer-subtract`.
		if arg.starts_with('-fsanitize=') {
			vals := arg.all_after('=').split(',')
			if 'memory' in vals {
				cfg.sanitize_memory = true
			}
			if 'address' in vals {
				cfg.sanitize_address = true
			}
			if 'undefined' in vals {
				cfg.sanitize_undefined = true
			}
		}
	}
	if targs.len == 0 {
		return cfg
	}
	mut tdirs := []string{}
	mut errs := []string{}
	for arg in targs {
		match arg {
			'-asan-compiler', '--asan-compiler' {
				cfg.is_asan_compiler = true
			}
			'-msan-compiler', '--msan-compiler' {
				cfg.is_msan_compiler = true
			}
			'-ubsan-compiler', '--ubsan-compiler' {
				cfg.is_ubsan_compiler = true
			}
			else {
				if arg.starts_with('-') {
					errs << 'error: unknown flag `${arg}`'
					continue
				}
				if !os.is_dir(os.join_path(vroot, arg)) {
					errs << 'error: failed to find directory `${arg}`'
					continue
				}
				tdirs << arg
			}
		}
	}
	if errs.len > 0 {
		return error(errs.join_lines())
	}
	if tdirs.len > 0 {
		cfg.test_dirs = tdirs
	}
	return cfg
}

fn self_test_matches_filename(path string, node_present bool) bool {
	if path.ends_with('_test.v') || path.ends_with('_test.c.v')
		|| (node_present && path.ends_with('_test.js.v')) {
		return true
	}
	name := os.file_name(path)
	if !name.ends_with('.v') || name.count('.') != 2 {
		return false
	}
	stem := name.all_before_last('.v')
	if !stem.all_before_last('.').ends_with('_test') {
		return false
	}
	suffix := stem.all_after_last('.')
	if pref.suffix_is_backend_name(suffix) {
		return false
	}
	if arch := pref.arch_from_string(suffix) {
		return arch == pref.host_arch()
	}
	return false
}

fn main() {
	unbuffer_stdout()
	os.chdir(vroot)!
	shard := self_test_shard_from_env() or {
		eprintln(err)
		exit(1)
	}
	args_idx := os.args.index('test-self')
	if args_idx < 0 {
		eprintln('vtest-self: could not find `test-self` in os.args: ${os.args}')
		exit(1)
	}
	mut vargs := os.args[1..args_idx].clone()
	requested_args := os.split_args(os.getenv('VFLAGS')) or { panic(err) }
	// Apply environment flags to test compilation without leaking them into nested builds.
	if vargs.len < requested_args.len || vargs[..requested_args.len] != requested_args {
		vargs = requested_args.clone()
		vargs << os.args[1..args_idx]
	}
	os.unsetenv('VFLAGS')
	targs := os.args#[args_idx + 1..]
	cfg := Config.init(vargs, targs) or {
		eprintln(err)
		exit(1)
	}
	// dump(cfg)
	mut title := 'testing: ${cfg.test_dirs.join(', ')}'
	if shard.count > 1 {
		title += ' (shard ${shard.index + 1}/${shard.count})'
	}
	mut tpaths := map[string]bool{}
	mut tpaths_ref := &tpaths
	// Every test file of the checkout, whichever this host selects: what the shards
	// are computed from (see self_test_shards).
	mut shard_paths := []string{}
	mut shard_paths_ref := &shard_paths
	node_present := testing.is_node_present()
	for dir in cfg.test_dirs {
		os.walk(os.join_path(vroot, dir), fn [mut tpaths_ref, mut shard_paths_ref, node_present] (p string) {
			if self_test_matches_filename(p, node_present) {
				unsafe {
					tpaths_ref[p] = true
				}
			}
			if self_test_may_select(p) && !p.contains('testdata' + os.path_separator) {
				unsafe {
					shard_paths_ref << p
				}
			}
		})
	}
	shard_plan := if shard.count > 1 {
		self_test_shards(shard_paths, shard, cfg.sanitize_memory || cfg.is_msan_compiler,
			cfg.is_msan_compiler && !cfg.sanitize_memory)
	} else {
		SelfTestShardPlan{}
	}
	mut all_test_files := tpaths.keys()
	if cfg.run_just_essential {
		all_test_files = essential_list.map(os.join_path(vroot, it))
	}
	mut tsession := testing.new_test_session(vargs.map(self_test_argument(it)).join(' '), true)
	tsession.exec_mode = .compile_and_run
	tsession.files << all_test_files.filter(!it.contains('testdata' + os.path_separator)
		&& (shard.count == 1 || (shard_plan.assignments[it] or { self_test_shard_for_file(it, shard.count) }) == shard.index))
	// The compiler tests have their own driver, so they are excluded from `v test-self`.
	for test_dir in temporarily_disabled_self_test_vlib_dirs {
		// `test_dir` is written with `/`; the test paths use the platform separator.
		test_path := test_dir.replace('/', os.path_separator)
		dir_fragment := '${os.path_separator}vlib${os.path_separator}${test_path}${os.path_separator}'
		tsession.skip_files << tsession.files.filter(it.contains(dir_fragment))
	}
	$if windows {
		for test_dir in skip_dirs_on_windows {
			test_path := test_dir.replace('/', os.path_separator)
			dir_fragment := '${os.path_separator}vlib${os.path_separator}${test_path}${os.path_separator}'
			tsession.skip_files << tsession.files.filter(it.contains(dir_fragment))
		}
	}
	if vtest.skip_ownership_autofree_tests() {
		tsession.skip_files << tsession.files.filter(vtest.is_ownership_autofree_test(it))
	}
	if cfg.werror {
		tsession.custom_defines << 'self_werror'
	}
	if cfg.sanitize_memory {
		tsession.skip_files << skip_with_fsanitize_memory
		tsession.custom_defines << 'self_sanitize_memory'
	}
	if cfg.sanitize_address {
		tsession.skip_files << skip_with_fsanitize_address
		tsession.custom_defines << 'self_sanitize_address'
	}
	if cfg.sanitize_undefined {
		tsession.skip_files << skip_with_fsanitize_undefined
		tsession.custom_defines << 'self_sanitize_undefined'
	}
	if cfg.is_asan_compiler {
		tsession.custom_defines << 'self_asan_compiler'
	}
	if cfg.is_msan_compiler {
		tsession.custom_defines << 'self_msan_compiler'
	}
	if cfg.is_ubsan_compiler {
		tsession.custom_defines << 'self_ubsan_compiler'
	}
	if cfg.is_sandboxed_packaging {
		tsession.custom_defines << 'self_sandboxed_packaging'
	}
	if cfg.is_ubuntu_musl_ci {
		tsession.skip_files << skip_on_ubuntu_musl
		for dir in skip_dirs_on_ubuntu_musl {
			dir_prefix := os.join_path(vroot, dir) + os.path_separator
			tsession.skip_files << tsession.files.filter(it.starts_with(dir_prefix))
		}
		tsession.custom_defines << 'self_ubuntu_musl_ci'
	}
	// dump(tsession.skip_files)
	mut unavailable_files := tsession.files.filter(!os.exists(it))
	unavailable_files << tsession.skip_files.filter(it != 'do_not_remove' && !os.exists(it))
	if unavailable_files.len > 0 {
		for f in unavailable_files {
			eprintln('error: failed to find file: ${f}')
		}
		exit(1)
	}
	tsession.skip_files = tsession.skip_files.map(os.abs_path)
	if cfg.is_msan_compiler && os.getenv('VTEST_LIST_UNITS') == '' {
		warm_selected_autofree_compiler(tsession.vexe, tsession.files, tsession.skip_files,
			shard_plan.sources)
	}
	tsession.session_start(title)
	tsession.test_with_sources(shard_plan.sources)
	tsession.session_stop(title)
	flush_stdout()
	if tsession.benchmark.nfail > 0 {
		eprintln('\nError: failed ${tsession.benchmark.nfail} times.\n')
		exit(1)
	}
}

// warm_selected_autofree_compiler builds the ownership compiler that `-autofree` delegates to,
// when a selected test starts it, before any test runs. In the MemorySanitizer jobs the launcher
// builds that helper with -prod and Clang -O2, which takes most of a test's time limit on a CI
// runner. A test killed during the build leaves nothing cached, so the next one starts again.
fn warm_selected_autofree_compiler(vexe string, files []string, skip_files []string, sources map[string]string) {
	mut skipped := map[string]bool{}
	for file in skip_files {
		skipped[file] = true
	}
	mut needed := false
	for file in files {
		if skipped[os.abs_path(file)] {
			continue
		}
		source := sources[file] or { os.read_file(file) or { continue } }
		if testing.test_file_starts_autofree_compiler(source) {
			needed = true
			break
		}
	}
	if !needed {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'vtest_self_autofree_${os.getpid()}')
	os.mkdir_all(dir) or { return }
	defer {
		os.rmdir_all(dir) or {}
	}
	probe := os.join_path(dir, 'probe.v')
	os.write_file(probe, 'fn main() {}\n') or { return }
	// The C output is enough: only the delegated compiler is wanted from this call.
	res := os.exec([vexe, '-autofree', '-gc', 'none', '-o', os.join_path(dir, 'probe.c'), probe])
	if res.exit_code != 0 {
		eprintln('warning: could not build the ownership compiler before the tests:\n${res.output}')
	}
}

fn self_test_argument(arg string) string {
	if arg != '' && !arg.contains_any(' \t\r\n\\\'"') {
		return arg
	}
	return '"' + arg.replace('\\', '\\\\').replace('"', '\\"') + '"'
}
