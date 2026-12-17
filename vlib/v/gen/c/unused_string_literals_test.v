module c

import os
import strings
import v.cmdexec
import v.flat
import v.tempname
import v.types

fn test_unused_reserved_table_has_no_string_definitions() {
	for split in [false, true] {
		mut g := FlatGen.new()
		g.cache_split = split
		g.reserve_string('unused table literal')
		g.string_literals()
		output := g.sb.str()
		assert !output.contains('unused table literal'), output
		assert !output.contains('_SL(_str_'), output
	}
}

fn test_reserved_string_literals_are_emitted_only_after_use() {
	for stable in [false, true] {
		for split in [false, true] {
			mut g := FlatGen.new()
			g.cache_stable_symbols = stable
			g.cache_split = split
			// Cross multiple usage-bitmap words without changing the reserved IDs.
			for i in 0 .. 130 {
				assert g.reserve_string('reserved literal ${i}') == i
			}
			for i in [0, 63, 64, 129] {
				assert g.intern_string('reserved literal ${i}') == i
			}
			g.string_literals()
			output := g.sb.str()
			for i in 0 .. 130 {
				assert output.contains('"reserved literal ${i}"') == (i in [0, 63, 64, 129]), output
			}
		}
	}
}

fn test_parallel_literal_prefix_uses_final_body_demand() {
	for stable in [false, true] {
		mut g := FlatGen.new()
		g.cache_stable_symbols = stable
		values := ['unused prefix first', 'required prefix literal', 'unused prefix last']
		mut rendered := FlatGen.new()
		rendered.cache_stable_symbols = stable
		mut offsets := []int{}
		for i, value in values {
			assert g.reserve_string(value) == i
			offsets << rendered.sb.len
			rendered.write_string_literal_def(i, value)
		}
		offsets << rendered.sb.len
		g.parallel_string_literal_defs = rendered.sb.str()
		g.parallel_string_literal_count = values.len
		g.parallel_str_lit_offsets = offsets
		// Body workers discover demand after the declaration task has escaped the
		// prefix. They can use a prefix ID and append a novel literal in one build.
		assert g.intern_string('required prefix literal') == 1
		assert g.intern_string('required late literal') == 3
		g.string_literals()
		output := g.sb.str()
		assert !output.contains('unused prefix first'), output
		assert !output.contains('unused prefix last'), output
		assert output.contains('"required prefix literal"'), output
		assert output.contains('"required late literal"'), output
		assert output.contains('_str_1'), output
		assert output.contains('_str_3'), output
	}
}

fn unused_string_worker_gen(scoped bool) &FlatGen {
	mut a := &flat.FlatAst{}
	mut tc := types.TypeChecker.new(a)
	mut g := FlatGen.new()
	g.a = a
	g.tc = &tc
	g.scope_parallel_workers = scoped
	return &g
}

fn test_used_string_literals_survive_worker_id_remapping() {
	$if !v3_no_parallel ? {
		for scoped in [false, true] {
			for split in [false, true] {
				mut g := unused_string_worker_gen(scoped)
				g.cache_split = split
				assert g.reserve_string('unused source literal') == 0
				assert g.reserve_string('shared live literal') == 1
				assert g.intern_string('master live literal') == 2
				mut dispatcher := g.new_parallel_dispatch_worker(1)
				mut batch := dispatcher.new_parallel_worker(0)
				assert batch.intern_string('shared live literal') == 1
				assert batch.reserve_string('unused worker literal') == 3
				assert batch.intern_string('new worker literal') == 4
				dispatcher.absorb_scoped_cgen_batch(batch, false)
				// The worker's new IDs now collide with different master literals.
				assert g.intern_string('new master literal') == 3
				assert g.reserve_string('unused master literal') == 4
				g.merge_parallel_worker(dispatcher)
				g.string_literals()
				output := g.sb.str()
				for value in ['shared live literal', 'master live literal', 'new worker literal',
					'new master literal'] {
					assert output.contains('"${value}"'), output
				}
				for value in ['unused source literal', 'unused worker literal', 'unused master literal'] {
					assert !output.contains('"${value}"'), output
				}
			}
		}
	}
}

fn unused_string_fixture_source() (string, string) {
	mut source := strings.new_builder(24_000)
	source.writeln('module main

struct LiteralDefaults {
	text string = "required struct default"
}

interface Described {
	describe() string
}

fn (value LiteralDefaults) describe() string {
	return value.text
}

fn describe(value Described) string {
	return value.describe()
}

fn unused_literal() string {
	return "UNUSED_FUNCTION_LITERAL_SENTINEL_72813"
}

fn unused_shared_literal() string {
	return "required shared literal"
}

fn shared_literal() string {
	return "required shared literal"
}
')
	mut total := 0
	// More than 128 reachable functions activates parallel C generation.
	for i in 0 .. 160 {
		value := 'required worker literal ${i}'
		total += value.len
		source.writeln('fn live_${i}() string { return "${value}" }')
	}
	source.writeln('fn main() {\n\tmut total := 0')
	for i in 0 .. 160 {
		source.writeln('\ttotal += live_${i}().len')
	}
	source.writeln('\tprintln(total)\n\tprintln(shared_literal())\n\tprintln(describe(LiteralDefaults{}))\n}')
	return source.str(), '${total}\nrequired shared literal\nrequired struct default'
}

fn unused_string_compiler() string {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3')
	return if shared.len > 0 { shared } else { @VEXE }
}

fn test_unused_function_literals_are_omitted_in_serial_parallel_and_cached_builds() ! {
	root := os.join_path(os.vtmp_dir(), 'unused_string_literals_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source, expected := unused_string_fixture_source()
	input := os.join_path(root, 'main.v')
	os.write_file(input, source)!
	c_path := os.join_path(root, 'main.c')
	compiler := unused_string_compiler()
	mut baseline := ''
	for mode in ['serial', 'parallel', 'no_parallel'] {
		mut flags := ['-gc', 'none', '-nocache']
		if mode == 'no_parallel' {
			flags << '-no-parallel'
		}
		flags << ['-o', c_path, input]
		result := cmdexec.run_in_merged_with_env(compiler, flags, '', {
			'VJOBS':             if mode == 'serial' { '1' } else { '4' }
			'SOURCE_DATE_EPOCH': '0'
		})
		assert result.exit_code == 0, result.output
		generated := os.read_file(c_path)!
		assert !generated.contains('UNUSED_FUNCTION_LITERAL_SENTINEL_72813')
		assert generated.contains('required shared literal')
		assert generated.contains('required struct default')
		assert generated.contains('required worker literal 159')
		if mode == 'serial' {
			baseline = generated
		} else {
			assert generated == baseline, '${mode} changed generated C'
		}
	}
	// Cached declarations use stable literal symbols. Exercise both population
	// and reuse so a usage mark lost during a worker merge fails at link or run.
	$if linux || macos {
		binary := os.join_path(root, 'program')
		for phase in ['cold', 'warm'] {
			result := cmdexec.run_in_merged_with_env(compiler, ['-gc', 'none', '-cc', @CCOMPILER,
				'-o', binary, input], '', {
				'VJOBS':                               '4'
				'V3CACHE':                             os.join_path(root, 'cache')
				'V3_INTERNAL_CACHE_FORCE_SOURCE':      ''
				'V3_CACHE_FORCE_SOURCE':               ''
				'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
				'SOURCE_DATE_EPOCH':                   '0'
			})
			assert result.exit_code == 0, '${phase}: ${result.output}'
			run := cmdexec.run(binary, [])
			assert run.exit_code == 0, '${phase}: ${run.output}'
			assert run.output.trim_space() == expected, '${phase}: ${run.output}'
		}
	}
}
