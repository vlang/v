import os
import strconv
import strings
import time

const usage = 'usage: vlto_bench [options]

Measures the LTO versus non-LTO tradeoff for one large generated C
translation unit: end-to-end compile+link wall time, binary size and
program runtime.

Options:
  -copies N    number of @[noinline] u64 mixing functions (default 200)
  -pairs N     measured alternating pairs per variant (default 3)
  -cc NAME     C compiler to use: gcc or clang (default gcc)
  -mode MODE   small, large or both (default small)
               small: -prod          versus -prod -cflags -fno-lto
               large: -prod -O2      versus -prod -O2 -cflags -fno-lto
                      (the >= 8 MiB single-unit path)
  -data-mib N  generated data section in MiB (default 0 for small,
               9 for large; enough to cross the 8 MiB threshold)
  -outdir DIR  new artifact directory, must not exist (default: a new
               directory under the system temp dir)
  -keep        keep generated sources, C output and binaries
  -dry-run     only generate the workload; no compiler is invoked
  -h, --help   print this help

Protocol: one warmup compile per variant, then N pairs with the variant
order alternated. The same source, output directory and C compiler are
used for both variants. Program runtime is the median of 3 executions.
'

const large_unit_threshold = u64(8 * 1024 * 1024)
const data_chunk_bytes = 64 * 1024
const runtime_runs = 3
const hex_digits = '0123456789abcdef'

struct Config {
mut:
	copies   int    = 200
	pairs    int    = 3
	cc       string = 'gcc'
	mode     string = 'small'
	data_mib int    = -1
	outdir   string
	keep     bool
	dry_run  bool
}

struct Variant {
	name  string
	flags []string
}

struct Sample {
	order      string
	compile_ms f64
	size_bytes u64
	run_ms     f64
}

struct VariantResult {
	name string
mut:
	samples []Sample
}

struct ModeResult {
	mode     string
	c_size   u64
	copies   int
	data_mib int
mut:
	lto    VariantResult
	no_lto VariantResult
}

struct Metrics {
	compile_ms f64
	size_bytes f64
	run_ms     f64
}

struct RunSample {
	ms     f64
	output string
}

fn main() {
	cfg := parse_args(os.args[1..]) or {
		eprintln(err.msg())
		exit(2)
	}
	run(cfg) or {
		eprintln('vlto_bench: ${err.msg()}')
		exit(1)
	}
}

fn parse_args(args []string) !Config {
	mut cfg := Config{}
	mut i := 0
	for i < args.len {
		arg := args[i]
		match arg {
			'-h', '--help' {
				println(usage)
				exit(0)
			}
			'-keep' {
				cfg.keep = true
				i++
			}
			'-dry-run' {
				cfg.dry_run = true
				i++
			}
			'-copies', '-pairs', '-cc', '-mode', '-data-mib', '-outdir' {
				if i + 1 >= args.len {
					return error('missing value for ${arg}')
				}
				value := args[i + 1]
				match arg {
					'-copies' {
						cfg.copies = strconv.atoi(value) or {
							return error('invalid -copies value `${value}`')
						}
					}
					'-pairs' {
						cfg.pairs = strconv.atoi(value) or {
							return error('invalid -pairs value `${value}`')
						}
					}
					'-cc' {
						cfg.cc = value
					}
					'-mode' {
						cfg.mode = value
					}
					'-data-mib' {
						cfg.data_mib = strconv.atoi(value) or {
							return error('invalid -data-mib value `${value}`')
						}
						if cfg.data_mib < 0 || cfg.data_mib > 512 {
							return error('-data-mib must be between 0 and 512')
						}
					}
					'-outdir' {
						cfg.outdir = value
					}
					else {}
				}
				i += 2
			}
			else {
				return error('unknown option `${arg}`; run with -h for help')
			}
		}
	}
	if cfg.copies < 1 {
		return error('-copies must be at least 1')
	}
	if cfg.pairs < 1 || cfg.pairs > 50 {
		return error('-pairs must be between 1 and 50')
	}
	if cfg.cc !in ['gcc', 'clang'] {
		return error('-cc must be gcc or clang')
	}
	if cfg.mode !in ['small', 'large', 'both'] {
		return error('-mode must be small, large or both')
	}
	if cfg.outdir == '' {
		cfg.outdir = os.join_path(os.temp_dir(), 'vlto_bench_${os.getpid()}_${time.now().unix()}')
	}
	cfg.outdir = os.abs_path(cfg.outdir)
	return cfg
}

fn (cfg Config) data_mib_for(mode string) int {
	if cfg.data_mib >= 0 {
		return cfg.data_mib
	}
	return if mode == 'large' { 9 } else { 0 }
}

fn run(cfg Config) ! {
	// Cleanup removes this entire directory. Never reuse an existing tree,
	// even in dry-run mode, since generated files could overwrite its contents.
	os.mkdir_all(os.dir(cfg.outdir))!
	os.mkdir(cfg.outdir, mode: 0o700) or {
		return error('cannot create new artifact directory ${cfg.outdir}: ${err}')
	}
	modes := if cfg.mode == 'both' { ['small', 'large'] } else { [cfg.mode] }
	if cfg.dry_run {
		for mode in modes {
			data_mib := cfg.data_mib_for(mode)
			dir := os.join_path(cfg.outdir, mode)
			os.mkdir_all(dir)!
			src := os.join_path(dir, 'workload.v')
			text := generate_workload(cfg.copies, data_mib)
			os.write_file(src, text)!
			println('${mode}: wrote ${src} (${text.len} bytes, copies=${cfg.copies}, data=${data_mib} MiB)')
		}
		println('dry run: no compiler invoked; artifacts kept in ${cfg.outdir}')
		return
	}
	println('V: ${v_version()}')
	println('C compiler: ${cfg.cc} (${cc_version(cfg.cc)})')
	println('artifacts: ${cfg.outdir}')
	println('')
	mut results := []ModeResult{}
	for mode in modes {
		results << run_mode(cfg, mode)!
	}
	for result in results {
		print_table(result)
	}
	print_conclusions(results)
	if !cfg.keep {
		os.rmdir_all(cfg.outdir) or {}
	}
}

fn run_mode(cfg Config, mode string) !ModeResult {
	dir := os.join_path(cfg.outdir, mode)
	os.mkdir_all(dir)!
	data_mib := cfg.data_mib_for(mode)
	src := os.join_path(dir, 'workload.v')
	os.write_file(src, generate_workload(cfg.copies, data_mib))!
	gen_c := os.join_path(dir, 'workload.c')
	c_size := measure_c_size(src, gen_c)!
	variants := variants_for(mode, cfg.cc)
	mut result := ModeResult{
		mode:     mode
		c_size:   c_size
		copies:   cfg.copies
		data_mib: data_mib
		lto:      VariantResult{ name: 'LTO' }
		no_lto:   VariantResult{ name: 'no-LTO' }
	}
	// One warmup compile per variant, so caches and the C compiler's own
	// state are equal before the first measured pair.
	for variant in variants {
		compile_once(src, binary_path(dir, variant), variant.flags)!
	}
	for pair in 0 .. cfg.pairs {
		order_label := if pair % 2 == 0 { 'LTO first' } else { 'no-LTO first' }
		ordered := if pair % 2 == 0 { variants } else { variants.reverse() }
		mut outputs := map[string]string{}
		for variant in ordered {
			bin := binary_path(dir, variant)
			compile_ms := compile_once(src, bin, variant.flags)!
			size_bytes := os.file_size(bin)
			run_sample := run_binary(bin)!
			outputs[variant.name] = run_sample.output
			sample := Sample{
				order:      order_label
				compile_ms: compile_ms
				size_bytes: size_bytes
				run_ms:     run_sample.ms
			}
			if variant.name == 'LTO' {
				result.lto.samples << sample
			} else {
				result.no_lto.samples << sample
			}
		}
		if outputs['LTO'] != outputs['no-LTO'] {
			return error('the LTO and no-LTO binaries printed different output:
  LTO:    ${outputs['LTO']}
  no-LTO: ${outputs['no-LTO']}')
		}
	}
	return result
}

fn variants_for(mode string, cc string) []Variant {
	return [
		Variant{
			name:  'LTO'
			flags: variant_flags(mode, true, cc)
		},
		Variant{
			name:  'no-LTO'
			flags: variant_flags(mode, false, cc)
		},
	]
}

fn variant_flags(mode string, lto bool, cc string) []string {
	mut flags := ['-prod']
	if mode == 'large' {
		flags << '-O2'
	}
	if !lto {
		flags << '-cflags'
		flags << '-fno-lto'
	}
	flags << '-cc'
	flags << cc
	return flags
}

fn binary_path(dir string, variant Variant) string {
	name := variant.name.replace('-', '_').to_lower_ascii()
	mut ext := ''
	$if windows {
		ext = '.exe'
	}
	return os.join_path(dir, 'bench_${name}${ext}')
}

fn measure_c_size(src string, gen_c string) !u64 {
	os.rm(gen_c) or {}
	res := os.exec([@VEXE, '-o', gen_c, src])
	if res.exit_code != 0 {
		return error('C generation failed (exit ${res.exit_code}):
${res.output}')
	}
	if !os.exists(gen_c) {
		return error('C generation reported success but ${gen_c} does not exist')
	}
	return os.file_size(gen_c)
}

fn compile_once(src string, bin string, flags []string) !f64 {
	os.rm(bin) or {}
	mut args := [@VEXE]
	for flag in flags {
		args << flag
	}
	args << '-o'
	args << bin
	args << src
	start := time.now()
	res := os.exec(args)
	elapsed_us := time.since(start).microseconds()
	if res.exit_code != 0 {
		return error('compile failed (exit ${res.exit_code}): ${args.join(' ')}
${res.output}')
	}
	if !os.exists(bin) {
		return error('compile reported success but ${bin} does not exist')
	}
	return f64(elapsed_us) / 1000.0
}

fn run_binary(bin string) !RunSample {
	mut times := []f64{}
	mut output := ''
	for _ in 0 .. runtime_runs {
		start := time.now()
		res := os.exec([bin])
		elapsed_ms := f64(time.since(start).microseconds()) / 1000.0
		if res.exit_code != 0 {
			return error('running ${bin} failed (exit ${res.exit_code}):
${res.output}')
		}
		output = res.output.trim_space()
		times << elapsed_ms
	}
	return RunSample{
		ms:     median(times)
		output: output
	}
}

fn generate_workload(copies int, data_mib int) string {
	mut b := strings.new_builder(1 << 20)
	b.write_string('// generated by cmd/tools/vlto_bench.v
')

	b.write_string('
const mix_seed = u64(0x123456789abcdef)

')
	for i in 0 .. copies {
		b.write_string('
@[noinline; ignore_overflow]
fn mix_${i}(x u64) u64 {
	mut y := x ^ (x >> 30)
	y = y * u64(0x5851f42d4c957f2d)
	y = y ^ (y >> 27)
	y = y * u64(0x14057b7ef767814f)
	return y ^ (y >> 31)
}
')
	}
	chunks := data_mib * 1024 * 1024 / data_chunk_bytes
	for c in 0 .. chunks {
		b.write_string('
const data_chunk_${c} = \'')
		mut x := u64(c) + 1
		for _ in 0 .. data_chunk_bytes {
			x = (x * 1664525 + 1013904223) & 0xffffffff
			b.write_u8(hex_digits[int((x >> 24) & 0xf)])
		}
		b.write_string("'")
	}
	b.write_string('

fn main() {
	mut acc := mix_seed
')
	for i in 0 .. copies {
		b.write_string('	acc = mix_${i}(acc)
')
	}
	b.write_string('	println(acc)
')
	if chunks > 0 {
		b.write_string('	mut data_acc := u64(0)
')
		b.write_string('	for chunk in [')
		for c in 0 .. chunks {
			if c > 0 {
				b.write_string(', ')
			}
			b.write_string('data_chunk_${c}')
		}
		b.write_string('] {
')
		b.write_string('		for i in 0 .. chunk.len {
')
		b.write_string('			data_acc = ((data_acc << 5) | (data_acc >> 59)) ^ u64(chunk[i])
')
		b.write_string('		}
')
		b.write_string('	}
')
		b.write_string('	println(data_acc)
')
	}
	b.write_string('}
')
	return b.str()
}

fn metrics(vr VariantResult) Metrics {
	mut compile := []f64{}
	mut size := []f64{}
	mut run_ms := []f64{}
	for s in vr.samples {
		compile << s.compile_ms
		size << f64(s.size_bytes)
		run_ms << s.run_ms
	}
	return Metrics{
		compile_ms: median(compile)
		size_bytes: median(size)
		run_ms:     median(run_ms)
	}
}

fn median(values []f64) f64 {
	if values.len == 0 {
		return 0
	}
	mut sorted := values.clone()
	sorted.sort()
	mid := sorted.len / 2
	if sorted.len % 2 == 1 {
		return sorted[mid]
	}
	return (sorted[mid - 1] + sorted[mid]) / 2.0
}

fn print_table(r ModeResult) {
	println('### ${r.mode} mode')
	println('')
	mut note := ''
	if r.mode == 'large' && r.c_size < large_unit_threshold {
		note = ' **below the 8 MiB large-unit threshold**'
	}
	println('copies: ${r.copies}; data: ${r.data_mib} MiB; generated C: ${size_str(r.c_size)}${note}')
	println('')
	println('| pair | order | LTO compile | no-LTO compile | LTO size | no-LTO size | LTO run | no-LTO run |')
	println('| ---: | :--- | ---: | ---: | ---: | ---: | ---: | ---: |')
	for i in 0 .. r.lto.samples.len {
		a := r.lto.samples[i]
		b := r.no_lto.samples[i]
		println('| ${i + 1} | ${a.order} | ${a.compile_ms:.1f} ms | ${b.compile_ms:.1f} ms | ${size_str(a.size_bytes)} | ${size_str(b.size_bytes)} | ${a.run_ms:.2f} ms | ${b.run_ms:.2f} ms |')
	}
	lm := metrics(r.lto)
	nm := metrics(r.no_lto)
	println('| median | | ${lm.compile_ms:.1f} ms | ${nm.compile_ms:.1f} ms | ${size_str(u64(lm.size_bytes))} | ${size_str(u64(nm.size_bytes))} | ${lm.run_ms:.2f} ms | ${nm.run_ms:.2f} ms |')
	println('')
	println('compile is the full V invocation (parse, C generation, C compile and link).')
	println('run is process wall time, so it includes startup; treat small differences as noise.')
	println('')
}

fn print_conclusions(results []ModeResult) {
	for r in results {
		lm := metrics(r.lto)
		nm := metrics(r.no_lto)
		mut parts := []string{}
		parts << comparison('compile+link', lm.compile_ms, nm.compile_ms, 'costs', 'saves', 0)
		parts << size_comparison(lm.size_bytes, nm.size_bytes)
		parts << comparison('runtime', lm.run_ms, nm.run_ms, 'costs', 'saves', 5.0)
		println('${r.mode}: ' + parts.join('; ') + '.')
	}
}

fn comparison(label string, lto f64, no_lto f64, costs string, saves string, noise_floor f64) string {
	delta := percent(no_lto, lto)
	if abs_f64(delta) < 2.0 || abs_f64(lto - no_lto) < noise_floor {
		return '${label} is within noise'
	}
	if delta > 0 {
		return 'LTO ${costs} ${delta:.1f}% ${label}'
	}
	return 'LTO ${saves} ${-delta:.1f}% ${label}'
}

fn size_comparison(lto f64, no_lto f64) string {
	delta := percent(no_lto, lto)
	if abs_f64(delta) < 2.0 {
		return 'binary size is within 2%'
	}
	if delta < 0 {
		return 'LTO shrinks the binary by ${-delta:.1f}%'
	}
	return 'LTO grows the binary by ${delta:.1f}%'
}

fn percent(reference f64, value f64) f64 {
	if reference == 0 {
		return 0
	}
	return (value - reference) / reference * 100.0
}

fn abs_f64(x f64) f64 {
	return if x < 0 { -x } else { x }
}

fn size_str(bytes u64) string {
	if bytes >= 1024 * 1024 {
		return '${f64(bytes) / (1024.0 * 1024.0):.2f} MiB'
	}
	return '${f64(bytes) / 1024.0:.1f} KiB'
}

fn v_version() string {
	res := os.exec([@VEXE, 'version'])
	if res.exit_code != 0 {
		return 'unknown'
	}
	return res.output.trim_space()
}

fn cc_version(cc string) string {
	res := os.exec([cc, '--version'])
	if res.exit_code != 0 {
		return 'unknown'
	}
	lines := res.output.split_into_lines()
	if lines.len == 0 {
		return 'unknown'
	}
	return lines[0].trim_space()
}
