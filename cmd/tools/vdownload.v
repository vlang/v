import os
import log
import time
import flag
import net.http
import crypto.sha1
import crypto.sha256
import crypto.sha3

struct Context {
mut:
	show_help           bool
	show_sha1           bool
	show_sha256         bool
	show_sha3_256       bool
	target_folder       string
	output              string
	continue_on_failure bool
	retries             int
	delay               time.Duration
	urls                []string
	should_run          bool
	delete_after_run    bool
}

const vexe = os.real_path(os.getenv_opt('VEXE') or { @VEXE })

fn main() {
	log.use_stdout()
	mut ctx := Context{}
	mut fp := flag.new_flag_parser(os.args#[1..])
	fp.application(os.file_name(os.executable()))
	fp.version('0.0.1')
	fp.description('Download files from http/https servers, given their URLs.')
	fp.arguments_description('URL1 URL2 ...')
	fp.limit_free_args_to_at_least(1)!
	ctx.show_help = fp.bool('help', `h`, false, 'Show this help screen.')
	ctx.target_folder = fp.string('target-folder', `t`, '.',
		'The target folder, where the file will be stored. It will be created, if it does not exist. Default is current folder.')
	ctx.output = fp.string('output', `o`, '',
		'Write output to the given file, instead of inferring it from the last URL path segment, excluding the query and fragment. All intermediate folders will be created, if they do not exist.')
	ctx.show_sha1 = fp.bool('sha1', `1`, false, 'Show the SHA1 hash of the downloaded file.')
	ctx.show_sha256 = fp.bool('sha256', `2`, false, 'Show the SHA256 hash of the downloaded file.')
	ctx.show_sha3_256 = fp.bool('sha3-256', `3`, false,
		'Show the SHA3-256 (Keccak) hash of the downloaded file.')
	ctx.continue_on_failure = fp.bool('continue', `c`, false,
		'Continue on download failures. If you download 5 URLs, and several of them fail, continue without error. False by default.')
	ctx.retries = fp.int('retries', `r`, 10,
		'Retries after the first attempt. Use 0 for a single attempt. Default: 10.')
	ctx.delay = time.Duration(u64(fp.float('delay', `d`, 1.0,
		'Delay in seconds before each retry. The default is 1 second.') * time.second))
	ctx.should_run = fp.bool('run', `R`, false,
		'Run the downloaded file after printing any requested hashes.')
	ctx.delete_after_run = fp.bool('delete-after-run', `D`, false,
		'Delete the downloaded script/program, after it has been run.')
	if ctx.show_help {
		println(fp.usage())
		exit(0)
	}
	ctx.urls = fp.finalize() or {
		eprintln('Error: ${err}')
		exit(1)
	}
	if ctx.retries < 0 {
		eprintln('Error: --retries must be nonnegative.')
		exit(1)
	}
	attempts := u64(ctx.retries) + 1
	if ctx.target_folder != '.' {
		ctx.target_folder = ctx.target_folder.replace('\\', '/')
		os.mkdir_all(ctx.target_folder) or {
			eprintln('Can not create target folder `${ctx.target_folder}` . Error: ${err}.')
			exit(1)
		}
		os.chdir(ctx.target_folder)!
		ctx.target_folder = os.getwd()
	}
	if ctx.output != '' {
		odir := os.dir(ctx.output)
		os.mkdir_all(odir) or {}
	}
	sw := time.new_stopwatch()
	mut errors := 0
	mut downloaded := 0
	downloader := if os.is_atty(1) > 0 {
		&http.Downloader(http.TerminalStreamingDownloader{})
	} else {
		&http.Downloader(http.SilentStreamingDownloader{})
	}
	for idx, url in ctx.urls {
		fname := if ctx.output != '' {
			ctx.output
		} else {
			url.all_before('?').all_before('#').all_after_last('/')
		}
		fpath := if os.is_abs_path(fname) { fname.clone() } else { '${ctx.target_folder}/${fname}' }
		mut success := false
		log.info('Downloading [${idx + 1}/${ctx.urls.len}] from url: ${url} to ${fpath} ...')
		for attempt := u64(1); attempt <= attempts; attempt++ {
			if attempt > 1 {
				time.sleep(ctx.delay)
			}
			http.download_file_with_progress(url.clone(), fname.clone(), downloader: downloader) or {
				log.error('    attempt ${attempt}/${attempts}, failed downloading from url: ${url}. Error: ${err}.')
				continue
			}
			if fs := os.stat(fname.clone()) {
				if fs.size == 0 {
					log.error('    attempt ${attempt}/${attempts}, got an empty (0 byte) file from url: ${url}.')
					continue
				}
			}
			success = true
			break
		}
		if !success {
			log.error('Failed to download from url: ${url}.')
			errors++
			if ctx.continue_on_failure {
				continue
			} else {
				break
			}
		}
		downloaded++
		fstat := os.stat(fname.clone())!
		log.info(' Finished downloading file: ${fpath} .')
		log.info('                      size: ${fstat.size} bytes')

		if ctx.show_sha256 || ctx.show_sha1 || ctx.show_sha3_256 {
			fbytes := os.read_bytes(fname)!
			if ctx.show_sha1 {
				mut digest1 := sha1.new()
				digest1.write(fbytes)!
				mut sum1 := digest1.sum([])
				hash1 := sum1.hex()
				log.info('                      SHA1: ${hash1}')
			}
			if ctx.show_sha256 {
				mut digest256 := sha256.new()
				digest256.write(fbytes)!
				mut sum256 := digest256.sum([])
				hash256 := sum256.hex()
				log.info('                    SHA256: ${hash256}')
			}
			if ctx.show_sha3_256 {
				hash3_256 := sha3.sum256(fbytes).hex()
				log.info('                  SHA3-256: ${hash3_256}')
			}
		}
		if ctx.should_run {
			run_cmd := '${os.quoted_path(vexe)} run ${os.quoted_path(fpath.clone())}'
			log.info(' Executing: ${run_cmd}')
			os.system_args([vexe, 'run', fpath.clone()])
		}
		if ctx.delete_after_run {
			log.info(' Removing: ${fpath}')
			os.rm(fpath) or {}
		}
	}
	println('Downloaded: ${downloaded} file(s) . Elapsed time: ${sw.elapsed()} . Errors: ${errors} .')
	if !ctx.continue_on_failure && errors > 0 {
		exit(1)
	}
}
