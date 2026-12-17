import os
import flag
import scripting
import vgit

$if windows {
	import v.tempname
}

const tool_version = '0.0.4'
const tool_description = '  Checkout an old version of V and compile it as it was on a specific commit.
|     This tool is useful when you want to discover when something broke.
|     It is also useful when you just want to experiment with an older, historic V.
|
|     The VCOMMIT argument can be a git commit object like HEAD or master and so on.
|     When oldv is used with git bisect, you probably want to use HEAD. For example:
|          git bisect start
|          git bisect bad
|          git checkout known_good_commit
|          git bisect good
|              ## git will automatically checkout a middle commit between the bad and the good
|          cmd/tools/oldv --bisect --command="run commands in oldv folder, to verify if the commit is good or bad
|              ## Examine the results, and either do: ...
|          git bisect good
|              ## ... or do:
|          git bisect bad
|              ## Repeat the above steps, each time running oldv with the same command, then mark the result as good
|              ## or bad until you find the commit where the problem first occurred.
|              ## When you finish, do not forget to do:
|          git bisect reset'.strip_margin()

struct Context {
mut:
	vgo           vgit.VGitOptions
	vgcontext     vgit.VGitContext
	commit_v      string = 'master' // the commit from which you want to produce a working v compiler (this may be a commit-ish too)
	commit_v_hash string // this will be filled from the commit-ish commit_v using rev-list. It IS a commit hash.
	path_v        string // the full path to the v folder inside workdir.
	path_vc       string // the full path to the vc folder inside workdir.
	cmd_to_run    string // the command that you want to run *in* the oldv repo
	cleanup       bool   // should the tool run a cleanup first
	use_cache     bool   // use local cached copies for --vrepo and --vcrepo in
	fresh_tcc     bool   // do use `make fresh_tcc`
	is_bisect     bool   // bisect mode; usage: `cmd/tools/oldv -b -c './v run bug.v'`
	show_vccommit bool   // show the V and VC commits, corresponding to the V commit-ish, that can be used to build V
	cc            string = 'cc' // the C compiler to use for bootstrapping.
	cc_options    string // additional options to pass to the C compiler while bootstrapping.
	cc_ldflags    string // additional linker options to use while bootstrapping.
}

fn (mut c Context) compile_oldv_if_needed() {
	c.vgcontext = vgit.VGitContext{
		workdir:        c.vgo.workdir
		v_repo_url:     c.vgo.v_repo_url
		vc_repo_url:    c.vgo.vc_repo_url
		cc:             c.cc
		cc_options:     c.cc_options
		cc_ldflags:     c.cc_ldflags
		commit_v:       c.commit_v
		path_v:         c.path_v
		path_vc:        c.path_vc
		make_fresh_tcc: c.fresh_tcc
		show_vccommit:  c.show_vccommit
	}
	c.vgcontext.compile_oldv_if_needed()
	c.commit_v_hash = c.vgcontext.commit_v__hash
	if !os.exists(c.vgcontext.vexepath) && c.cmd_to_run.len > 0 {
		// Note: 125 is a special code, that git bisect understands as 'skip this commit'.
		// it is used to inform git bisect that the current commit leads to a build failure.
		exit(125)
	}
}

const cache_oldv_folder = os.join_path(os.cache_dir(), 'oldv')

const cache_oldv_folder_v = os.join_path(cache_oldv_folder, 'v')

const cache_oldv_folder_vc = os.join_path(cache_oldv_folder, 'vc')

fn sync_cache() {
	scripting.verbose_trace(@FN, 'start')
	if !os.exists(cache_oldv_folder) {
		scripting.verbose_trace(@FN, 'creating ${cache_oldv_folder}')
		scripting.mkdir_all(cache_oldv_folder) or {
			scripting.verbose_trace(@FN, '## failed.')
			exit(1)
		}
	}
	scripting.chdir(cache_oldv_folder)
	for reponame in ['v', 'vc'] {
		repofolder := os.join_path(cache_oldv_folder, reponame)
		repo_url := 'https://github.com/vlang/${reponame}'
		scripting.verbose_trace(@FN, 'syncing ${repo_url} to ${repofolder}')
		vgit.clone_or_pull(repo_url, repofolder)
	}
	scripting.verbose_trace(@FN, 'done')
}

fn oldv_required_tools(use_cache bool, cc string) []string {
	mut tools := ['git', 'wc', vgit.tcc_make_command()]
	if os.user_os() == 'windows' {
		if use_cache {
			tools << 'robocopy'
		}
	} else {
		tools << cc
		if use_cache {
			tools << 'rsync'
		}
	}
	return tools
}

fn run_oldv_command(command string) os.Result {
	$if windows {
		// Pass shell code through delayed expansion in a fixed launcher, then let
		// a fresh cmd parse it. Writing the command itself into a batch file would
		// change quoting, percent expansion, and the syntax of `for %i` loops.
		path := os.join_path(os.vtmp_dir(), 'oldv command ${tempname.unique_token()}.cmd')
		os.write_file(path, '@echo off\r\nsetlocal EnableDelayedExpansion\r\n' +
			'cmd.exe /d /v:off /s /c "!V_OLDV_SHELL_COMMAND!"\r\n') or {
			return os.Result{
				exit_code: 1
				output:    err.msg()
			}
		}
		defer {
			os.rm(path) or {}
		}
		previous := os.getenv_opt('V_OLDV_SHELL_COMMAND')
		os.setenv('V_OLDV_SHELL_COMMAND', command.replace('./', '.\\'), true)
		defer {
			if value := previous {
				os.setenv('V_OLDV_SHELL_COMMAND', value, true)
			} else {
				os.unsetenv('V_OLDV_SHELL_COMMAND')
			}
		}
		return os.exec(['cmd.exe', '/d', '/c', path])
	} $else {
		return os.exec(['sh', '-c', command])
	}
}

fn main() {
	// Resetting VEXE here allows for `v run cmd/tools/oldv.v'.
	// the parent V would have set VEXE, which later will
	// affect the V's run from the tool itself.
	os.setenv('VEXE', '', true)

	mut context := Context{}
	context.vgo.workdir = cache_oldv_folder
	mut fp := flag.new_flag_parser(os.args)
	fp.application(os.file_name(os.executable()))
	fp.version(tool_version)
	fp.description(tool_description)
	fp.arguments_description('VCOMMIT')
	fp.skip_executable()
	context.use_cache = fp.bool('cache', `u`, true, 'Use a cache of local repositories for --vrepo and --vcrepo in \$HOME/.cache/oldv/')
	if context.use_cache {
		context.vgo.v_repo_url = cache_oldv_folder_v
		context.vgo.vc_repo_url = cache_oldv_folder_vc
	} else {
		context.vgo.v_repo_url = 'https://github.com/vlang/v'
		context.vgo.vc_repo_url = 'https://github.com/vlang/vc'
	}
	env_cc := os.getenv('CC')
	default_cc := if env_cc == '' { 'cc' } else { env_cc }
	context.cc = fp.string('cc', 0, default_cc, 'Use this C compiler for bootstrapping v.c (defaults to `CC` or `cc`).')
	context.cc_options = fp.string('ccoptions', 0, '', 'Use these C compiler options for bootstrapping v.c (defaults to ``).')
	context.cc_ldflags = fp.string('ldflags', 0, '', 'Use these linker options while bootstrapping (defaults to ``).')
	env_cc_options := os.getenv('OLDV_CCOPTIONS')
	if env_cc_options != '' {
		context.cc_options = env_cc_options
	}
	env_ldflags := os.getenv('OLDV_LDFLAGS')
	if env_ldflags != '' {
		context.cc_ldflags = env_ldflags
	}
	scripting.used_tools_must_exist(oldv_required_tools(context.use_cache, context.cc))
	context.cleanup = fp.bool('clean', 0, false, 'Clean before running (slower).')
	context.fresh_tcc = fp.bool('fresh_tcc', 0, true, 'Do `make fresh_tcc` when preparing a V compiler.')
	context.cmd_to_run = fp.string('command', `c`, '', 'Shell command to run in the old V repo.\n')
	context.show_vccommit = fp.bool('show_VC_commit', 0, false, 'Show the VC commit, that can be used to compile the given V commit, and exit.\n')
	context.is_bisect = fp.bool('bisect', `b`, false, 'Bisect mode. Use the current commit in the repo where oldv is.')

	should_sync := fp.bool('cache-sync', `s`, false, 'Update the local cache')
	if !should_sync && !context.is_bisect {
		fp.limit_free_args(1, 1)!
	}

	////
	commits := vgit.add_common_tool_options(mut context.vgo, mut fp)
	if should_sync {
		sync_cache()
		println('Cache synced, cache folder: ${cache_oldv_folder} .')
		exit(0)
	}
	if context.use_cache {
		if !os.is_dir(cache_oldv_folder_v) || !os.is_dir(cache_oldv_folder_vc) {
			sync_cache()
		}
	}
	if commits.len > 0 {
		context.commit_v = commits[0]
		if context.is_bisect {
			eprintln('In bisect mode, you should not pass any commits, since oldv will use the current one.')
			exit(2)
		}
	} else {
		context.commit_v = scripting.run_args(['git', 'rev-list', '-n1', 'HEAD'])
	}
	if !context.show_vccommit {
		scripting.cprintln('#################  context.commit_v: ${context.commit_v} #####################')
	}
	context.path_v = vgit.normalized_workpath_for_commit(context.vgo.workdir.clone(), context.commit_v)
	context.path_vc = vgit.normalized_workpath_for_commit(context.vgo.workdir.clone(), 'vc')
	os.mkdir_all(context.vgo.workdir) or {
		eprintln('Could not create work folder `${context.vgo.workdir}`: ${err}')
		exit(2)
	}
	if context.cleanup {
		scripting.rmrf(context.path_v)
		scripting.rmrf(context.path_vc)
	}
	context.compile_oldv_if_needed()
	scripting.chdir(context.path_v)
	shorter_hash := context.commit_v_hash[0..10]
	scripting.cprintln('#     v commit hash: ${shorter_hash} | folder: ${context.path_v}')
	if context.cmd_to_run.len > 0 {
		scripting.cprintln_strong('#           command: ${context.cmd_to_run:-34s}')
		cmdres := run_oldv_command(context.cmd_to_run)
		if cmdres.exit_code != 0 {
			scripting.cprintln_strong('#         exit code: ${cmdres.exit_code:-4d}')
		}
		scripting.cprint_strong('#            result: ')
		print(cmdres.output)
		if !cmdres.output.ends_with('\n') {
			println('')
		}
		exit(cmdres.exit_code)
	}
}
