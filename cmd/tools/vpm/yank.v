// Yanking and unyanking published versions on a VPM registry.
module main

import json2
import net.urllib
import os
import v.vmod

fn vpm_yank_or_unyank(query []string, yank bool) {
	args := os.args[1..]
	if query.len != 1 {
		vpm_error('expected one module version argument, for example `demo@1.0.0`.')
		exit(1)
	}
	action := if yank { 'yank' } else { 'unyank' }
	name, version := split_published_version(query[0])
	if name == '' || version == '' {
		vpm_error('expected a `module@version` argument, for example `demo@1.0.0`.')
		exit(1)
	}
	mut registry := cli_option(args, '--registry')
	if registry == '' {
		registry = os.getenv_opt('VPM_REGISTRY') or { '' }
	}
	if registry == '' {
		vpm_error('`v ${action}` needs a registry.',
			details: 'Pass --registry URL or set VPM_REGISTRY.'
		)
		exit(1)
	}
	token := registry_access_token(registry)
	if token == '' {
		vpm_error('not logged in to ${registry} or ${publish_site_url()}; run `v login` first.')
		exit(1)
	}
	mut repo_url := cli_option(args, '--repository')
	if repo_url == '' {
		repo_url = strip_git_suffix(git_origin_url(os.getwd()))
	}
	if repo_url == '' {
		mod := vmod.from_file('v.mod') or {
			vpm_error('could not determine the repository URL.',
				details: 'Pass --repository https://github.com/<owner>/<repo>.'
			)
			exit(1)
		}
		repo_url = strip_git_suffix(mod.repo_url)
	}
	if repo_url == '' {
		vpm_error('could not determine the repository URL.',
			details: 'Pass --repository https://github.com/<owner>/<repo>.'
		)
		exit(1)
	}
	url := '${normalize_server_url(registry)}/api/modules/${urllib.query_escape(name)}/@v/${urllib.query_escape(version)}/${action}'
	body := json2.encode({
		'repository': repo_url
	})
	if '--dry-run' in args {
		println('POST ${url}')
		println(body)
		return
	}
	resp := vpm_auth_request(.post, url, body, token) or {
		vpm_error('could not ${action} ${name}@${version}: ${err.msg()}')
		exit(1)
	}
	if resp.status_code < 200 || resp.status_code >= 300 {
		vpm_error('${action} failed (${resp.status_code}): ${response_error(resp)}')
		exit(1)
	}
	verb := if yank { 'Yanked' } else { 'Unyanked' }
	println('${verb} ${name}@${version} on ${registry}.')
}

fn split_published_version(value string) (string, string) {
	// Split on the last '@' so a registry-qualified name keeps its own symbol.
	idx := value.last_index('@') or { return '', '' }
	if idx == 0 || idx + 1 >= value.len {
		return '', ''
	}
	return value[..idx], value[idx + 1..]
}
