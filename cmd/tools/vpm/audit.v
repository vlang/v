module main

import json2
import os
import semver

// Advisory describes one known security problem in a range of versions of a
// module. Its JSON field names are the ones the registry feed uses, so the same
// document is read from a local file and from the registry's /advisories.json.
pub struct Advisory {
pub:
	id       string
	module   string
	affected string
	severity string
	summary  string
	url      string
}

// AdvisoryMatch is one installed module version affected by one advisory.
pub struct AdvisoryMatch {
pub:
	module   string
	version  string
	advisory Advisory
}

// AuditReport is what auditing a modules directory found.
pub struct AuditReport {
pub mut:
	// checked lists `module@version` for every installed module inspected.
	checked []string
	matches []AdvisoryMatch
	// missing lists explicitly requested modules that are not installed.
	missing []string
	// unchecked lists installed modules whose version could not be determined.
	unchecked []string
}

// exit_code returns the status `v audit` exits with: 1 when at least one
// advisory matched, 0 when none did, like cargo audit and npm audit.
pub fn (report &AuditReport) exit_code() int {
	return if report.matches.len > 0 { 1 } else { 0 }
}

// parse_advisories reads an advisory feed. Every entry must name an id, a
// module and a range the version matcher understands: dropping a malformed
// entry would silently stop reporting a real vulnerability.
fn parse_advisories(data string) ![]Advisory {
	advisories := json2.decode[[]Advisory](data) or {
		return error('the advisory feed is not a JSON array of advisories: ${err.msg()}')
	}
	for i, advisory in advisories {
		label := if advisory.id.trim_space() != '' { advisory.id } else { 'at index ${i}' }
		if advisory.id.trim_space() == '' {
			return error('advisory ${label} has no id')
		}
		if advisory.module.trim_space() == '' {
			return error('advisory `${label}` names no module')
		}
		if advisory.affected.trim_space() == '' {
			return error('advisory `${label}` has no affected range')
		}
		if !semver.is_valid_range(advisory.affected) {
			return error('advisory `${label}` has an invalid affected range `${advisory.affected}`')
		}
	}
	return advisories
}

// load_advisories reads advisories from a local file or an HTTP(S) URL. An
// empty `source` means the registry feed, so a plain `v audit` checks against
// what the configured registry publishes.
fn load_advisories(source string) ![]Advisory {
	location := if source.trim_space() == '' {
		default_advisories_source()
	} else {
		source.trim_space()
	}
	if location == '' {
		return error('no advisory source is configured; pass `--advisories <path-or-url>`')
	}
	data := if location.starts_with('http://') || location.starts_with('https://') {
		if source.trim_space() == '' {
			// The registry's own feed is verified; an explicit URL is the
			// user's choice and is fetched as given.
			fetch_signed_advisories(location)!
		} else {
			fetch_advisories(location)!
		}
	} else {
		path := if location.starts_with('file://') { location['file://'.len..] } else { location }
		os.read_file(path) or {
			return error('failed to read advisories from `${path}`: ${err.msg()}')
		}
	}
	return parse_advisories(data) or {
		return error('failed to load advisories from `${location}`: ${err.msg()}')
	}
}

// default_advisories_source is the advisory feed of the configured registry,
// or of the first configured VPM server when no registry is set.
fn default_advisories_source() string {
	registry := registry_url()
	if registry != '' {
		return '${registry}/advisories.json'
	}
	servers := if settings.server_urls.len > 0 { settings.server_urls } else { vpm_server_urls }
	if servers.len == 0 {
		return ''
	}
	return '${servers[0]}/advisories.json'
}

// fetch_advisories downloads an advisory feed, using the same authenticated
// transport as the other registry routes.
fn fetch_advisories(url string) !string {
	resp := registry_http_get(url) or {
		return error('failed to fetch advisories from `${url}`: ${err.msg()}')
	}
	if resp.status_code != 200 {
		return error('the advisory source `${url}` answered ${resp.status_code}: ${resp.body.trim_space().limit(200)}')
	}
	return resp.body
}

// fetch_signed_advisories downloads the advisory feed of a registry and
// verifies the signature over the exact bytes served, against the key this
// client pinned. A feed that cannot be verified is refused for a default or
// pinned registry, and used with a warning for an unpinned non-default one.
fn fetch_signed_advisories(url string) !string {
	body := fetch_advisories(url)!
	origin := url.trim_string_right('/advisories.json')
	sig_body := registry_get(origin, '/advisories.json.sig') or {
		if registry_is_default(origin) || os.exists(registry_index_pin_path(origin)) {
			return error('the advisory feed at `${url}` is not signed: ${err.msg()}')
		}
		eprintln('vpm: warning: the advisory feed at `${url}` is not signed; using it unverified.')
		return body
	}
	signature := json2.decode[string](sig_body)!
	config := fetch_registry_config(origin)!
	key := trusted_registry_key(origin, config.public_key)!
	if key == '' {
		eprintln('vpm: warning: the advisory feed at `${url}` is not signed; using it unverified.')
		return body
	}
	verify_signed_bytes(origin, 'an advisory feed', key, body, signature)!
	remember_registry_key(origin, key)!
	return body
}

// advisory_applies_to reports whether the advisory names `module_name`. Names
// are compared after the same normalization install paths use, so a feed entry
// written as `Author.Mod` still matches the installed `author.mod`.
fn advisory_applies_to(advisory Advisory, module_name string) bool {
	return normalize_mod_path(advisory.module.trim_space()) == normalize_mod_path(module_name)
}

// advisory_affects reports whether `version` is inside the range the advisory
// declares. A version the range syntax cannot parse is not affected: a commit
// hash is not a release, and claiming it matched would be a false positive.
fn advisory_affects(advisory Advisory, version string) bool {
	return tag_satisfies_range(version, advisory.affected)
}

// audit_modules checks the named modules, or every installed module when
// `names` is empty, against the advisories. Named modules that are not
// installed are reported in `missing` so the caller can decide whether that is
// an error; the scan of everything simply has nothing to report for them.
fn audit_modules(vmodules_path string, names []string, advisories []Advisory) AuditReport {
	requested := if names.len == 0 { get_installed_modules_in(vmodules_path) } else { names }
	mut report := AuditReport{}
	for requested_name in requested {
		module_name, path := candidate_module_path(vmodules_path, requested_name)
		if !os.is_dir(path) {
			report.missing << requested_name
			continue
		}
		version := installed_version(path) or {
			report.unchecked << module_name
			continue
		}
		report.checked << '${module_name}@${version}'
		for advisory in advisories {
			if !advisory_applies_to(advisory, module_name) {
				continue
			}
			if advisory_affects(advisory, version) {
				report.matches << AdvisoryMatch{
					module:   module_name
					version:  version
					advisory: advisory
				}
			}
		}
	}
	return report
}

// format_audit_report lists unchecked modules, matches and the count summary.
fn format_audit_report(report AuditReport) string {
	mut lines := []string{}
	for name in report.unchecked {
		lines << 'Could not check `${name}` because its version is unknown.'
	}
	for m in report.matches {
		lines << '${pad_right(m.module, 20)} ${pad_right(m.version, 12)} ${pad_right(m.advisory.id, 14)} ${pad_right(m.advisory.severity, 9)} ${m.advisory.summary}'
	}
	if report.matches.len == 0 {
		lines << 'No known advisories affect ${report.checked.len} checked module(s).'
		return lines.join_lines()
	}
	mut affected := map[string]bool{}
	for m in report.matches {
		affected[m.module] = true
	}
	lines << '${report.matches.len} advisory match(es) in ${affected.len} module(s), out of ${report.checked.len} checked.'
	return lines.join_lines()
}

// vpm_audit is the `v audit` entry point: it loads the advisory feed, checks
// the installed modules and exits 1 when anything matched.
fn vpm_audit(query []string) {
	advisories := load_advisories(settings.advisories) or {
		vpm_error(err.msg())
		exit(1)
	}
	report := audit_modules(settings.vmodules_path, query, advisories)
	for name in report.missing {
		vpm_error('failed to find `${name}` in `${fmt_mod_path(settings.vmodules_path)}`.')
	}
	if report.missing.len == 0 || report.unchecked.len > 0 || report.matches.len > 0 {
		println(format_audit_report(report))
	}
	if report.missing.len > 0 {
		exit(1)
	}
	exit(report.exit_code())
}
