module vnativebench

import json2
import os

// Options holds the parsed command line of vnativebench.
pub struct Options {
pub mut:
	suite      string
	manifest   string
	backends   string
	baseline   string
	runs       int
	warmup     int
	size       string
	metrics    string
	json       string
	md         string
	v          string
	seed       u64
	resamples  int
	timeout_ms int
	keep       bool
	list       bool
	verbose    bool
	filters    []string
}

// Backend is one compilation target: a display name and the V flags that
// select it.
pub struct Backend {
pub:
	name   string
	spec   string
	vflags []string
}

// Workload is one entry of the manifest.
pub struct Workload {
pub:
	name  string
	file  string
	small string = '1'
	large string = '5'
}

// Manifest lists the workloads of a suite.
pub struct Manifest {
pub:
	workloads []Workload
}

// parse_backend turns a backend spec such as `c:gcc:o2` or `amd64:prod` into
// a name and the V compiler flags that select it.
pub fn parse_backend(spec string) !Backend {
	parts := spec.split(':')
	if parts.len == 0 || parts[0] == '' {
		return error('empty backend spec')
	}
	base := parts[0]
	match base {
		'c' {
			mut flags := ['-b', 'c']
			mut name := 'c'
			mut first_profile := 1
			if parts.len > 1 && parts[1] != '' && parts[1] !in ['prod', 'debug', 'o2', 'o3'] {
				flags << '-cc'
				flags << parts[1]
				name += '-${parts[1]}'
				first_profile = 2
			}
			for profile in parts[first_profile..] {
				match profile {
					'' {}
					'prod' {
						flags << '-prod'
						name += '-prod'
					}
					'debug' {
						name += '-debug'
					}
					'o2' {
						flags << '-cflags'
						flags << '-O2'
						name += '-o2'
					}
					'o3' {
						flags << '-cflags'
						flags << '-O3'
						name += '-o3'
					}
					else {
						return error('unknown C profile `${profile}` in `${spec}`')
					}
				}
			}
			return Backend{
				name:   name
				spec:   spec
				vflags: flags
			}
		}
		'amd64', 'arm64' {
			mut flags := ['-b', base]
			mut name := base
			for profile in parts[1..] {
				match profile {
					'' {}
					'prod' {
						flags << '-prod'
						name += '-prod'
					}
					'debug' {
						name += '-debug'
					}
					else {
						return error('unknown native profile `${profile}` in `${spec}`')
					}
				}
			}
			return Backend{
				name:   name
				spec:   spec
				vflags: flags
			}
		}
		else {
			return error('unknown backend `${base}`; use c, amd64 or arm64')
		}
	}
}

// backend_supported reports whether the host can build and run the backend,
// with a reason when it cannot.
pub fn backend_supported(spec string) (bool, string) {
	base := spec.split(':')[0]
	match base {
		'c' {
			return true, ''
		}
		'amd64' {
			$if linux {
				$if amd64 {
					return true, ''
				}
			}
			return false, 'the amd64 backend requires a Linux amd64 host'
		}
		'arm64' {
			$if arm64 {
				$if linux {
					return true, ''
				}
				$if macos {
					return true, ''
				}
			}
			return false, 'the arm64 backend requires an arm64 Linux or macOS host'
		}
		else {
			return false, 'unknown backend `${base}`'
		}
	}
}

// default_backend_specs returns a small matrix for the host: the C backend in
// production mode, plus the native backend when it can run here.
pub fn default_backend_specs() []string {
	mut specs := ['c:prod']
	$if linux {
		$if amd64 {
			specs << 'amd64:prod'
		}
	}
	$if arm64 {
		$if linux {
			specs << 'arm64:prod'
		}
		$if macos {
			specs << 'arm64:prod'
		}
	}
	return specs
}

// read_manifest loads and validates a manifest file.
pub fn read_manifest(path string) !Manifest {
	if !os.exists(path) {
		return error('manifest not found: ${path}')
	}
	text := os.read_file(path)!
	manifest := json2.decode[Manifest](text) or {
		return error('invalid manifest `${path}`: ${err}')
	}
	if manifest.workloads.len == 0 {
		return error('manifest `${path}` has no workloads')
	}
	return manifest
}

// workload_arg resolves the size argument for a workload. `size` is either
// `small`, `large` or a literal integer.
pub fn workload_arg(workload Workload, size string) string {
	return match size {
		'small' { workload.small }
		'large' { workload.large }
		else { size }
	}
}
