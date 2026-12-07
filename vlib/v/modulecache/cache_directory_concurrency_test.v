module modulecache

import os

// Independent compilers can publish different headers into one new cache directory.
// A concurrent mkdir must not make any of those writers report an unavailable cache.
fn test_concurrent_cache_header_publication() {
	root := os.join_path(os.vtmp_dir(), 'v3_header_creation_race_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	mut sources := []string{}
	for id in 0 .. 8 {
		name := 'race_${id}'
		source := os.join_path(root, '${name}.v')
		os.write_file(source, 'module ${name}\n\npub fn value() int { return ${id} }\n')!
		sources << source
	}
	for i in 0 .. 8 {
		cache := os.join_path(root, i.str(), 'cache')
		start := chan bool{}
		results := chan string{cap: sources.len}
		mut workers := []thread{}
		for id, source in sources {
			workers << spawn fn (start chan bool, results chan string, cache string, source string, id int) {
				manager := Manager{
					dir:          cache
					enabled:      true
					salt:         'concurrent-header-creation'
					pkg_probes:   &PkgConfigProbes{}
					source_paths: &SourcePaths{}
				}
				name := 'race_${id}'
				header := 'module ${name}\n\npub fn value() int\n'
				_ := <-start or { false }
				manager.write_header(name, [source], header) or {
					results <- '${name}: ${err.msg()}'
					return
				}
				entry := manager.valid_header(name, [source]) or {
					results <- '${name}: published header is invalid'
					return
				}
				if (os.read_file(entry.header) or { '' }) != header {
					results <- '${name}: published header content differs'
					return
				}
				results <- ''
			}(start, results, cache, source, id)
		}
		start.close()
		workers.wait()
		for _ in sources {
			message := <-results
			assert message == '', message
		}
	}
}
