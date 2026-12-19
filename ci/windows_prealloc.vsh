import common
import os

// Builds V with -prealloc, checks that the result can run and rebuild itself,
// and then runs the prealloc test groups. The bundled tcc cannot compile
// -prealloc (it needs _Thread_local), so call this with a VFLAGS that selects
// gcc or msvc, like the gcc-windows-prealloc job in windows_ci_gcc.yml does.
vprealloc := os.join_path('.', 'vprealloc.exe')
common.exec_args(['v', '-o', 'vprealloc.exe', '-prealloc', 'cmd/v'])
common.exec_args([vprealloc, 'run', 'examples/hello_world.v'])
common.exec_args([vprealloc, '-o', 'v3.exe', 'cmd/v'])
common.run_prealloc_tests([])
println('Windows -prealloc build and prealloc tests passed')
