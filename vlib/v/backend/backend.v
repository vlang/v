// The backend module is the in-process code generation contract of the V
// compiler. A backend is ordinary V code compiled into the compiler; it is
// selected with `-backend-source <dir>` and named with `-b <name>`.
//
// The contract is versioned: `api_version` changes whenever the interface or
// the meaning of a Context field changes in an incompatible way.
module backend

import v.flat
import v.pref

// api_version is the version of the Backend interface.
pub const api_version = 1

// ArtifactKind names the form of the output a backend produced.
pub enum ArtifactKind {
	// object is a relocatable object file, linked by the driver.
	object
	// executable is a ready to run program, installed at the output path.
	executable
	// assembly is assembly source, handed to the C toolchain like an object.
	assembly
	// c_source is C source, compiled by the driver with the C toolchain.
	c_source
}

// Artifact is what one Backend.generate call produced.
pub struct Artifact {
pub:
	// kind tells the driver how to handle `path`.
	kind ArtifactKind
	// path is the file the backend wrote. It is absolute, or relative to the
	// working directory of the compiler process.
	path string
}

// Context is the read-only information the driver hands to a backend.
pub struct Context {
pub:
	// target is the fully resolved target the code is generated for.
	target pref.Target
	// prefs is the resolved compiler configuration: the same options the
	// driver parsed, including defines, the C compiler and the output path.
	prefs &pref.Preferences
	// output_path is where the user asked the final artifact to go. It is the
	// `-o` value when given, and a default derived from the input otherwise.
	output_path string
	// ast is the program's flat AST after parsing, import resolution, type
	// checking, reachability analysis, transformation and monomorphization:
	// the same tree the built-in C generator receives. The driver owns it and
	// keeps it alive for the whole call; the backend must only read it.
	ast &flat.FlatAst
	// user_files are the V sources the request compiles: the entry file, extra
	// test inputs and the files a directory input lists. They tell the
	// program's own code apart from builtin, prelude and imported code in
	// `ast`. The driver owns the list and keeps it alive for the whole call.
	user_files []string
}

// Backend is implemented by an in-process code generator.
pub interface Backend {
	// api_version returns the `api_version` this backend was written for.
	// The driver refuses a backend that does not match the compiler's.
	api_version() int
	// name returns the name that `-b` selects, e.g. `demo`.
	name() string
	// supports reports whether this backend can generate code for `target`.
	// The driver refuses to run a backend that does not support the target.
	supports(target pref.Target) bool
	// generate produces one artifact. A returned error is reported as a
	// compilation error that names the backend.
	generate(ctx &Context) !Artifact
}
