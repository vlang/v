# Experimental ppc64le backend

The backend emits a Linux ppc64le ELF object for a single file containing only an empty
`fn main() {}` and an optional `module main` declaration. It rejects other programs.

Use `v -os linux -arch ppc64le -b ppc64le -o main.o main.v` to emit the object.
