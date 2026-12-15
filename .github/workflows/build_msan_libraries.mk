.PHONY: all sqlite libpq freetype

all: sqlite libpq freetype

# Keep jobserver access for the Make commands each script runs.
sqlite:
	+bash .github/workflows/build_msan_sqlite.sh "$$RUNNER_TEMP/v-msan-sqlite"

libpq:
	+bash .github/workflows/build_msan_libpq.sh "$$RUNNER_TEMP/v-msan-libpq"

freetype:
	+bash .github/workflows/build_msan_freetype.sh "$$RUNNER_TEMP/v-msan-freetype"
