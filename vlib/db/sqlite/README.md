## Description

`sqlite` is a thin wrapper for [the SQLite library](https://sqlite.org/), which in turn is
"a C-language library that implements a small, fast, self-contained,
high-reliability, full-featured, SQL database engine."

# Install SQLite Dependency

On **any platform** (Windows, Linux, macOS), you can run:

`v vlib/db/sqlite/install_thirdparty_sqlite.vsh`

This downloads the SQLite amalgamation source and places it in
`v/thirdparty/sqlite`. V will then compile it automatically
during your build.

The installer pins one amalgamation version (currently 3.53.4) instead of
taking the newest. SQLite 3.54.0 uses the `SRWLOCK` type in its Windows mutex
code, which tcc's `windows.h` does not declare, so `v -cc tcc` on Windows
cannot build 3.54.0. The pin moves only when someone updates it by hand, after
checking that tcc builds the new amalgamation. SQLite fixes released after
3.53.4 are not picked up automatically.

If you need to install SQLite manually, use the SQLite
**amalgamation** package. `v/thirdparty/sqlite` must contain
`sqlite3.c` and `sqlite3.h` directly.

Do not use the autoconf/source package here, and do not rename
`sqlite3.c` to `sqlite3.cpp`.

On **macOS**, V can also fall back to the system `libsqlite3`
when `pkg-config` is not available. It includes `sqlite3.h` from
the macOS SDK and links the system library, so an extra SQLite install is not needed.
Install Xcode Command Line Tools if the SDK headers are missing.

On **Linux**, you can also install the system development package
instead:

- Debian/Ubuntu: `sudo apt install -y libsqlite3-dev`
- Fedora/RHEL: `sudo dnf -y install sqlite-devel`
- Arch: `sudo pacman -S sqlite`

# Convenience Methods

The `DB` struct provides several helper methods for common
introspection queries:

```v
import db.sqlite

db := sqlite.connect('mydb.db') or { panic(err) }

// List all user tables
tables := db.tables()!

// Get column names for a table
cols := db.columns('users')!

// Get CREATE statements (single table or all objects)
s := db.schema('users')!

// Database file size in bytes
size := db.db_size()!
```

# Query results

Pass one statement per `exec` call. It rejects additional SQL before stepping the statement.
Trailing comments and extra semicolons are allowed.

`exec_with_columns` follows the same rules and returns both column names and rows.
An empty query result retains its column names. Statements without result columns
return two empty arrays.

`exec`, `exec_map`, `q_string` and parameterized queries preserve embedded zero bytes in
text and blob values. SQL NULL values are returned as empty strings.
For query results returned as rows, `row.is_null(i)` distinguishes SQL NULL from empty
text at zero-based column index `i`. It returns false for invalid indexes.

`exec_param_many` returns no rows for empty or comment-only SQL, including when called on
a prepared statement. When passing multiple parameter rows to `DB.exec_param_many`, each
row starts with all placeholders set to SQL NULL.

# In-Memory Images

`to_bytes()` serializes the main database to a detached byte image, and
`connect_from_bytes` reopens such an image (or any other SQLite database file
image) as a writable in-memory database, with no file involved:

```v
import db.sqlite

mut db := sqlite.connect(':memory:') or { panic(err) }
db.exec('create table t (x text)')!
db.exec("insert into t values ('hi')")!
bytes := db.to_bytes()!
mut db2 := sqlite.connect_from_bytes(bytes) or { panic(err) }
assert db2.q_string('select x from t')! == 'hi'
```

The image is copied into SQLite-owned memory, freed when the reopened database
is closed, so the source bytes need not outlive the call.

# Interactive CLI

A dot command passed on the command line exits with status 1 on error.
In interactive mode, the prompt remains available after a failed dot command.
Quote file names with spaces in dot commands, as in `.open "my data.db"`.

V includes a built-in SQLite CLI as a replacement for `sqlite3`:

```sh
v sqlite mydb.db
```

Opening a database at startup or with `.open` preserves its journal mode.
Run `PRAGMA journal_mode=WAL;` to enable write-ahead logging explicitly.

Features include a full readline REPL with history and tab
completion, 9 output modes (`table`, `box`, `markdown`, `csv`,
`json`, `line`, `html`, `insert`, `quote`), `.dump`,
`.import`/`.export`, `.backup`, session control, and schema tools.
The prompt preserves blank lines and spaces inside multiline SQL string literals.
Run `.help` inside the REPL for the full command list.

`.dump` preserves AUTOINCREMENT counters even when the highest numbered rows were deleted.

# Performance Tips

When performing a large amount of database calls (i.e. INSERTS), significant
performance increase can be obtained by controlling the synchronization and journal modes.

For instance:
```v
import db.sqlite

db := sqlite.connect('foo.db') or { panic(err) }
db.synchronization_mode(sqlite.SyncMode.off)!
db.journal_mode(sqlite.JournalMode.memory)!
```

# Concurrent Access

When several connections use the same database file, write-ahead logging lets readers work
while a transaction writes; there is still only one writer at a time, so applications must
handle `SQLITE_BUSY`. An `.immediate` transaction takes the write lock when it starts, waiting
for it up to the busy timeout. A `.deferred` transaction, the default, takes it at its first
write; if it has already read by then, SQLite can return `SQLITE_BUSY` without waiting.

```v
import db.sqlite

mut db := sqlite.connect('app.db') or { panic(err) }
defer {
	db.close() or {}
}
db.busy_timeout(5000)
db.journal_mode(.wal)!
if db.current_journal_mode()! != .wal {
	eprintln('write-ahead logging is not available for this database')
}
db.begin(transaction_level: .immediate)!
db.exec('CREATE TABLE IF NOT EXISTS t (x INTEGER)')!
db.commit()!
```

`journal_mode` can leave the current mode in place without an error, e.g. an in-memory database
stays in `.memory` mode: `current_journal_mode` returns the mode that applies.
