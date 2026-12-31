## Description

`db` is a namespace that contains several useful modules
for operating with databases (SQLite, MySQL, MSSQL, Oracle, etc.)

## Common Driver Interface

The top-level `db` module exposes a small `Driver` interface for code that only needs
common SQL operations:

```v ignore
import db

mut conn := db.open(db.DriverConfig{
	kind: .sqlite
	path: ':memory:'
})!
defer { conn.close() or {} }

rows := conn.exec('select 1 as n')!
println(rows[0].val(0))
```

SQLite support is available by default. The PostgreSQL, MySQL, and MSSQL adapters are
compiled in only when their C client libraries are enabled:

- PostgreSQL: `-d db_pg`
- MySQL: `-d db_mysql`
- MSSQL/ODBC: `-d db_mssql`

For backend-specific features, continue using `db.pg`, `db.mysql`, `db.sqlite`, or
`db.mssql` directly.

`db.oracle` is a separate, experimental Oracle Database driver built on Oracle Instant
Client. It implements the ORM connection interfaces, but not the common `Driver` interface.

## Shared connection pool

`open_pooled` creates a lazy pool over any built-in `Driver`. Each operation checks out
one connection and releases it after the operation, including after a query error.
SQLite's `:memory:` databases belong to individual connections; use a single connection
or a file-backed database when statements must share their data.

```v ignore
import db

mut database := db.open_pooled(db.DriverConfig{
	kind: .sqlite
	path: ':memory:'
}, max_open_conns: 1, max_idle_conns: 1)
defer { database.close() or {} }

database.exec('create table users (id integer primary key, name text)')!
database.exec_param_many('insert into users (name) values (?)', ['alice'])!
println(database.exec_one('select name from users')!.val(0))
```

`PoolConfig` sets `max_open_conns` (zero means unlimited), `max_idle_conns` (default two),
`conn_max_lifetime`, and `conn_max_idle_time` (zero disables either expiration). The limits
can also be changed on `DB` with `set_max_open_conns`, `set_max_idle_conns`,
`set_conn_max_lifetime`, and `set_conn_max_idle_time`. A connection that has been idle for
longer than `conn_max_idle_time` is closed instead of reused. Changing either expiration
limit on a live pool closes the idle connections that have already expired. Every acquire
and release also closes all expired idle connections, so without pool traffic or a limit
change, idle connections stay open.
`stats()` reports open, idle, in-use, and waiting connections. Negative count limits
are normalized to zero.

`PoolConfig` also offers opt-in admission controls: `acquire_budget` bounds how long
an acquire may wait for capacity and checkout (zero means unlimited; expiry returns
`db: pool acquire budget exceeded`), and `max_waiters` bounds the FIFO wait queue
(zero means unlimited; a full queue returns `db: pool wait queue full` and increments
`PoolStats.overload_count` instead of blocking). Context cancellation and deadlines
still take precedence, and the pool cannot interrupt a running query or a blocked
`DriverFactory.connect`. The pool discards expired connections at the final handoff.
It retries a reused connection. If a new connection already exceeded its lifetime,
acquisition returns `db: pool lease expired` to avoid an endless reconnect loop.
With `track_stage_timings` enabled, `stats()` also accumulates `wait_ns`, `validate_ns`
and `connect_ns`. These stay zero by default.

Implement `DriverFactory.connect() !&Driver` to use a third-party driver with `new_pool`,
`new_db`, or the named registry described below. The factory must support concurrent calls
and return an independent physical connection each time. `Pool.acquire()` and `DB.acquire()`
return fresh `Conn` handles;
`DB.close()` and `Pool.close()` stop acquisition and close idle connections. Borrowed
connections close when released. To wait for all physical closes, call
`database.close_ctx(mut ctx)!` or `pool.close_ctx(mut ctx)!`. Release your own connections
first. Cancellation ends the wait and leaves the pool closed. Another call with a fresh
context can wait for shutdown to finish. After all close attempts finish, `close_ctx()`
returns the first `Driver.close()` error recorded during the pool's lifetime, if any.
Repeated waits report the same error without retrying the driver. As before, `close()`
does not report physical close errors.

`Conn.close()` returns the physical connection. A released handle remains invalid even
when another caller acquires the same physical connection. Copies of a `Conn` share the same
checkout: releasing any copy invalidates every copy and returns the physical connection once.
The pool calls `Driver.reset()`
before reusing a released connection and discards connections whose reset fails. Reused
connections are validated during acquisition, including direct handoffs to waiting callers;
invalid and expired connections are discarded.

Reset behavior depends on the driver. Some built-in drivers implement `reset()` as a no-op;
the pool does not guarantee a rollback or restore session settings. Finish manual transactions
and perform any required session cleanup on the checked-out `Conn` before releasing it.

Closing a pool wakes waiting callers and closes idle connections. Checked-out connections
remain usable until released, when they are closed. Acquisition errors from the factory
are returned to the caller; construction itself does not connect. `db.open()` retains its
current API, while the backend-specific `mysql.ConnectionPool` and `sqlite.ConnectionPool`
are deprecated in favor of the shared pool.

Operations that accept a `context.Context` stop waiting for pool capacity when the context
is canceled or its deadline passes: `Pool.acquire_ctx`, `DB.acquire_ctx`, `DB.exec_ctx`,
`DB.exec_one_ctx`, and `DB.exec_param_many_ctx`. Cancellation is checked before checkout,
while waiting for capacity, after checkout, and before the query starts. The context's own
error (`context canceled` or `context deadline exceeded`) is returned unchanged.

While a query runs, the context-aware operations also watch for cancellation. A driver that
implements the optional `InterruptDriver.interrupt()` hook is interrupted when the context
fires, and the operation returns the context error instead of any rows. The pool discards
the interrupted connection because a statement may leave partial results or an open
transaction. SQLite uses `sqlite3_interrupt`, which has no effect on an idle connection.
PostgreSQL uses libpq's `PQgetCancel`/`PQcancel`. MySQL is not implemented: killing the
query over its own connection does not abort it (measured: the statement runs to completion).
The MSSQL adapter cannot implement it either: each statement handle lives only inside its
`exec` call, so another thread has nothing to cancel. Those queries therefore finish before
the context-aware operation returns, as before; their connection is still released.

Use a checked-out `Conn` to pin several statements to one session. `new_orm_conn` and
`new_orm_tx` adapt pinned connections for the ORM; see [ORM adapter](#orm-adapter).

## Pooled prepared statements

`DB.prepare(query)` returns a `Stmt` shared by the pool's physical connections.
Each connection prepares the query lazily on first use and keeps its own handle,
so the statement can be reused across checkouts and from several threads:

```v ignore
import db

mut database := db.open_pooled(db.DriverConfig{
	kind: .sqlite
	path: ':memory:'
}, max_open_conns: 1, max_idle_conns: 1)
defer { database.close() or {} }

database.exec('create table users (name text)')!
mut insert := database.prepare('insert into users (name) values (?)')!
defer { insert.close() or {} }
insert.exec(['alice'])!
insert.exec(['bob'])!
```

`Stmt.exec(params)` returns all rows and `Stmt.exec_one(params)` returns one row.
`Stmt` is safe to use from several threads; operations on one physical connection
are serialized by the pool. `Stmt.close()` releases every prepared handle and is
idempotent; using the statement after close returns an error.

A driver can implement `PrepareDriver`, a `Driver` that adds
`prepare(query) !PreparedStmt`, to provide real prepared statements. SQLite,
MSSQL, PostgreSQL, and MySQL do. Drivers without it remain fully usable: their
`Stmt` operations call `exec_param_many` on each checkout, so nothing is cached
and the driver prepares the query for every execution. Prepared handles belong
to their physical connection and are released before that connection is
discarded or closed. A `PrepareDriver`'s `reset()` must keep its prepared
statements valid across checkouts. MySQL resets the session on release, which
invalidates native statements. Its adapter closes the native handles before
reset and prepares them again on the next use. Stored procedures return the
first result set. The adapter drains any remaining results before reuse.

## Rows iterator and typed scan

`DB.query()` and `DB.query_param_many()` return a `Rows` cursor with `next()`,
`close()`, column metadata, typed accessors, and `scan()` into a struct:

```v ignore
import db
import time

mut database := db.open_pooled(db.DriverConfig{
	kind: .sqlite
	path: ':memory:'
}, max_open_conns: 1, max_idle_conns: 1)
defer { database.close() or {} }

database.exec('create table users (id integer primary key, name text, born text)')!
database.exec("insert into users (name, born) values ('alice', '2024-01-02 03:04:05')")!

struct User {
	id   int
	name string
	born time.Time
}

mut rows := database.query('select id, name, born from users')!
defer { rows.close() }
for rows.next() {
	assert rows.columns() == ['id', 'name', 'born']
	mut user := User{}
	rows.scan(mut user)!
	assert rows.get_int(0)! == user.id
}
```

Fetching is not incremental yet. `Driver` returns fully materialized rows, so
`query()` reads the whole result before returning, and the pooled connection is
already back in the pool. `Rows` holds no connection. The cursor API is kept small so
an optional streaming driver capability can implement it later without changing callers.

Lifetime rules: call `next()` before reading a row. It returns `false` at the end and
closes the cursor. `close()` is idempotent, releases the buffered rows, and should be
deferred. Reads after `close()` return an error, while `next()` returns `false`.
`columns()` remains available after close, but is empty for a result with no rows,
because `DriverRow` carries column names per row.

`get_string`, `get_int`, `get_i64`, `get_f64`, `get_bool`, and `get_time` read the
current row by column index; use `column_index(name)` to resolve a name once.
Conversions are strict and return an error instead of a zero value when the text does
not parse. `get_bool` accepts `true`/`t`/`1` and `false`/`f`/`0`. `get_time` accepts a
Unix timestamp in seconds, RFC 3339, ISO 8601, `YYYY-MM-DD HH:MM:SS`, and `YYYY-MM-DD`;
an all-digit value is read as a Unix timestamp first.

`scan()` matches struct field names to column names exactly; use SQL aliases when they
differ. Every field must have a matching column, and extra columns are ignored. It
supports `string`, `int`, `i64`, `f64`, `bool`, `time.Time`, and their `?T` forms;
other types are reported as unsupported.

Legacy queries and `exec` keep the original `DriverRow` layout. SQL `NULL` and empty text
both read as `''` and scan as `none` into optional fields on legacy cursors.

Use `database.query_nullable(sql, params)!` to preserve SQL `NULL`. Pass `[]` for a plain
query. After `next()`, `rows.nullable_row()!` returns a copy with `is_null(i)` and
`val_opt(i)`. The latter returns `none` for SQL `NULL` or a missing column. On this cursor
`scan` preserves empty text in `?string` fields. Other optional types still treat empty
input as `none`. The ordinary `row()`, `val()` and `values()` still flatten NULL to `''`.

`conn.exec_nullable(sql, params)!` returns `[]db.NullableRow` directly. SQLite, PostgreSQL
and MySQL support plain and parameterized queries. MSSQL supports plain queries only.
Custom drivers may implement `db.NullableDriver` by returning each `DriverRow` with
parallel `nulls` flags in a `NullableRow`. Missing flags mean non-NULL. Without this
capability, nullable queries fail before execution. Existing drivers need no changes.

## Driver registration and raw connections

A third-party driver can register a named factory at runtime instead of being selected by
`DriverKind`:

```v ignore
import db

struct MyFactory {
	config MyConfig
}

fn (factory MyFactory) connect() !&db.Driver {
	return my_open(factory.config)!
}

db.register('mydb', MyFactory{ config: cfg })!
mut database := db.open_named('mydb', max_open_conns: 4)!
defer { database.close() or {} }
database.exec('create table t (id integer)')!
```

`register(name, factory)` rejects empty and duplicate names. `open_named(name, cfg)`
returns a pooled `&DB` and fails immediately for an unknown name; connection errors are
reported when a connection is first acquired, exactly like `open_pooled`. The registry is
process-global and guarded by a read/write mutex, so registration and lookup are safe from
concurrent threads. Registered factories live for the whole process; there is no
unregister. Register during startup unless you intentionally coordinate names at runtime.

`open_direct(config)` is the explicit escape hatch for one raw, unpooled connection: it
returns `&Driver` and is a thin alias for `open(config)`. Prefer `open_pooled` or
`open_named` when a single pinned connection is not required.

## Shared transactions

`DB.begin()` returns a `Tx` that owns one connection until `commit()` or `rollback()`.
Queries through the transaction always use that connection, while other database operations
acquire their own connections and may wait for pool capacity. Always finish a transaction;
defer a rollback so an early return or a query error does not keep a connection checked out.

```v ignore
mut tx := database.begin()!
defer { tx.rollback() or {} }

tx.exec_param_many('insert into users (name) values (?)', ['bob'])!
tx.savepoint('before_update')!
tx.exec_param_many('update users set name = ? where name = ?', ['bobby', 'bob'])!
tx.rollback_to('before_update')!
tx.release_savepoint('before_update')!
tx.commit()!
```

`Tx` exposes `exec`, `exec_one`, and `exec_param_many`, plus `savepoint`, `rollback_to`,
and `release_savepoint`. Savepoint names must start with an ASCII letter or underscore and
contain only ASCII letters, digits, or underscores. Built-in drivers quote these identifiers,
so SQL keywords can be used as names. MSSQL limits names to 32 characters and does not support
`release_savepoint`; it returns an error without finishing the transaction.

Transaction operations are serialized. A commit or rollback attempt finishes the transaction
even if it fails; subsequent calls, including through a copied handle, return an error.
A failed begin, commit, or rollback closes the physical connection to prevent reuse of an
uncertain transaction state. Successful completion returns it through the pool's reset hook.
Closing the database lets an existing transaction finish and closes its connection on release.

The default transaction commands use `BEGIN`, `COMMIT`, `ROLLBACK`, and ANSI SQL savepoints,
with the database's default isolation level. A driver can implement the optional
`TransactionDriver.transaction(command TransactionCommand, name string) !` interface to
use its native transaction API or SQL dialect. This keeps the existing `Driver` interface
unchanged. The hook receives a validated, unquoted savepoint name, or an empty name for other
commands; it must report database failures accurately. Built-in SQLite checks transaction
result codes, MySQL uses backtick identifiers, and MSSQL uses its own transaction syntax.

## ORM adapter

`new_orm_conn(mut database)` checks out one connection and returns an `OrmConn` that
implements `orm.Connection`. The connection stays pinned until `close()`, so every ORM
statement - including the `last_id()` call the ORM emits right after an `INSERT` - runs on
the same physical connection. `last_id()` can therefore never read another pooled
connection's insert id. Pinning also keeps SQLite `:memory:` data consistent for the whole
unit of work.

```v ignore
import db

mut database := db.open_pooled(db.DriverConfig{
	kind: .sqlite
	path: 'app.db'
}, max_open_conns: 4)!
defer { database.close() or {} }

mut conn := db.new_orm_conn(mut database)!
defer { conn.close() or {} }

// conn can be used anywhere the ORM accepts a connection:
// sql conn { ... }, orm.new_query[T](conn), orm.new_db(conn, scope), ...
```

`new_orm_tx(tx)` wraps an active `Tx` as an `OrmTx` that implements
`orm.TransactionalConnection`, including `orm_begin`, `orm_commit`, `orm_rollback`, and the
savepoint methods. `orm_begin` is a no-op because the wrapped `Tx` already began the
transaction; `orm_commit` and `orm_rollback` finish it. `last_id()` returns `0` after the
transaction finished.

```v ignore
mut tx := database.begin()!
mut orm_tx := db.new_orm_tx(tx)!
defer { orm_tx.orm_rollback() or {} }
// sql orm_tx { ... }
orm_tx.orm_commit()!
```

Both adapters delegate ORM statements to the driver's own ORM implementation through the
`OrmDriver` interface, so types, `NULL`s, and dialect details are handled exactly as on a
direct connection. A driver opts in by implementing
`orm_connection() orm.Connection` and returning a connection bound to the same physical
connection. Built-in SQLite supports this; `new_orm_conn` and `new_orm_tx` return an explicit
error for drivers that do not.

One `OrmConn` is one unit of work. Its methods are serialized, but interleaved
`insert`/`last_id` sequences from different threads share the pinned connection's insert
state, so give each concurrent sequence its own adapter. A pinned connection also occupies
pool capacity: keep `max_open_conns` above one when other work runs at the same time.

## Cross-driver consistency helpers

`db.pg` and `db.mysql` accept both `user` and `username` in their `Config` structs.

`db.pg`, `db.mysql`, and `db.sqlite` rows expose `row.val(index)` and `row.values()`
for direct string access. In `db.pg`, SQL `NULL` remains available through
`row.val_opt(index)`.

`db.pg`, `db.mysql`, and `db.sqlite` also expose `exec_param2(...)` as a convenience
wrapper around their parameterized query helpers.
