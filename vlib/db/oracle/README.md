# db.oracle

Oracle Database driver for V, built on the Oracle Call Interface (OCI) and
implementing `orm.Connection` / `orm.TransactionalConnection`.

## Status

Experimental. The module compiles and links against Oracle Instant Client
23ai (23.26) on Windows x64. Connection and query execution have **not** been
verified against a live database; the live test is gated behind
`started_oracle` and `present_oracle`.

## Installing the client

Download the **Basic** and **SDK** packages for Windows x64 from
<https://www.oracle.com/database/technologies/instant-client/winx64-64-downloads.html>
(no login required), unzip both into the same directory, and point
`ORACLE_CLIENT_DIR` at the resulting `instantclient_<version>` folder:

```powershell
$env:ORACLE_CLIENT_DIR = 'C:\oracle\instantclient_23_26'
$env:PATH = "$env:ORACLE_CLIENT_DIR;$env:PATH"
```

The first flag file links `sdk/lib/msvc/oci.lib`; the matching `oci.dll` and
`oraociei.dll` must be reachable through `PATH` at runtime. The Basic Light
package is not sufficient — it omits some globalisation files.

V never reads `oci.h`. All types and function prototypes are declared manually
in `_cdefs.c.v`, as required by the V C-interop rules. `oci_decls.h` only gives
the C compiler the same prototypes when this module is imported. The driver
uses the full OCI handle chain with `OCISessionBegin` instead of the simpler
`OCILogon2`, so transactions can be controlled explicitly.

`v test` needs the client directory on `PATH` as well, because the generated
test executables load `OCI.dll` at process start.

The module's tests link against the client, so `v test` runs them only when
`ORACLE_CLIENT_DIR` contains `sdk/lib/msvc/oci.lib` (Windows) or a
`libclntsh.*` library (other systems); otherwise they are skipped
(`present_oracle`). The live test also needs a running Oracle listener
(`tnslsnr`, `started_oracle`).

## Usage

```v oksyntax
import db.oracle

struct User {
	id   int @[primary; sql: serial]
	name string
}

fn main() {
	mut conn := oracle.open(
		host:     'localhost'
		port:     1521
		service:  'FREE'
		user:     'system'
		password: 'oracle'
	)!
	defer {
		conn.close()
	}

	sql conn {
		create table User
	}!

	user := User{ name: 'vlang' }
	sql conn {
		insert user into User
	}!

	users := sql conn {
		select from User
	}!
	println(users.len)
}
```

Raw SQL uses positional binds (`:1`, `:2`, ...):

```v oksyntax
import db.oracle

fn main() {
	mut conn := oracle.open(dsn: '//localhost:1521/FREE', user: 'system', password: 'oracle')!
	defer {
		conn.close()
	}
	res := conn.exec('SELECT "name" FROM "users" WHERE "id" = :1', [
		oracle.Param{ value: '1' },
	])!
	println(res.rows.len)
}
```

Transactions are available through both the explicit methods
(`begin`, `commit`, `rollback`, `savepoint`, `rollback_to`,
`release_savepoint`) and the ORM transaction helpers.
Oracle keeps savepoints until the transaction ends or the name is reused.
`release_savepoint` checks the name and connection without sending SQL.

A failed connection attempt releases partially allocated handles and leaves
the connection ready for another attempt. Fetching a truncated column reports
an error with the column position.

## SQL generation

The driver uses the ORM's standard pagination syntax. An offset without a limit
produces `OFFSET :1 ROWS` when there are no preceding parameters. With a limit
and offset the placeholders retain their original numbering.

```sql
OFFSET :2 ROWS FETCH FIRST :1 ROWS ONLY
```

The ORM reads `u32` and `u64` columns as unsigned values across their full ranges.
Identifiers are quoted with `"`. Types map to `NUMBER` for integers,
`NUMBER` for floats, and `VARCHAR2(4000)` for strings. A `serial` field gets a
named sequence (`<table>_<field>_SEQ`) used as the column default, and
`last_id()` reads that sequence's `CURRVAL`. For `id int @[primary; serial; sql: 'user_id']`,
the default applies to the `user_id` column and the sequence name still uses `id`.
An ORM insert uses the serial field metadata to resolve that sequence even
when a different connection created the table. If the insert supplies an explicit
serial ID, `last_id()` returns 0 without reading the previous sequence value.
Generated `INSERT`, `UPDATE` and `DELETE` statements omit the client terminator.
Raw SQL supplied to `exec` is passed through unchanged.

## Limitations

- No connection pooling; each `Connection` owns one OCI session.
- LONG and CLOB fetch buffers hold at least 32,767 bytes of text. If OCI reports truncation,
  `exec` returns an error. The driver does not stream larger values.
- All bind and result values cross the OCI boundary as strings and are
  converted by Oracle. Very large `NUMBER` values may lose precision.
- `CREATE TABLE IF NOT EXISTS` is stripped; `ORA-00955` (existing object) is
  tolerated by `create()`.
- Time values are stored as Unix epoch numbers, not Oracle `TIMESTAMP`.
- `VARCHAR2(4000)` is the default string width; widen the column manually if
  `MAX_STRING_SIZE = EXTENDED` is enabled.
- Output column names are not yet exposed through `Result.names` in the ORM
  `select` path (they are populated in `execute()`).
