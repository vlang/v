# SQL Server ODBC

* This module wraps the ODBC C API for use with SQL Server.
* It can also be used with any ODBC data source by passing a raw ODBC connection string.

## Scope
* `db.mssql` can connect to any ODBC data source when `mssql.open(...)` or
  `Connection.connect(...)` receives a valid ODBC connection string.
* `Config` can build connection strings from `driver`, `server`, `port`, `uid`/`user`,
  `pwd`/`password`, `dbname`, `dsn`, and extra ODBC options.
  For Microsoft SQL Server drivers, a positive port is included in `Server=host,port`.
  A port already in the server address takes precedence. FreeTDS uses a separate `Port` field.
* Failed connection attempts release their ODBC handles before returning an error.
* For non-MSSQL ODBC sources, pass a DSN or raw ODBC string directly.

When an `UPDATE` or `DELETE` matches no rows, `query`, `exec` and prepared statements
return an empty result with `num_rows_affected` set to zero.

## Text parameters and results

Text parameters use the Unicode SQL type `SQL_WVARCHAR`. For UTF-8 text, configure the ODBC
driver to use UTF-8 as its client encoding and choose a column that can store those characters.
Results are read in chunks, including `VARCHAR(MAX)` and `NVARCHAR(MAX)` values. Use
`row.is_null(index)` to distinguish SQL NULL from an empty string.

## Dependencies
* ODBC driver manager development headers/libraries (`sql.h`, `sqlext.h`).
  * Linux:
    * Install unixODBC development packages (`unixodbc`, `unixodbc-dev`, or distro equivalent).
  * macOS:
    * Recommended: install unixODBC + pkg-config:
      `brew install unixodbc pkg-config`
    * Then install your DB vendor ODBC driver (for SQL Server: `msodbcsql18`).
    * Details: see the Microsoft SQL Server ODBC driver installation guide.
  * Windows:
    * `odbc32` is included with the Windows SDK on most systems.
    * Details:
      https://learn.microsoft.com/en-us/sql/connect/odbc/microsoft-odbc-driver-for-sql-server

## Windows Notes
### Using `msvc`
* Make sure `cl.exe` of `msvc` is accessible from command line.
You can run `v` commands in `Visual Studio 2019 Developer Command Prompt` to be safe.
* C Headers and dlls can be automatically resolved by `msvc`.
### Using `tcc`
* Copy those headers to `@VEXEROOT\thirdparty\mssql\include`.
The version number `10.0.18362.0` might differ on your system.
Command Prompt commands:
```cmd
copy "C:\Program Files (x86)\Windows Kits\10\Include\10.0.18362.0\um\sql.h" thirdparty\mssql\include
copy ^
  "C:\Program Files (x86)\Windows Kits\10\Include\10.0.18362.0\um\sqlext.h" ^
  thirdparty\mssql\include
copy ^
  "C:\Program Files (x86)\Windows Kits\10\Include\10.0.18362.0\um\sqltypes.h" ^
  thirdparty\mssql\include
copy ^
  "C:\Program Files (x86)\Windows Kits\10\Include\10.0.18362.0\um\sqlucode.h" ^
  thirdparty\mssql\include
copy ^
  "C:\Program Files (x86)\Windows Kits\10\Include\10.0.18362.0\shared\sal.h" ^
  thirdparty\mssql\include
copy ^
  "C:\Program Files (x86)\Windows Kits\10\Include\10.0.18362.0\shared\concurrencysal.h" ^
  thirdparty\mssql\include
```
* dlls can be automatically resolved by `tcc`

## Prepared statements

`Connection.prepare` compiles a statement once; `PreparedStmt.exec` rebinds its
`?` parameters on every call. The parameter count must match the markers in the
prepared query. Close the statement before its connection.

```v ignore
mut stmt := conn.prepare('SELECT name FROM users WHERE id = ?')!
defer { stmt.close() }
res := stmt.exec(['1'])!
```

`db.PreparedStmt`, used through a pooled `db.DB.prepare`, is implemented for
this backend as well.

## ORM

`db.mssql.Connection` implements `orm.Connection` and `orm.TransactionalConnection`, so the
built-in `sql conn { ... }` syntax works directly:

```v ignore
import db.mssql

mut conn := mssql.open(conn_str)!
sql conn {
    create table User
}!
```

Limits use T-SQL `OFFSET ... FETCH NEXT` and table creation uses the `sysobjects` guard.
SQL Server has no `RELEASE SAVEPOINT`, so `orm_release_savepoint` returns an error.

## Usage
```v ignore
import db.mssql

fn test_example() ? {
	// connect to server
	mut conn := mssql.connect(
		driver:   'ODBC Driver 18 for SQL Server'
		server:   '127.0.0.1'
		port:     1433
		user:     '<your username>'
		password: '<your password>'
		dbname:   'master'
		options: {
			'Encrypt':                'yes'
			'TrustServerCertificate': 'yes'
		}
	)?

	defer {
		conn.close()
	}

	// get current db name
	mut query := 'SELECT DB_NAME()'
	mut res := conn.query(query)?
	assert res == mssql.Result{
		rows: [mssql.Row{
			vals: ['master']
		}]
		num_rows_affected: -1
	}
}
```

You can also connect with a raw DSN or ODBC string:

```v ignore
mut conn := mssql.open('DSN=Reporting;Trusted_Connection=Yes')?
```
