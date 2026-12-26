module pg

import viltrum.driver

// The engine serves on Linux only, and so do the database clients on its loop.
fn new_client(spec &Spec, mut io driver.DriverIo) !driver.Driver {
	return error('viltrum: Postgres and Redis run on Linux only')
}
