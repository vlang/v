# veb ORM + JWT example

A small JSON API built with the V standard library:

- `veb` for routing, request binding and middleware;
- `db.sqlite` and `orm` for persistence;
- `orm.migration` for versioned schema changes;
- `veb.auth` for PBKDF2 password hashing;
- `x.crypto.jwt` for stateless HS256 bearer tokens;
- `veb.request_id` and `veb.access_log` for request IDs and JSON access logs.

## Quick start

Run the example from this directory:

```sh
v run .
```

The app listens on <http://localhost:8081>, creates `app.db` here and applies
the migrations in `migrations.v` on startup. `GET /` returns `ping`.

In production, set `JWT_SECRET` to a long random value, for example
`openssl rand -hex 32`. When it is unset or empty, the app prints a warning and
uses a random secret, so all tokens stop working when the app restarts.

## Endpoints

| Method | Path | Auth | Description |
| --- | --- | --- | --- |
| GET | `/` | none | Health check |
| POST | `/auth/login` | none | Log in, returns a JWT |
| POST | `/user/create` | none | Register a user |
| GET | `/user/:id/get` | Bearer | Fetch a user by ID |
| GET | `/user/get_by_username/:username` | Bearer | Fetch a user by username |
| GET | `/user/get_all` | Bearer | List all users |
| DELETE | `/user/me` | Bearer | Delete your own user |

Requests accept JSON or form bodies and validate them with `ctx.bind`
attributes. Passwords are hashed with PBKDF2 and the hash is never included in
JSON responses. Protected requests send `Authorization: Bearer <token>`.
Tokens expire after an hour, and stop working as soon as their user is deleted
or is not active.

Errors are plain text. The status is 400 for invalid input, 401 for wrong
credentials or tokens, 403 for a login to an inactive user, 404 for an unknown
user and 409 for a taken username. Other errors, such as database ones, are
logged on the server, and the client gets a generic 500 response.

## Example API session

```sh
# Register and log in (enter a password of at least 8 characters).
read -r PASSWORD
curl -s -X POST http://localhost:8081/user/create \
  -H 'Content-Type: application/json' \
  -d "{\"username\":\"demo\",\"password\":\"$PASSWORD\"}"
TOKEN=$(curl -s -X POST http://localhost:8081/auth/login \
  -H 'Content-Type: application/json' \
  -d "{\"username\":\"demo\",\"password\":\"$PASSWORD\"}" | tr -d '"')

# Fetch users with the bearer token.
curl -s http://localhost:8081/user/get_all -H "Authorization: Bearer $TOKEN"
curl -s http://localhost:8081/user/get_by_username/demo -H "Authorization: Bearer $TOKEN"

# Delete your own user. The token stops working.
curl -s -X DELETE http://localhost:8081/user/me -H "Authorization: Bearer $TOKEN"
```

## Project layout

- `main.v` — app setup, middleware and the ping handler;
- `migrations.v` — migrations applied by `orm.migration.up`;
- `user_entities.v` and `auth_dto.v` — ORM model and request DTOs;
- `user_services.v` and `auth_services.v` — database and JWT logic;
- `user_controllers.v` and `auth_controllers.v` — HTTP handlers;
- `errors.v` — HTTP errors and the generic 500 response.
