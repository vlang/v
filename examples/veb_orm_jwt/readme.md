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
`openssl rand -hex 32`. Without it the app prints a warning and uses an
insecure development secret.

## Endpoints

| Method | Path | Auth | Description |
| --- | --- | --- | --- |
| GET | `/` | none | Health check |
| POST | `/auth/login` | none | Log in, returns a JWT |
| POST | `/user/create` | none | Register a user |
| GET | `/user/:id/get` | none | Fetch a user by ID |
| GET | `/user/get_by_username/:username` | none | Fetch a user by username |
| GET | `/user/get_all` | Bearer | List all users |
| DELETE | `/user/drop` | Bearer | Drop the users table |

Requests accept JSON or form bodies and validate them with `ctx.bind`
attributes. Passwords are hashed with PBKDF2 and the hash is never included in
JSON responses. Protected requests send `Authorization: Bearer <token>`.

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
```

## Project layout

- `main.v` — app setup, middleware and the ping handler;
- `migrations.v` — migrations applied by `orm.migration.up`;
- `user_entities.v` and `auth_dto.v` — ORM model and request DTOs;
- `user_services.v` and `auth_services.v` — database and JWT logic;
- `user_controllers.v` and `auth_controllers.v` — HTTP handlers.
