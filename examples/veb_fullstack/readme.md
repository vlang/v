# veb fullstack example

A small product app built only with the V standard library:

- `veb` for routing, compile-time HTML templates, static assets and middleware;
- `db.sqlite` and `orm` for persistence;
- `orm.migration` for versioned schema changes;
- `veb.auth` for PBKDF2 password hashing;
- `x.crypto.jwt` for stateless bearer tokens;
- `veb.request_id` and `veb.access_log` for request IDs and JSON access logs.

## Quick start

Run the example from this directory:

```sh
v run .
```

Open <http://localhost:8082>, register a user, and add products. The app
creates `veb_fullstack.db` here and applies the migrations in `migrations.v` on startup.

In production, set `JWT_SECRET` to a long random value, for example
`openssl rand -hex 32`. When it is unset or empty, the app prints a warning and
uses a random secret, so logins do not survive a restart.

## Endpoints

| Method | Path | Auth | Description |
| --- | --- | --- | --- |
| GET | `/` | none | Login and registration page |
| GET | `/products` | `token` cookie | Server-rendered product page |
| POST | `/controller/auth` | none | Log in with `username` and `password`, returns a JWT |
| POST | `/controller/user/create` | none | Register with `username` and `password` |
| GET | `/controller/user` | Bearer | Current user with their products |
| GET | `/controller/products` | Bearer | Products of the current user |
| POST | `/controller/product/create` | Bearer | Create a product from `product_name` |

API requests send `Authorization: Bearer <token>`. The browser stores the token
in a cookie for the `/products` page and sends the same token as a bearer header
for API calls. Credentials are validated with `ctx.bind` attributes for both
JSON and form bodies, and password hashes never leave the server.

Tokens expire after an hour, and stop working when their user is deactivated.
Deactivate users rather than delete them: SQLite can reuse the id of a deleted
row, and an old token would then belong to the new user.

The token cookie is readable from JavaScript, because the scripts of the page send
it as a bearer header. A production app should prefer an `HttpOnly`, `Secure`
cookie that is set by the server.

Errors are plain text. The status is 400 for invalid input, 401 for wrong
credentials or tokens, 403 for a login to an inactive user and 409 for a taken
username. Other errors, such as database ones, are logged on the server, and the
client gets a generic 500 response.

In templates, `@{value}` is HTML-escaped and `${value}` is not, so the pages use
`@{value}` for names that users choose.

## Example API session

```sh
# Register and log in (enter a password of at least 8 characters).
read -r PASSWORD
curl -s -X POST http://localhost:8082/controller/user/create \
  -d username=demo -d password="$PASSWORD"
TOKEN=$(curl -s -X POST http://localhost:8082/controller/auth \
  -d username=demo -d password="$PASSWORD" | tr -d '"')

# Create and list products.
curl -s -X POST http://localhost:8082/controller/product/create \
  -H "Authorization: Bearer $TOKEN" -d product_name=Widget
curl -s http://localhost:8082/controller/products \
  -H "Authorization: Bearer $TOKEN"
```

## Project layout

- `main.v` — app setup, middleware and the index page;
- `migrations.v` — migrations applied by `orm.migration.up`;
- `user_entities.v`, `product_entities.v` and `auth_dto.v` — ORM models and request DTOs;
- `user_services.v`, `product_service.v` and `auth_services.v` — database and
  authentication logic;
- `user_controllers.v`, `product_controller.v` and `auth_controllers.v` — API handlers;
- `errors.v` — HTTP errors and the generic 500 response;
- `product_view.v` — the server-rendered `/products` page;
- `templates/` and `assets/` — compile-time templates and static files.
