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
creates `app.db` here and applies the migrations in `migrations.v` on startup.

In production, set `JWT_SECRET` to a long random value, for example
`openssl rand -hex 32`. Without it the app prints a warning and uses an
insecure development secret.

## Endpoints

| Method | Path | Auth | Description |
| --- | --- | --- | --- |
| GET | `/` | none | Login and registration page |
| GET | `/products` | `token` cookie | Server-rendered product page |
| POST | `/controller/auth` | none | Log in with `username` and `password`, returns a JWT |
| POST | `/controller/user/create` | none | Register with `username` and `password` |
| GET | `/controller/users` | Bearer | List users with their products |
| GET | `/controller/user` | Bearer | Current user |
| GET | `/controller/products` | Bearer | Products of the current user |
| POST | `/controller/product/create` | Bearer | Create a product from `product_name` |

API requests send `Authorization: Bearer <token>`. The browser stores the token
in a cookie for the `/products` page and sends the same token as a bearer header
for API calls. Credentials are validated with `ctx.bind` attributes for both
JSON and form bodies, and password hashes never leave the server.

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
- `*_entities.v` — ORM models and request DTOs;
- `*_services.v` — database and authentication logic;
- `*_controller.v` — JSON API handlers;
- `product_view.v` — the server-rendered `/products` page;
- `templates/` and `assets/` — compile-time templates and static files.
