# browser.network

Browser networking helpers. The module is named `network` to avoid colliding with the
standard-library `net` module.

- `fetch_text` and `fetch_text_promise` wrap Fetch text responses.
- `websocket_open`, `websocket_send`, and `websocket_close` wrap WebSocket text messages.
- `webtransport_supported` and `webtransport_open` cover WebTransport.
- `url_scheme`, `is_http_url`, and `is_websocket_url` are pure helpers.

Callbacks receive strings. Binary payloads are not wrapped yet.
