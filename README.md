# Lip

Lip is a Lean 4 chat server for the Zulip 13.3 API used by the NYC Lean Chat web client. It serves the client and its `/json/` routes on the same origin, and also provides the HTTP Basic-authenticated `/api/v1/` routes.

Channel timelines use Zulip topics. Starting a Slack-style thread moves the selected message from the empty topic into a named topic. The server implements live events, channel and DM history, search, channel membership and topic preferences, message edits and reactions, unread and starred flags, attachments, drafts, presence and typing, scheduled messages, and private reminders.

## Build and test

Install Bazel 8.5 or newer with Nix (for the pinned Lean 4.35.0, `lean-wasm` Emscripten 6.0.9, and Playwright 1.63.0 browser toolchains) and a C toolchain. Password operations use OpenSSL 3.2 or newer. Bazel is the primary build and test entry point.

```sh
bazel build //...
bazel test //...
bazel run //:lean_lsp
```

The server executable is `bazel-bin/cmd/lip/lip`, and the self-contained Lean WebAssembly frontend (`lean-wasm` / `lean-web`) is built to `bazel-bin/web/site`. `bazel test //...` runs the three server suites (`//lean/Test:*`), the frontend unit suite (`//web:state_test`), and the two-user Playwright Chromium end-to-end suite (`//web:browser_test`).

## Run

Create an account while the server is stopped. The first account is the organization owner. Further accounts can be created by an administrator through the API or the CLI. New accounts are subscribed to any default public channels.

```sh
read -rsp 'Initial password: ' LIP_PASSWORD
export LIP_PASSWORD
bazel-bin/cmd/lip/lip add-user --realm 'My chat' alice@example.test 'Alice'
unset LIP_PASSWORD
bazel-bin/cmd/lip/lip serve --port 8080
```

The default listener is `127.0.0.1:8080`. Forward traffic through an HTTPS reverse proxy for network use and set `--origin` to the public HTTPS origin. Its scheme controls the browser session cookie's Secure attribute. Use browser sign-in at `/login/` when a web bundle is configured.

### Google OAuth / OpenID Connect sign-in

Lip supports server-side Google OAuth 2.0 / OIDC sign-in (Authorization Code + PKCE `S256`, backed by `lean-auth`) alongside local email/password login. Configure it either with a downloaded GCP OAuth Web Client JSON or with environment variables/secret files:

```sh
export LIP_GOOGLE_CLIENT_ID='...apps.googleusercontent.com'
export LIP_GOOGLE_CLIENT_SECRET_FILE='/run/secrets/lip_google_client_secret'
export LIP_OAUTH_TOKEN_KEY_FILE='/run/secrets/lip_oauth_token_key' # optional 32-byte key for encrypted token storage
bazel-bin/cmd/lip/lip serve --origin https://lean.softshell.ai --web-root bazel-bin/web/site
```

Or for local development:

```sh
bazel-bin/cmd/lip/lip serve --google-oauth-json ~/client_secret_*.json --port 8080 --web-root bazel-bin/web/site
```

Google sign-in uses `/auth/google/start` and `/auth/google/callback`, links external identities by immutable `(issuer, subject)`, auto-links matching verified Google emails to existing accounts (disable with `--google-no-email-link`), and provisions new verified Google users by default (`--google-signup existing` or repeatable `--google-allowed-domain DOMAIN` to restrict). Authenticated users can inspect linked identities and granted scopes at `GET /json/oauth/status`.

For API access, retrieve the API key with `lip api-key EMAIL` while the server is stopped, or post the account's username and password to `/api/v1/fetch_api_key`. An authenticated request such as the following prompts for the API key.

```sh
curl --user alice@example.test http://127.0.0.1:8080/api/v1/users/me
curl --user alice@example.test \
  --data-urlencode 'name=general' \
  http://127.0.0.1:8080/api/v1/channels/create
```

The server owns a single data file. Pass `--data FILE` and `--uploads DIR` to choose paths for chat state and attachment bytes. Back up both paths together while the server is stopped. State changes use an atomic snapshot replacement, and one process at a time may open the data file. Each process keeps its event queues and presence in memory. Clients register a new queue after a restart.

## NYC Lean Chat frontend (`lean-wasm`)

Lip ships a native Lean WebAssembly port of the customized NYC Lean Chat frontend (`web/`), built with `lean-wasm` and `lean-web`. It implements the NYC Lean visual shell (framed navy/cream/orange theme, light/dark/auto color schemes, `Bricolage Grotesque` & `Lato` typography, far-left navigation rail, and `<768px` mobile pill bar) and Slack-mode workflows (collapsed channel timelines with thread summaries, "Reply in thread" topic creation, right-hand thread panel with "Also send to #channel", DM rail view with previews, "New message" `To:` recipient bar, reactions, inline editing, file uploads, search, drafts, scheduled messages, and real-time event long-polling).

```sh
bazel build //cmd/lip:lip //web:site
bazel-bin/cmd/lip/lip serve --web-root bazel-bin/web/site --port 8080
```

### Legacy Zulip 13.3 JS bundle (optional)

You can also serve the prepared Zulip 13.3 JS bundle using Python 3 with Jinja2 and the [Zulip 13.3 release archive](https://download.zulip.com/server/zulip-server-13.3.tar.gz). The preparation tool downloads and verifies the published NYC Lean Chat asset overlay. Use the same command without `--nyc-lean` for the upstream frontend.

```sh
curl -fLO https://download.zulip.com/server/zulip-server-13.3.tar.gz
tar -xzf zulip-server-13.3.tar.gz
python3 tools/prepare-zulip-web.py --nyc-lean ./zulip-server-13.3 ./lip-web
bazel-bin/cmd/lip/lip serve --web-root ./lip-web --port 8080
```

Lip owns the sign-in page, session, and initial-state payload. The compiled frontend, its templates, and static assets remain in the prepared web root.

## Compatibility

The target is the NYC Lean Chat build `13.3-42-g0fd479f585`, which uses Zulip feature level 517. Lip implements the chat workflows exercised by that frontend. It supports one organization with local accounts, Google OAuth / OIDC sign-in, and a single-server store. Zulip database import, federation or multi-organization hosting, email invitations and delivery, mobile push, bots and outgoing integrations, billing, and some organization administration endpoints are outside the current implementation. Markdown covers common chat syntax and selected Zulip extensions.
