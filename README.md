# Lip

Lip is a Lean 4 chat server for the Zulip 13.3 API used by the NYC Lean Chat web client. It serves the client and its `/json/` routes on the same origin, and also provides the HTTP Basic-authenticated `/api/v1/` routes.

Channel timelines use Zulip topics. Starting a Slack-style thread moves the selected message from the empty topic into a named topic. The server implements live events, channel and DM history, search, channel membership and topic preferences, message edits and reactions, unread and starred flags, attachments, drafts, presence and typing, scheduled messages, and private reminders.

## Build and test

Install Bazel 8.5 or newer, elan with Lean 4.31.0, and a C toolchain. Password operations use OpenSSL 3.2 or newer. Bazel is the primary build and test entry point.

```sh
elan toolchain install leanprover/lean4:v4.31.0
bazel build //...
bazel test //...
bazel run //:lean_lsp
```

The executable is `bazel-bin/cmd/lip/lip`. Use `elan run leanprover/lean4:v4.31.0 lake build` for a Lake build and editor support.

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

For API access, retrieve the API key with `lip api-key EMAIL` while the server is stopped, or post the account's username and password to `/api/v1/fetch_api_key`. An authenticated request such as the following prompts for the API key.

```sh
curl --user alice@example.test http://127.0.0.1:8080/api/v1/users/me
curl --user alice@example.test \
  --data-urlencode 'name=general' \
  http://127.0.0.1:8080/api/v1/channels/create
```

The server owns a single data file. Pass `--data FILE` and `--uploads DIR` to choose paths for chat state and attachment bytes. Back up both paths together while the server is stopped. State changes use an atomic snapshot replacement, and one process at a time may open the data file. Each process keeps its event queues and presence in memory. Clients register a new queue after a restart.

## NYC Lean Chat frontend

Prepare the web root using Python 3 with Jinja2 and the [Zulip 13.3 release archive](https://download.zulip.com/server/zulip-server-13.3.tar.gz). The preparation tool downloads and verifies the published NYC Lean Chat asset overlay. Use the same command without `--nyc-lean` for the upstream frontend.

```sh
curl -fLO https://download.zulip.com/server/zulip-server-13.3.tar.gz
tar -xzf zulip-server-13.3.tar.gz
python3 tools/prepare-zulip-web.py --nyc-lean ./zulip-server-13.3 ./lip-web
bazel-bin/cmd/lip/lip serve --web-root ./lip-web --port 8080
```

Lip owns the sign-in page, session, and initial-state payload. The compiled frontend, its templates, and static assets remain in the prepared web root.

## Compatibility

The target is the NYC Lean Chat build `13.3-42-g0fd479f585`, which uses Zulip feature level 517. Lip implements the chat workflows exercised by that frontend. It supports one organization with local accounts and a single-server store. Zulip database import, federation or multi-organization hosting, email invitations and delivery, OAuth, mobile push, bots and outgoing integrations, billing, and some organization administration endpoints are outside the current implementation. Markdown covers common chat syntax and selected Zulip extensions.
