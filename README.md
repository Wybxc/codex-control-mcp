# Codex Control MCP

`codex-mcp` exposes tools generated from the local Codex Managed Daemon's RPC schema. The bridge and official Codex clients share threads, goals, and turns on the same daemon. The official client or CLI manages the daemon and Remote Control pairing. An external tunnel or gateway handles remote identity and authorization.

## Installation

You need macOS or Linux, GHC 9.6 or later, Cabal, a Codex CLI with `codex app-server daemon version`, and a running Managed Daemon. [Managed Daemon guide](https://github.com/openai/codex/blob/rust-v0.174.0/codex-rs/app-server-daemon/README.md)

```sh
cabal build
cabal test
cabal install exe:codex-mcp

codex-mcp status
codex-mcp schema list --experimental
codex-mcp schema list --schema-dir ./schemas
```

`status` discovers and connects to the daemon, verifies its running version, and reports the socket and schema generator. `schema list` shows the discovered tools and their exposure status. Use `--schema-dir` to inspect an exported bundle offline.

Use `--codex PATH` for the discovery CLI, `--managed-codex PATH` for the schema generator, and `--codex-socket PATH` for the **daemon** socket. On `serve http`, `--socket PATH` selects the **MCP HTTP** listener. `--experimental` enables experimental capabilities in the daemon handshake and schema. `--rpc-timeout SECONDS` controls how long an MCP call waits for a daemon response.

## Local stdio

Point the MCP client at both executables through its `PATH` or use absolute paths.

```json
{
  "mcpServers": {
    "codex-local": {
      "command": "codex-mcp",
      "args": ["serve", "stdio", "--experimental"]
    }
  }
}
```

## OpenAI Secure MCP Tunnel

Configure a private tunnel for the intended Platform organization and ChatGPT workspace. Run the official `tunnel-client` on a machine that can reach OpenAI and the daemon. Store its control-plane key in an owner-only file outside any task workspace. Use a clean child environment as shown below. The current tunnel client launches its stdio command with the parent environment unless the command clears it. [Setup guide](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels) · [Client source](https://github.com/openai/tunnel-client/blob/master/pkg/mcpclient/stdio_command.go)

```sh
tunnel-client run \
  --control-plane.tunnel-id=tunnel_YOUR_ID \
  --control-plane.api-key=file:/private/runtime/openai-tunnel.key \
  --mcp.command='/usr/bin/env -i PATH=/usr/bin:/bin HOME=/home/codex /absolute/path/codex-mcp serve stdio --codex /absolute/path/codex --allow thread/goal/get'
```

Adjust `HOME` and the executable paths to match the host. Include `CODEX_HOME` in the clean environment when using a non-default daemon installation. Use a single active tunnel client for a stdio binding. In ChatGPT, add the custom MCP server with the tunnel connection and test `codex_thread_goal_get` on a known test thread.

## Cloudflare Tunnel and Access

Run Streamable HTTP on an owner-only Unix socket. Run `cloudflared` with access to that socket and configure a Cloudflare Access policy for the intended users. For an OAuth-capable MCP client, use Access Managed OAuth and have `cloudflared` verify the Access JWT with the application's audience. [Secure MCP servers](https://developers.cloudflare.com/cloudflare-one/access-controls/ai-controls/secure-mcp-servers/) · [Cloudflared origin options](https://developers.cloudflare.com/api/python/resources/zero_trust/subresources/tunnels/subresources/cloudflared/)

```sh
mkdir -m 700 /private/runtime/codex-mcp
codex-mcp serve http --socket /private/runtime/codex-mcp/mcp.sock --allow thread/goal/get
```

Example ingress for a locally managed tunnel. Replace the hostname, Access team, and audience with the test application's settings.

```yaml
ingress:
  - hostname: mcp.example.com
    service: unix:/private/runtime/codex-mcp/mcp.sock
    originRequest:
      httpHostHeader: localhost
      access:
        required: true
        teamName: YOUR_TEAM
        audTag:
          - YOUR_ACCESS_APPLICATION_AUDIENCE
  - service: http_status:404
```

Connect an authorized MCP client to `https://mcp.example.com/mcp`, then check that an unauthorized request is rejected and an authorized client can read the test goal. For service-to-service checks use an Access service token and a **Service Auth** policy. Use the client OAuth flow to verify user authorization separately. [Access service tokens](https://developers.cloudflare.com/cloudflare-one/access-controls/service-credentials/service-tokens/)

A general HTTPS gateway can use loopback TCP instead. It must attach a backend bearer token **after** authenticating the caller. Configure header translation in the authenticated gateway. For an HTTP origin with backend authentication, preserve SSE and set the upstream `Host` to the bridge's loopback address and port.

```sh
(umask 077 && openssl rand -hex 32 > /private/runtime/codex-mcp/bridge.token)
codex-mcp serve http --port 8765 --token-file /private/runtime/codex-mcp/bridge.token
```

TCP defaults to `127.0.0.1:8765` and requires the token on MCP requests. Use `--host ::1` for IPv6. The MCP endpoint path is `/mcp`. For an intentional browser-based client, allow its exact origin with `--allow-origin`.

## Tools and access policy

The default policy exposes common thread, goal, and turn methods. Repeat `--allow RPC` to replace the default list. `--allow '*'` selects all methods reviewed as eligible. `--deny RPC` excludes a method from either list. Use exact RPC names from `schema list`.

```sh
codex-mcp serve stdio --allow thread/list --allow thread/goal/get
```

The bridge checks the policy both when listing and when calling tools. Direct shell, filesystem, configuration, account administration, and approval RPCs are outside the eligible set. Thread and turn creation use the daemon's existing execution settings. The bridge rejects per-call overrides for permissions, sandbox, workspace roots, provider, and other execution-context fields. Turn tools accept text input. Published tool schemas incorporate these restrictions and the compiler checks calls against the same schemas.

1. Find a thread ID with `codex_thread_list`. Use `codex_thread_start` to create a thread or `codex_thread_resume` to load an existing one.
2. Read a goal with `codex_thread_goal_get`. For a user-authorized change, call `codex_thread_goal_set` with the origin specified by the current schema. Codex 0.174.0 uses `origin: "user"`.
3. Save the turn ID returned by `codex_turn_start`. Use `codex_turn_steer` to steer a running turn and `codex_turn_interrupt` to stop it. Use `codex_thread_turns_list` or an official client to check progress.
4. With official Remote Control paired, open the same thread in ChatGPT. Handle approvals and input requests in an official client subscribed to that thread.

## Security boundary

Keep bearer files, tunnel secrets, sockets, and daemon state outside task workspaces. The bridge passes a small allowlist of discovery variables to Codex CLI children. Dedicated tunnel and bridge credentials stay out of that environment. HTTP identity headers supplied by callers confer no authorization. TCP connections require a bearer token. Unix HTTP relies on operating-system access to the owner-only socket directory.

The bridge and the daemon have independent entry points. Protect the Managed Daemon socket and its parent directory with OS permissions, a task sandbox, or a separate service identity. The daemon socket can be reached directly by anything that the OS permits to connect. The tested macOS workspace-write sandbox denied a direct connection with either network setting. Verify the policy on each deployment host. Owner-only files and bearer tokens share the trust boundary of unrestricted same-UID code. Root and kernel access are outside the application boundary.

The bridge admits up to 32 pending daemon calls per connection, bounds the send and notification queues, and applies HTTP concurrency and body limits. Treat the stdio pipe as trusted process I/O and apply connection limits and timeouts at remote ingress.

## Protocol scope and verification

The compiler supports the Draft 7 constructs used in current Codex bundles, including recursive and relative cross-file references. It rejects unknown constraints in supported envelope and parameter positions. Formats are annotations. Required objects pass through directly, other parameter values use the `params` field, and an omitted field remains distinct from an explicit null. Calls are checked against the current published schema. A schema cannot detect every semantic change to an RPC across versions.

The MCP SDK provides transports and JSON-RPC message types. Warp can serve the SDK's WAI application on a pre-bound Unix socket. The `json-rpc` runtime exposes a disconnect result without the bridge's queued-versus-possibly-sent distinction. The small STM runtime records that distinction at the writer's claim point. `network-uri` resolves bundle-relative URIs. The reviewed JSON Pointer packages target Aeson 1 or Text 1. The reviewed schema validators target Draft 4, 2020-12, or older Aeson releases. The bridge therefore implements a bounded Draft 7 profile using Aeson. [JSON-RPC](https://hackage.haskell.org/package/json-rpc) · [JSON Pointer](https://hackage.haskell.org/package/json-pointer-aeson) · [Draft 4 validator](https://hackage.haskell.org/package/hjsonschema) · [2020-12 validator](https://hackage.haskell.org/package/jsonschema)

`cabal test` covers codec properties, references, policy, concurrent replies, timeout and cancellation, capacity, and disconnect cleanup. For a deployment smoke test, read a disposable thread's goal through each configured transport. Stop waiting for a canceled MCP call and use `codex_turn_interrupt` when you intend to stop a turn. After a lost response, check the thread before repeating an operation that may have executed. On reconnect, the bridge checks the binary identity and publishes a new catalog when needed. It never resends a request from the previous connection.
