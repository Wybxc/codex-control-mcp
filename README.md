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

`status` discovers and connects to the daemon, verifies its running version, and reports the socket and schema generator. `schema list` shows every discovered method with an `executable`, `excluded`, or `unsupported` status. An unsupported entry includes the compilation error. Use `--schema-dir` to inspect an exported bundle offline.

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
  --mcp.command='/usr/bin/env -i PATH=/usr/bin:/bin HOME=/home/codex /absolute/path/codex-mcp serve stdio --codex /absolute/path/codex'
```

Adjust `HOME` and the executable paths to match the host. Include `CODEX_HOME` in the clean environment when using a non-default daemon installation. Use a single active tunnel client for a stdio binding. In ChatGPT, add the custom MCP server with the tunnel connection and test `codex_thread_goal_get` on a known test thread.

## Cloudflare Tunnel and Access

Run Streamable HTTP on an owner-only Unix socket. Run `cloudflared` with access to that socket and configure a Cloudflare Access policy for the intended users. For an OAuth-capable MCP client, use Access Managed OAuth and have `cloudflared` verify the Access JWT with the application's audience. [Secure MCP servers](https://developers.cloudflare.com/cloudflare-one/access-controls/ai-controls/secure-mcp-servers/) · [Cloudflared origin options](https://developers.cloudflare.com/api/python/resources/zero_trust/subresources/tunnels/subresources/cloudflared/)

```sh
mkdir -m 700 /private/runtime/codex-mcp
codex-mcp serve http --socket /private/runtime/codex-mcp/mcp.sock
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

## Control tools

The bridge provides a built-in set of thread, goal, turn, project, and model controls. An authenticated client can use every available control on that bridge. Legacy `--allow` and `--deny` options are rejected. Review the `schema list` output and the gateway's audience when migrating an installation that previously exposed only a subset.

Unknown methods are excluded. A control with an incompatible schema is disabled individually and `schema list` reports the reason. The bridge rejects an unreadable protocol description or a daemon and schema generator version mismatch before activating a connection.

Use `projectId` to associate a new thread with an existing Codex project when the daemon supports projects. Thread creation and turn start support model selection through the configured provider. Turn start also supports reasoning effort and structured output. Create a thread in an official Codex client when you need a different working directory. The reviewed Codex 0.175.0 implementation can persist project trust when a caller supplies a working directory, so the bridge keeps that setting out of thread creation and uses the daemon's existing workspace settings. [Codex thread creation and project trust](https://github.com/openai/codex/blob/rust-v0.175.0/codex-rs/app-server/src/request_processors/thread_processor.rs#L1439-L1512) · [Codex turn settings](https://github.com/openai/codex/blob/rust-v0.175.0/codex-rs/app-server/src/request_processors/turn_processor.rs#L703-L741)

1. Find a thread ID with `codex_thread_list`. Use `codex_thread_start` to create a thread or `codex_thread_resume` to load an existing one.
2. Read a goal with `codex_thread_goal_get`. Goal mutations through the bridge may omit `origin` or supply `"automatic"` where the daemon supports it. Use an official Codex client for changes that need to be recorded as an explicit user action. [Codex goal provenance](https://github.com/openai/codex/blob/rust-v0.175.0/codex-rs/app-server/src/request_processors/thread_goal_processor.rs#L183-L195)
3. Save the turn ID returned by `codex_turn_start`. Use `codex_turn_steer` to steer a running turn and `codex_turn_interrupt` to stop it. Use `codex_thread_turns_list` or an official client to check progress.
4. With official Remote Control paired, open the same thread in ChatGPT. Handle approvals and input requests in an official client subscribed to that thread.

## Security boundary

The gateway or local transport controls who can reach the bridge. The bridge checks that a request matches a built-in control, the daemon's schema, and any additional parameter restrictions. It sends the exact method and parameters captured at admission. Sandbox enforcement, approvals, permission profiles, and managed requirements remain with Codex. Schema compatibility checks describe the interface. The safety semantics of each native control depend on Codex's upstream contract.

The bridge excludes direct shell and filesystem RPCs, permission and approval changes, privileged instruction and history injection, and account or Remote Control administration. Turn tools accept user text without interpreting its content as a safety or approval decision. Handle approvals and input requests in an official client.

Keep bearer files, tunnel secrets, sockets, and daemon state outside task workspaces. The bridge passes a small allowlist of discovery variables to Codex CLI children. Dedicated tunnel and bridge credentials stay out of that environment. HTTP identity headers supplied by callers confer no authorization. TCP connections require a bearer token. Unix HTTP relies on operating-system access to the owner-only socket directory.

The bridge and the daemon have independent entry points. Protect the Managed Daemon socket and its parent directory with OS permissions, a task sandbox, or a separate service identity. The daemon socket can be reached directly by anything that the OS permits to connect. The tested macOS workspace-write sandbox denied a direct connection with either network setting. Verify the policy on each deployment host. Owner-only files and bearer tokens share the trust boundary of unrestricted same-UID code. Root and kernel access are outside the application boundary.

The bridge admits up to 32 pending daemon calls per connection and bounds the send and notification queues. The HTTP backend admits up to 64 active requests and limits request bodies to 1 MiB. Treat the stdio pipe as trusted process I/O and apply connection limits and timeouts at remote ingress.

## Protocol scope and verification

The compiler supports a Draft 7 profile for Codex bundles. It handles boolean schemas, JSON types, literals, enumeration, `allOf`, `anyOf`, `oneOf`, `not`, object properties, homogeneous array items, and numeric and size bounds. Bundle-local JSON Pointers support recursive and relative cross-file references. The compiler closes reachable references for selected tools and rejects unsupported constraints and scope-changing keywords. Draft 7 reference siblings are ignored and formats are annotations. Request IDs support a plain integer or number schema, including the Codex union with strings. The same schema representation drives rendering and validation. Validation reports resource exhaustion separately from a constraint violation.

Parameterless native calls use an empty object. Required objects pass through directly when the root explicitly declares `type: "object"`, including through a short reference chain. Other parameters use the `params` field. Restricted controls always require an object, even when the upstream schema permits omission or null. Published schemas preserve the intersection of upstream and built-in rules. Native optional parameters preserve the distinction between omission and explicit null.

The MCP SDK supplies transports and JSON-RPC message types. Warp serves the WAI application on TCP or a pre-bound Unix socket, and `wai-extra` enforces the body limit. A nonblocking STM admission check caps active HTTP requests. The reviewed `json-rpc` runtime exposes disconnects without tracking whether the writer claimed a request, so the bridge tracks that transition in STM. `network-uri` resolves bundle-relative URIs. The reviewed JSON Pointer and schema packages have incompatible dependency bounds or target other schema drafts. [WAI request size limit](https://hackage.haskell.org/package/wai-extra/docs/Network-Wai-Middleware-RequestSizeLimit.html) · [JSON-RPC](https://hackage.haskell.org/package/json-rpc) · [JSON Pointer](https://hackage.haskell.org/package/json-pointer-aeson) · [Draft 4 validator](https://hackage.haskell.org/package/hjsonschema) · [2020-12 validator](https://hackage.haskell.org/package/jsonschema)

On reconnect, the bridge checks the daemon's reported version against the configured schema generator and refreshes the catalog when the generator identity changes. It emits `notifications/tools/list_changed` when the executable catalog changes. Each connection has new request state. A request can be canceled before the writer claims it. After claim, a timeout or disconnect can leave the outcome unknown. The bridge never replays a request from a previous connection. Use `codex_turn_interrupt` to stop a turn, and check the thread before retrying an operation whose outcome is unknown.

`cabal build all` and `cabal test all` provide local verification. The tests exercise schema and codec properties, parameter admission, tool compatibility, and RPC delivery and concurrency on a simulated wire. To review an upgrade offline, export its schemas and run `codex-mcp schema list --schema-dir ./schemas`.
