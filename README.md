# Codex Control MCP

`codex-mcp` exposes tools generated from the local Codex Managed Daemon's RPC schema. The bridge and official Codex clients share threads, goals, and turns on the same daemon. The official client or CLI manages the daemon and Remote Control pairing. An external tunnel or gateway handles remote identity and authorization.

## Quick start

Install the bridge on macOS or Linux with GHC 9.6 or later and Cabal. Run the bridge on the machine with the Codex Managed Daemon. [Managed Daemon guide](https://github.com/openai/codex/blob/rust-v0.175.0/codex-rs/app-server-daemon/README.md)

```sh
cabal install exe:codex-mcp
codex-mcp status
codex-mcp serve stdio
```

For a local MCP client, use `codex-mcp` as its stdio server command and put both `codex-mcp` and `codex` on the client's `PATH`.

```json
{
  "mcpServers": {
    "codex-local": {
      "command": "codex-mcp",
      "args": ["serve", "stdio"]
    }
  }
}
```

## Working with Codex

1. Find a task with `codex_thread_list`. Check it with `codex_thread_read`, `codex_thread_turns_list`, or `codex_thread_items_list`.
2. Use `codex_thread_start` to create a thread or `codex_thread_resume` to continue an existing one. Start a task with `codex_turn_start` and keep the returned turn ID. Model selection uses the thread's configured provider. Turn start also supports reasoning effort and a final output schema.
3. Use the goal tools to read, update, or clear a goal. For goal mutations through the bridge, omit `origin` or use `"automatic"` when advertised. Use an official Codex client for changes that must be recorded as explicit user actions. [Codex goal provenance](https://github.com/openai/codex/blob/rust-v0.175.0/codex-rs/app-server/src/request_processors/thread_goal_processor.rs#L183-L195)
4. Use `codex_turn_steer` to redirect a running turn or `codex_turn_interrupt` to stop it. Use the thread tools to rename or archive a task.
5. Open the same thread in an official Codex client for approvals, input requests, or handoff. With Remote Control paired, you can also open it in ChatGPT.

To start in a specific working directory, open that folder in an official Codex client and create the thread there. For example, run `codex` from the directory in your terminal. Find that thread with `codex_thread_list` and continue it through the bridge. Resuming by ID uses the existing thread context, while forking copies thread history. In the reviewed Codex 0.175.0 implementation, passing a working directory during thread creation can persist project trust. The bridge leaves that operation to the official client. [Codex thread creation and project trust](https://github.com/openai/codex/blob/rust-v0.175.0/codex-rs/app-server/src/request_processors/thread_processor.rs#L1439-L1512) · [Codex thread lifecycle](https://learn.chatgpt.com/docs/app-server#threads)

When the daemon advertises `projectId`, it associates a new thread with an existing project. Its execution directory is configured separately. The stable Codex 0.175.0 bundle supports 17 bridge controls, including task creation, resume, steering, and interruption. Starting the bridge with `--experimental` adds project listing and lookup, individual item lookup, and fields such as `projectId` and the initial turn page on resume. [Codex project association](https://github.com/openai/codex/blob/rust-v0.175.0/codex-rs/app-server/src/request_processors/thread_processor.rs#L1289-L1326)

## Remote access

### OpenAI Secure MCP Tunnel

Configure a private tunnel for the intended Platform organization and ChatGPT workspace. Run the official `tunnel-client` on a machine that can reach OpenAI and the daemon. Store its control-plane key in an owner-only file outside any task workspace. Use a clean child environment as shown below. The current tunnel client launches its stdio command with the parent environment unless the command clears it. [Setup guide](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels) · [Client source](https://github.com/openai/tunnel-client/blob/master/pkg/mcpclient/stdio_command.go)

```sh
tunnel-client run \
  --control-plane.tunnel-id=tunnel_YOUR_ID \
  --control-plane.api-key=file:/private/runtime/openai-tunnel.key \
  --mcp.command='/usr/bin/env -i PATH=/usr/bin:/bin HOME=/home/codex /absolute/path/codex-mcp serve stdio --codex /absolute/path/codex'
```

Adjust `HOME` and the executable paths to match the host. Include `CODEX_HOME` in the clean environment when using a non-default daemon installation. Use a single active tunnel client for a stdio binding. In ChatGPT, add the custom MCP server with the tunnel connection and test `codex_thread_goal_get` on a known test thread.

### Cloudflare Tunnel and Access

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

## Troubleshooting

- **The bridge cannot connect.** Run `codex-mcp status` and check the bridge's stderr. Use `--codex PATH` for the discovery CLI, `--managed-codex PATH` for a matching schema generator, and `--codex-socket PATH` for the daemon socket. The `serve http --socket PATH` option sets the MCP listener.
- **A tool is missing.** Run `codex-mcp schema list`, with `--experimental` if enabled on the server. `missing` means the daemon does not advertise a built-in control. `unsupported` reports a schema incompatibility for an advertised control. `excluded` identifies an RPC outside the bridge's control set. `executable` identifies a callable tool. The bridge stays connected if the catalog is empty and reports that condition on stderr.
- **An older launch command fails.** Legacy `--allow` and `--deny` options are rejected. Review `schema list` and the gateway's audience when migrating an installation that previously exposed a subset of the controls.
- **A turn is waiting.** Check its thread status and open the thread in an official client to answer pending approvals or input requests.
- **A call timed out or disconnected.** Use the reported delivery outcome to decide whether to retry. If the outcome is unknown, check the thread before repeating the operation. Set the response deadline with `--rpc-timeout SECONDS`.

## Security model

The gateway or local transport controls who can reach the bridge. The bridge checks that a request matches a built-in control, the daemon's schema, and any additional parameter restrictions. It sends the exact method and parameters captured at admission. Sandbox enforcement, approvals, permission profiles, and managed requirements remain with Codex. Schema compatibility checks describe the interface. The safety semantics of each native control depend on Codex's upstream contract.

The bridge excludes direct shell and filesystem RPCs, permission and approval changes, privileged instruction and history injection, and account or Remote Control administration. Turn tools accept user text without interpreting its content as a safety or approval decision. Handle approvals and input requests in an official client.

Keep bearer files, tunnel secrets, sockets, and daemon state outside task workspaces. The bridge passes a small allowlist of discovery variables to Codex CLI children. Dedicated tunnel and bridge credentials stay out of that environment. HTTP identity headers supplied by callers confer no authorization. TCP connections require a bearer token. Unix HTTP relies on operating-system access to the owner-only socket directory.

The bridge and the daemon have independent entry points. Protect the Managed Daemon socket and its parent directory with OS permissions, a task sandbox, or a separate service identity. The daemon socket can be reached directly by anything that the OS permits to connect. The tested macOS workspace-write sandbox denied a direct connection with either network setting. Verify the policy on each deployment host. Owner-only files and bearer tokens share the trust boundary of unrestricted same-UID code. Root and kernel access are outside the application boundary.

The bridge admits up to 32 pending daemon calls per connection and bounds the send and notification queues. The HTTP backend admits up to 64 active requests and limits request bodies to 1 MiB. Treat the stdio pipe as trusted process I/O and apply connection limits and timeouts at remote ingress.

## Architecture

The compiler supports a Draft 7 profile for Codex bundles. It handles boolean schemas, JSON types, literals, enumeration, `allOf`, `anyOf`, `oneOf`, `not`, object properties, homogeneous array items, and numeric and size bounds. Bundle-local JSON Pointers support recursive and relative cross-file references. The compiler closes reachable references for selected tools and rejects unsupported constraints and scope-changing keywords. Draft 7 reference siblings are ignored and formats are annotations. Request IDs support a plain integer or number schema, including the Codex union with strings. The same schema representation drives rendering and validation. Validation reports resource exhaustion separately from a constraint violation. Compatibility checking detects obvious contradictions at the root and through references and conjunctions. Admission always evaluates the full upstream schema and the built-in constraints.

Parameterless native calls use an empty object. Required objects pass through directly when the root explicitly declares `type: "object"`, including through a short reference chain. Other parameters use the `params` field. Restricted controls always require an object, even when the upstream schema permits omission or null. Published schemas preserve the intersection of upstream and built-in rules. Restricted plain records accept only fields declared by the daemon and reviewed by the bridge. Native optional parameters preserve the distinction between omission and explicit null.

The MCP SDK supplies transports and JSON-RPC message types. Warp serves the WAI application on TCP or a pre-bound Unix socket, and `wai-extra` enforces the body limit. A nonblocking STM admission check caps active HTTP requests. The reviewed `json-rpc` runtime exposes disconnects without tracking whether the writer claimed a request, so the bridge tracks that transition in STM. `network-uri` resolves bundle-relative URIs. The reviewed JSON Pointer and schema packages have incompatible dependency bounds or target other schema drafts. [WAI request size limit](https://hackage.haskell.org/package/wai-extra/docs/Network-Wai-Middleware-RequestSizeLimit.html) · [JSON-RPC](https://hackage.haskell.org/package/json-rpc) · [JSON Pointer](https://hackage.haskell.org/package/json-pointer-aeson) · [Draft 4 validator](https://hackage.haskell.org/package/hjsonschema) · [2020-12 validator](https://hackage.haskell.org/package/jsonschema)

The same compilation produces executable tools and diagnostics. On reconnect, the bridge checks the daemon's reported version against the configured schema generator and refreshes the catalog when the generator identity changes. It reports available, incompatible, and missing controls on stderr. It emits `notifications/tools/list_changed` when published names, descriptions, or input schemas change. While offline, the bridge can list the last verified catalog. Calls require a live connection, and each connection has new request state. A request can be canceled before the writer claims it. After claim, a timeout or disconnect can leave the outcome unknown. The bridge never replays a request from a previous connection. Use `codex_turn_interrupt` to stop a turn, and check the thread before retrying an operation whose outcome is unknown.

## Development

```sh
cabal build all
cabal test all
codex-mcp schema list --schema-dir ./schemas
```

The tests exercise schema and codec properties, parameter admission, catalog diagnostics, and RPC concurrency on a simulated wire. The offline compatibility fixtures use excerpts from the Codex 0.175.0 generator's stable and experimental bundles. [Fixture provenance](test/fixtures/codex-0.175.0/README.md)
