# Codex MCP Bridge

`codex-mcp` exposes client RPCs from the local Codex Managed Daemon as MCP tools. The bridge and official Codex clients connect to the same daemon and share threads, goals, and turns. Use the official client or CLI to install, start, and upgrade the daemon and pair it with Remote Control.

## Installation and setup

You need macOS or Linux, GHC 9.6 or later, Cabal, a Codex CLI that supports `codex app-server daemon version`, and a running Managed Daemon. Follow the official guide to configure the daemon and Remote Control. [Managed Daemon guide](https://github.com/openai/codex/blob/rust-v0.174.0/codex-rs/app-server-daemon/README.md)

```sh
cabal build
cabal test
cabal install exe:codex-mcp

codex-mcp status
codex-mcp schema list --experimental
```

`status` connects to the daemon, completes the initialization handshake, and prints the socket path, running version, installed Managed Codex version, and schema generator details. `schema list` lists RPC methods, their MCP tool names, and whether each tool is exposed. Use `schema list --schema-dir DIR` to inspect an exported schema bundle offline.

For stdio, configure your MCP client as shown below. Make sure its `PATH` includes both executables, or specify their absolute paths.

```json
{
  "mcpServers": {
    "codex-local": {
      "command": "codex-mcp",
      "args": ["serve", "--transport", "stdio", "--experimental"]
    }
  }
}
```

`--codex PATH` selects the CLI used for daemon discovery. `--managed-codex PATH` overrides the discovered schema generator. `--socket PATH` connects directly to an existing socket and uses the binary selected by `--managed-codex` or `--codex` to generate schemas. Each connection checks the running version returned by the handshake. `--experimental` enables experimental capabilities in the Codex handshake and includes experimental methods in the schema.

## Working with threads, goals, and turns

1. Call `codex_thread_list` to find a thread ID. Use `codex_thread_start` to create a thread or `codex_thread_resume` to load an existing one.
2. Read a goal with `codex_thread_goal_get`. Use `codex_thread_goal_set` to make a user-authorized change and supply the origin field specified by the current tool schema. In Codex 0.174.0, send `threadId`, `objective`, and `origin: "user"` to set a goal on the user's behalf.
3. Save the turn ID returned by `codex_turn_start`. Use `codex_turn_steer` to steer a running turn and `codex_turn_interrupt` to stop it. Check progress with `codex_thread_turns_list` or an official client.
4. Once Remote Control is enabled and paired, open the same thread in the ChatGPT app to continue working with it. Use an official client subscribed to the thread to handle command approvals, file-change approvals, and input requests. When an approval is required, make sure that client is connected and has the thread open.

An RPC response reports the outcome of that RPC. Codex reports turn completion separately. Canceling an MCP request stops the client from waiting. A timeout, cancellation, or disconnect can leave the outcome of a dispatched RPC unknown. Check the thread before issuing the operation again.

On reconnect, the bridge checks the daemon version, regenerates tools when needed, and sends a tool-list change notification when the transport supports it. During a disconnect, clients can still display the last catalog, and calls fail with an unavailable error. Once the connection is restored, calls use the catalog associated with the new connection. Clients can receive change notifications over stdio or through HTTP transports that support MCP subscriptions. Older HTTP clients can fetch the tool list again.

## Tool access policy

The default allowlist exposes common thread, goal, and turn methods. Repeat `--allow RPC` to replace the default allowlist, and use `--deny RPC` to exclude specific methods. Use the slash-separated, case-sensitive RPC names from the generated schema.

```sh
codex-mcp serve --experimental --allow thread/list --allow thread/goal/get
```

`--allow '*'` exposes every eligible RPC. Initialization, Remote Control management, Guardian approval overrides, and test methods are reserved for the protocol or official clients. Callers share the daemon's account, sessions, and execution permissions. Issue credentials only to people or services authorized to operate that daemon. Restrict access to methods that create or resume threads, start turns, change configuration, or run commands.

Tool names start with `codex_`. The bridge lowercases RPC names and replaces characters other than ASCII letters and digits with underscores. A name collision prevents the catalog from loading. Required object parameters go directly under `arguments`. Other parameter shapes go under `arguments.params`. The running Codex binary generates the schemas, and the bridge preserves Draft 7 parameter constraints, relative file references, and recursive references. Unresolved references, unsupported dialects, and keywords that change reference scope produce diagnostics.

## Streamable HTTP and remote authentication

HTTP binds to loopback and serves Streamable HTTP at `http://127.0.0.1:8765/mcp` by default. Use `--host ::1` for IPv6. The server authenticates MCP requests with a bearer token and validates the HTTP Host and browser Origin headers. Use `--allow-origin https://example.net` to allow a specific browser origin.

```sh
(umask 077 && openssl rand -hex 32 > codex-mcp.token)
codex-mcp serve --transport http --host 127.0.0.1 --port 8765 \
  --token-file codex-mcp.token --experimental
```

You can set `CODEX_MCP_TOKEN` in place of a token file. Local MCP clients that support bearer tokens can connect directly. For remote access, use an HTTPS reverse proxy that sets `Host` to `127.0.0.1:8765` and preserves MCP request headers, HTTP status codes, and SSE streaming.

For a custom MCP connection in ChatGPT, you can use an existing OAuth 2.1 authorization server. It must support the MCP authorization code flow with PKCE, publish discovery metadata, and provide a token introspection endpoint that accepts client credentials. It must also issue audience-restricted access tokens for the exact MCP resource URI. Register the bridge's introspection client so that only valid access tokens for that resource are reported as active. [RFC 7662](https://www.rfc-editor.org/rfc/rfc7662)

Save the configuration below as `oauth.json` and supply `CODEX_MCP_OAUTH_SECRET` through the process environment. Each entry in `subjects` must match a `sub` returned by the authorization server's introspection endpoint.

```json
{
  "resource": "https://mcp.example.com/mcp",
  "issuer": "https://auth.example.com",
  "introspectionEndpoint": "https://auth.example.com/introspect",
  "introspectionClientId": "codex-mcp-resource-server",
  "scope": "codex:control",
  "subjects": ["authorized-user-id"]
}
```

```sh
codex-mcp serve --transport http --oauth-config oauth.json --experimental
```

The HTTPS proxy should forward `/mcp` and `/.well-known/oauth-protected-resource/mcp` to the same loopback backend, preserve the client's `Authorization` header, and pass through SSE. This Caddy example assumes the domain points to an HTTPS endpoint you control.

```caddyfile
mcp.example.com {
    @bridge path /mcp /.well-known/oauth-protected-resource/mcp
    reverse_proxy @bridge 127.0.0.1:8765 {
        header_up Host 127.0.0.1:8765
        flush_interval -1
    }
}
```

The bridge publishes protected resource metadata and validates each access token's active status, audience, scope, and subject. In ChatGPT, select OAuth and enter the public MCP URL configured above.

An existing authentication gateway can also handle OAuth discovery and user-level authorization at the proxy. After authorizing a request, it can replace the upstream credentials with a bearer token shared only by the gateway and the bridge. Configure the bridge in bearer-token mode for this setup. [ChatGPT plugin authentication](https://developers.openai.com/plugins/build/auth) · [Add a custom MCP server](https://developers.openai.com/api/docs/guides/custom-mcp-server)

## Verification

`cabal test` covers OAuth audience, identity, and scope checks, JSON-RPC encoding and decoding, tool generation, recursive and cross-file schema references, access policy, out-of-order responses, approval handling by official clients, timeouts, cancellation, and disconnect cleanup.

For end-to-end verification, run `status` to check the running version, then operate on the same test thread from an MCP client and through official Remote Control. To check recovery after a restart or upgrade, perform the maintenance using the official Codex tooling, then list the tools again and read the same thread.
