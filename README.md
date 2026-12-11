# Codex Control MCP

Control an existing Codex session from any MCP client. Start tasks, inspect and resume threads, manage goals, and steer or interrupt running turns.

The bridge connects to the Codex Managed Daemon, so MCP clients and official Codex clients can work on the same threads. You can start a task through MCP and continue it in the Codex CLI or ChatGPT, including handling approvals and input requests there.

## Getting started

### 1. Install

You need macOS or Linux and a Codex CLI with Managed Daemon support (tested with Codex 0.177.1).

**Homebrew**

```sh
brew install wybxc/tap/codex-mcp
```

To upgrade:

```sh
brew update
brew upgrade codex-mcp
```

**From source**

Requires GHC 9.6 or later, Cabal, and Git. Cabal fetches the pinned MCP SDK source and applies a compatibility fix for the legacy `initialize` response.

```sh
git clone https://github.com/Wybxc/codex-control-mcp.git
cd codex-control-mcp
cabal install exe:codex-mcp
```

Make sure both `codex` and `codex-mcp` are on your PATH. The Homebrew formula installs the bridge, not the Codex CLI.

### 2. Start Codex

Run these commands on the machine where Codex will execute tasks. Sign in with `codex login` first if necessary.

For local use, start the managed daemon:

```sh
codex app-server daemon start
```

To open an interactive Codex session on that same daemon:

```sh
cd /path/to/project
codex --remote unix://
```

Alternatively, for a headless or remote machine, enable Codex Remote Control:

```sh
codex remote-control start
codex remote-control pair
```

Use the pairing code in a compatible ChatGPT client to connect to the machine. See the official [remote connections guide](https://developers.openai.com/codex/remote-connections) and [CLI commands](https://learn.chatgpt.com/docs/developer-commands).

Remote Control is optional. It lets you access Codex itself from ChatGPT; it does not expose the MCP server. The bridge must run on the daemon host, under an account that can access its socket. Do not use `codex remote-control --no-daemon` for the managed-daemon setup.

Check that the bridge can connect:

```sh
codex-mcp status
```

### 3. Connect an MCP client

For a local MCP client that supports stdio, add a server entry like this:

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

The client launches the bridge automatically. Use absolute executable paths if the client does not inherit your shell's PATH.

For clients running on another machine or in the cloud, see [Remote MCP access](#remote-mcp-access).

## Using Codex through MCP

| Tool | Purpose |
| --- | --- |
| `codex_thread_list` | Find existing threads and their IDs |
| `codex_thread_read` | Inspect a thread |
| `codex_thread_start` / `codex_thread_resume` | Create or resume a thread |
| `codex_turn_start` | Submit a task and optionally wait for its answer |
| `codex_turn_wait` | Wait for a result or a request for human attention |
| `codex_thread_turns_list` | Page stored turn history |
| `codex_turn_steer` | Redirect a running turn |
| `codex_turn_interrupt` | Request interruption of a running turn |
| `codex_thread_goal_get` | Inspect a thread's goal |
| `codex_help` | Check the connection, Codex version, and availability of specific controls |

Other available tools cover thread history, goal management, renaming and archiving. The tool catalog is generated from the running Codex version. Add `--experimental` to the server command to include supported experimental methods and fields.

For a short task, call `codex_turn_start` with `waitMs` to submit and wait in one round trip. Supply an existing `threadId` or omit it when the published schema permits creating a normal thread with Codex defaults:

```json
{
  "input": [{"type": "text", "text": "Calculate 37 × 19. Do not call tools."}],
  "waitMs": 10000
}
```

Save the returned `threadId` and `turnId`. Call `codex_turn_wait` with those IDs and an optional `timeoutMs` to continue waiting. The observation budget is at most 15 seconds per call, and waiting can time out or be cancelled while Codex continues working. Omit `waitMs` to return after submission. A wait reports `status`, `terminal`, `waitOutcome`, and any Codex `error`. A completed answer is returned in `finalMessage` when available. A legacy unphased answer carries its own source label. Very large answers carry `finalMessageTruncated` when the text reaches the bridge's cache limit.

If the bridge can see an approval or input request, the wait returns `needsAttention` with the visible request or thread status. Respond in an official Codex client. Visibility depends on the native connection and the backend's request routing. Use a persistent thread Goal to track work across turns.

After a connection loss the bridge can look for recent stored turns using native history. An ephemeral turn depends on the original bridge connection and its bounded observation cache. A wait reports `observationLost` if it cannot re-establish an observation or recover the result. If `thread/items/list` is unsupported for a thread, use `codex_turn_wait` for the answer or `codex_thread_turns_list` for stored turns.

Each control links to the [official App Server reference](https://learn.chatgpt.com/docs/app-server). Follow the MCP input schema for the arguments this bridge accepts. Call `codex_help` with `{}` to check the connection or with `{"tools":["thread/start","codex_turn_start","turn/steer"]}` to look up several controls by exact MCP or native RPC name. Help distinguishes schema exposure from runtime responses on the current connection. An exposed tool has unknown backend availability until an actual call confirms support or returns a definitive unsupported-method response. Help labels a disconnected catalog as historical. Where the version format is recognized, help also shows a candidate release-specific reference alongside the [official Markdown](https://learn.chatgpt.com/docs/app-server.md).

To work in a new project directory, open that directory in an official Codex client and create a thread there, then find it through MCP. Project trust and permission settings remain under the official client's control.

## Remote MCP access

Remote MCP access and Codex Remote Control are independent. You can enable both to let an MCP client delegate work and use ChatGPT to inspect or take over the same tasks.

### OpenAI Secure MCP Tunnel

Follow the [Secure MCP Tunnel setup guide](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels) to create a private tunnel for your organization and workspace. Run the official tunnel client on the Codex host:

```sh
tunnel-client run \
  --control-plane.tunnel-id=tunnel_YOUR_ID \
  --control-plane.api-key=file:/private/runtime/openai-tunnel.key \
  --mcp.command='/usr/bin/env -i PATH=/usr/bin:/bin HOME=/home/codex /absolute/path/codex-mcp serve stdio --codex /absolute/path/codex'
```

Replace the paths and HOME with your actual values. Include CODEX_HOME in the clean environment if you use a non-default Codex home. Keep the key in an owner-only file outside task workspaces and run only one tunnel client per stdio binding.

Add the tunnel-backed MCP server in ChatGPT and verify that it can read an existing thread. The tunnel can apply a per-call deadline, so use short wait windows and save the returned IDs for subsequent calls. Keep the same stdio bridge process available for the lifetime of ephemeral turns.

### Cloudflare Tunnel and Access

Run the bridge over Streamable HTTP using a private Unix socket:

```sh
mkdir -m 700 "$HOME/.codex-mcp"
codex-mcp serve http --socket "$HOME/.codex-mcp/mcp.sock"
```

Configure `cloudflared` to forward requests to that socket. For an OAuth-capable MCP client, configure [Cloudflare Access Managed OAuth](https://developers.cloudflare.com/cloudflare-one/access-controls/ai-controls/secure-mcp-servers/) and require Access JWT verification at the tunnel.

Example ingress (replace the absolute socket path and Access settings):

```yaml
ingress:
  - hostname: mcp.example.com
    service: unix:/home/codex/.codex-mcp/mcp.sock
    originRequest:
      httpHostHeader: localhost
      access:
        required: true
        teamName: YOUR_TEAM
        audTag:
          - YOUR_ACCESS_APPLICATION_AUDIENCE
  - service: http_status:404
```

Connect your authorized MCP client to `https://mcp.example.com/mcp`. Verify that unauthenticated requests are rejected and authorized requests work before using real tasks.

### Other authenticated gateways

For a gateway that needs a TCP backend, use loopback HTTP with a bearer token:

```sh
mkdir -m 700 "$HOME/.codex-mcp"
(umask 077; openssl rand -hex 32 > "$HOME/.codex-mcp/bridge.token")
codex-mcp serve http --port 8765 --token-file "$HOME/.codex-mcp/bridge.token"
```

The endpoint is `http://127.0.0.1:8765/mcp`. The gateway must authenticate and authorize callers before attaching the backend bearer token. Preserve streaming responses and the upstream loopback Host header. Use `--host ::1` for IPv6 or `--allow-origin ORIGIN` for an explicitly trusted browser origin.

## Security

Only grant MCP access to clients you trust to direct Codex tasks. The bridge limits access to supported task controls; direct shell and filesystem RPCs, permission changes, approval responses, and account administration are not exposed. Codex still executes tasks according to its own sandbox, permission and approval policies.

Remote authentication and authorization are the responsibility of the tunnel or gateway. Do not expose an unauthenticated endpoint. Keep credentials, daemon state and sockets outside task workspaces. Protect the daemon socket independently of the MCP endpoint: unrestricted code running as the same OS user can bypass owner-only file permissions as a security boundary. Use OS isolation or a separate service identity where stronger isolation is required.

## Troubleshooting

| Problem | What to do |
| --- | --- |
| Cannot connect to Codex | Start the managed daemon and run `codex-mcp status`. Check stderr and PATH. |
| Custom Codex installation | Use `--codex PATH` for discovery, `--managed-codex PATH` for a matching schema generator, or `--codex-socket PATH` for an existing daemon socket. |
| A tool is missing | Query its name with `codex_help` or run `codex-mcp schema list` (with `--experimental` if enabled on the server). |
| A task is waiting | Open the thread in an official client to handle approvals or input requests. |
| A call times out or disconnects | Inspect the thread before retrying if the outcome is unknown. Set the deadline with `--rpc-timeout SECONDS`. |

The bridge checks compatibility with the running daemon and refreshes its tool catalog when the schema generator changes. A request with an unknown outcome is not automatically replayed.

Run `codex-mcp --help` or `codex-mcp serve http --help` for the full command-line options.

## Development

```sh
cabal build all
cabal test all
cabal run codex-mcp -- schema list
```

To inspect an exported schema bundle without a running daemon:

```sh
cabal run codex-mcp -- schema list --schema-dir ./schemas
```

The bridge is written in Haskell. It generates the MCP tool catalog from Codex's RPC schema, checks requests against that schema and its built-in control policy, and forwards admitted requests to the managed daemon.

Tests cover schema handling, request admission, catalog diagnostics, RPC concurrency, and turn observation across response races and connection changes. See the [compatibility fixtures](test/fixtures/codex-0.175.0/README.md) for the tested upstream schema version.

When contributing support for a new Codex control, consider its upstream semantics and permission implications as well as its schema compatibility.

## License

[Apache License 2.0](LICENSE). Upstream Codex schema fixtures retain their original [license and attribution](test/fixtures/codex-0.175.0/README.md).
