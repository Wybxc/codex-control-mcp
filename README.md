# Codex Control MCP

Delegate tasks to Codex from an MCP client, retrieve results, and continue existing Codex conversations. The MCP bridge and official Codex clients share the same conversations.

## Getting started

### 1. Install

Requires macOS or Linux and a signed-in Codex CLI with Managed Daemon support (tested with Codex 0.177.1).

```sh
brew install wybxc/tap/codex-mcp
```

To upgrade, run `brew update && brew upgrade codex-mcp`.

<details>
<summary>Install from source</summary>

Requires GHC 9.6 or later, Cabal, and Git. Events also need `/usr/bin/curl` for HTTPS callbacks.

```sh
git clone https://github.com/Wybxc/codex-control-mcp.git
cd codex-control-mcp
cabal install exe:codex-mcp
```

</details>

Make sure both `codex` and `codex-mcp` are on your PATH.

### 2. Start Codex

On the machine where Codex will run, sign in with `codex login` if necessary.

**Choose one of the following two options. You do not need both.**

#### Option A: Managed Daemon

If you only need MCP access or local Codex sessions, start the daemon:

```sh
codex app-server daemon start
```

To open an interactive Codex session on the same daemon (optional):

```sh
cd /path/to/project
codex --remote unix://
```

#### Option B: Codex Remote Control

If you also want to access Codex directly from a compatible ChatGPT client, start Remote Control and pair the machine:

```sh
codex remote-control start
codex remote-control pair
```

Follow the [official remote connections guide](https://developers.openai.com/codex/remote-connections) to finish pairing. Do not use `--no-daemon`.

Remote Control starts or uses the managed daemon, but does not itself provide MCP access.

#### Check the connection

After either option, run:

```sh
codex-mcp status
```

### 3. Connect an MCP client

For a local client supporting stdio, add this server configuration:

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

The client starts the bridge automatically. Use absolute executable paths if needed.

For ChatGPT or other remote clients, follow [Remote MCP access](#remote-mcp-access) instead. The bridge must run on the Codex host.

### 4. Try it

Ask your MCP client:

> Start a new Codex conversation, calculate 37 × 19 without using tools, and tell me the result.

You can also ask it to find existing Codex conversations, check a running task, or continue work in a particular project.

## Using Codex through MCP

The client discovers the available tools automatically. The main controls are:

| Tool | Purpose |
| --- | --- |
| `codex_turn_start` | Submit a task and optionally wait for its answer |
| `codex_turn_wait` | Wait for a result or a request for human attention |
| `codex_thread_list` / `codex_thread_read` | Find and inspect conversations |
| `codex_thread_start` / `codex_thread_resume` | Create or resume a conversation |
| `codex_turn_steer` / `codex_turn_interrupt` | Send additional instructions or interrupt a task |
| `codex_thread_turns_list` | Read stored conversation history |
| `codex_help` | Check the connection and available controls |

Goal management, renaming and archiving are also supported when available in the connected Codex version.

For a short task, the client can call `codex_turn_start` with a wait budget:

```json
{
  "input": [{"type": "text", "text": "Calculate 37 × 19. Do not call tools."}],
  "waitMs": 10000
}
```

When supported by the tool's input schema, omitting `threadId` creates a new conversation automatically. Otherwise, supply an existing thread ID. Save the returned `threadId` and `turnId` and use `codex_turn_wait` to continue waiting. Each observation window is capped at 15 seconds; a timeout does not stop the task.

A wait reports execution `status` and `terminal` separately from live `observation` and `answerAvailability`. Read `finalMessage` when the answer is `observed`. A completed turn can still have an answer marked `notYetObserved`. Use `codex_turn_wait` again to keep waiting. `noAnswer` requires a full stored terminal turn without a matching answer. A failed or interrupted turn can have no available final answer.

When a connection closes, a wait keeps any execution status already acknowledged during that call. It can search up to 48 recent stored turns on a new connection. Use `codex_thread_turns_list` to page older history. Ephemeral results depend on the live observation and its bounded cache. The bridge reports when observation has been lost or its active capacity is full.

For approvals or interactive input, open the conversation in an official Codex client. The bridge can report visible requests and thread flags as hints. To work in a particular project directory, open that project in Codex and let the MCP client find its conversation.

## Remote MCP access

Choose one of the following connection methods when your MCP client runs outside the Codex host. Codex Remote Control is independent of these methods.

### OpenAI Secure MCP Tunnel

Recommended for connecting ChatGPT to your local Codex without exposing a public HTTP endpoint.

Follow the [Secure MCP Tunnel guide](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels) to install the tunnel client, create a private tunnel associated with your ChatGPT workspace, and obtain a runtime API key with Tunnels Read and Use permissions.

Run the tunnel client on the Codex host:

```sh
tunnel-client run \
  --control-plane.tunnel-id=tunnel_YOUR_ID \
  --control-plane.api-key=file:/private/runtime/openai-tunnel.key \
  --mcp.command='/usr/bin/env -i PATH=/usr/bin:/bin HOME=/home/codex /absolute/path/codex-mcp serve stdio --codex /absolute/path/codex'
```

Replace the paths and HOME with your actual values. Include CODEX_HOME if you use a non-default Codex home. Store the API key in a private file outside task workspaces.

In ChatGPT, add a custom MCP server using the Tunnel connection method and select your tunnel. Verify the connection by asking ChatGPT to list your Codex conversations.

### Cloudflare Tunnel and Access

For an authenticated remote HTTP endpoint, run the bridge on a private Unix socket:

```sh
mkdir -m 700 "$HOME/.codex-mcp"
codex-mcp serve http --socket "$HOME/.codex-mcp/mcp.sock"
```

Configure [Cloudflare Access Managed OAuth](https://developers.cloudflare.com/cloudflare-one/access-controls/ai-controls/secure-mcp-servers/) and require Access JWT verification at the tunnel.

Example `cloudflared` ingress configuration:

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

Replace the hostname, absolute socket path and Access settings. Connect the authorized MCP client to `https://mcp.example.com/mcp` and verify unauthorized requests are rejected.

### Other authenticated gateways

For gateways requiring a TCP backend, use loopback HTTP with a bearer token:

```sh
mkdir -m 700 "$HOME/.codex-mcp"
(umask 077; openssl rand -hex 32 > "$HOME/.codex-mcp/bridge.token")
codex-mcp serve http --port 8765 --token-file "$HOME/.codex-mcp/bridge.token"
```

The endpoint is `http://127.0.0.1:8765/mcp`. The gateway must authenticate callers before attaching the backend bearer token and preserve streaming responses and the upstream loopback Host header.

## Watch Codex with ChatGPT

Enable Events only on a private bridge dedicated to one trusted account. Create a persistent directory that only the bridge user can access:

```sh
mkdir -m 700 "$HOME/.codex-mcp-events"
```

Add `--private-events-state /absolute/path/to/.codex-mcp-events` to your bridge's `serve stdio` or `serve http` arguments. Run a single bridge per state directory. The directory stores subscriptions and webhook signing keys, so keep it outside directories shared with other users. Use a private Tunnel or an authenticated HTTP gateway. The host needs outbound HTTPS and `/usr/bin/curl` for callback verification and delivery.

The default webhook route uses the system resolver and checks every returned address before curl connects. It requires public IPv4 or IPv6 results, pins the approved addresses, validates the certificate for the URL hostname, and blocks redirects. The same checks run whenever verification or delivery opens a connection. The default uses the host's routing. A transparent TUN that rewrites a checked address or a resolver that returns Fake-IP may make that route unsuitable.

If the Bridge's resolver returns Fake-IP, configure an independently verified egress that resolves and makes its final numeric connection outside that DNS and routing path. Run `codex-mcp webhook-egress --socket /absolute/private/dial.sock` at that boundary. Put the socket in an owner-only directory. The egress checks the entire IPv4 and IPv6 result before dialing, tries approved alternatives only before a tunnel is open, and passes TLS through to the original callback hostname. A remote deployment can forward the private socket over an authenticated SSH connection. The existing Mihomo/AnyTLS listener must first demonstrate the same guarantees before it can serve this role.

Set `--trusted-webhook-egress-socket /absolute/private/dial.sock` alongside `--private-events-state` on the Bridge. For a Secure MCP Tunnel, place both flags in the `--mcp.command` string after `serve stdio`. They work with `env -i`. If you tried the development-only `CODEX_MCP_WEBHOOK_CONNECT_PROXY` setting, replace it with the explicit flag before enabling Events. This mode requires `/usr/bin/curl` with libcurl 7.84 or newer and UnixSockets support. It uses the Unix socket path as an operator trust decision and delegates resolution to it. An unverified proxy cannot establish the destination policy. A missing or invalid socket fails closed, and an unavailable egress never changes the selected route.

`codex_help` reports callback-policy rejections and categorized DNS, connection, TLS, verification, and persistence failures as counters. Startup persistence errors are reported on stderr. Callback URLs, addresses, keys, signatures, and response contents are excluded from these diagnostics. To roll back the egress setting, remove the socket flag and restart on a host where the default route has been verified. To pause delivery, restart without `--private-events-state` and retain the private state directory for recovery. Restoring the same directory resumes eligible subscriptions under the current route. The [design and deployment notes](docs/events-trust-boundary.md) cover the forwarding contract and the isolated-host acceptance step.

Rescan the MCP server in your ChatGPT plugin and check that the Events section appears. In a Work chat on the web, in desktop Work with Cloud selected, or with a dot, ask to subscribe and specify what to do when an event arrives. For example:

> Watch all conversations visible through this Codex bridge for `codex.turn.finished` and `codex.turn.needs_attention`. Tell me which conversation changed. Look up details only when needed, and leave approvals and task creation to me.

| Event | Filters |
| --- | --- |
| `codex.turn.finished` | `threadId` and `statuses` (`completed`, `failed`, `interrupted`) |
| `codex.turn.needs_attention` | `threadId` and `kinds` (`approval`, `user_input`) |
| `codex.turn.started` | `threadId` |
| `codex.turn.progress` | `threadId`, `kinds` (`plan_updated`, `item_completed`), and `itemTypes` for item events |
| `codex.native.item.started` | `threadId` and `itemTypes` from the event catalog |

Leaving out `threadId` matches every conversation the bridge can observe on its connected daemon. For quieter progress, subscribe to `plan_updated` for one thread. A plan event reports counts of plan steps. Progress and native item starts are limited to one event per subscription every 10 seconds. Use the thread and turn IDs with the regular read tools for details. If the responding agent also starts Codex tasks, restrict the subscription to the threads it should watch to avoid triggering itself.

The bridge receives item and plan updates for conversations attached to its Codex connection. For other conversations on the same daemon, it uses global thread status and bounded checks of recent turns to look for starts, finishes, and waiting states. It checks up to 128 loaded conversations when connecting and may miss brief tasks, tasks without recoverable history, or activity during a disconnect. A completion recovered from history needs a recent Codex completion timestamp within the subscription window. An attention event means Codex reported a request or a waiting state. Open the conversation in the client that owns the request to act on it.

The event catalog shows the progress kinds and item types available on the connected Codex version. If a Codex update makes an existing subscription's selection unavailable, the bridge pauses it until that selection returns. To change the selection, stop the old subscription and subscribe with filters from the current catalog. `codex_help` reports available and observed events, paused subscriptions, and delivery and reconciliation counters.

ChatGPT renews subscriptions before expiration. The bridge grants up to 24 hours per renewal and restores subscriptions after a restart. Events wait in a 256-entry memory queue that drops the oldest entry when full. Four deliveries can run at once, with one in flight per subscription. A busy subscription keeps only its latest matching event and returns it to the worker pool when the current delivery finishes. A temporary webhook failure gets up to three attempts with the same event ID. The bridge skips attempts 45 seconds after observing the event and discards queued events when the Codex connection changes. Bursts, bridge restarts, disconnects, Codex routing gaps, or exhausted retries can cause missed notifications, including completion and attention notifications. A retry can produce a duplicate. Use Codex state and history to confirm outcomes, subject to the ephemeral history limits above.

Ask ChatGPT to stop monitoring to remove a subscription. To revoke all subscriptions immediately, stop the bridge and remove its private event state.

See the [ChatGPT MCP Events guide](https://developers.openai.com/plugins/build/mcp-events) for plugin setup and verification.

## Security

Grant MCP access only to clients you trust to direct Codex tasks. Codex retains its own sandbox and approval policies; the bridge does not grant additional execution permissions or approve requests on your behalf.

Never expose an unauthenticated MCP endpoint. Protect credentials and daemon sockets, and use OS-level isolation if tasks must not have access to the host user's resources.

## Troubleshooting

| Problem | What to do |
| --- | --- |
| Cannot connect | Check that the daemon is running and run `codex-mcp status`. |
| Codex is installed in a custom location | Use `--codex PATH`; see `codex-mcp --help` for other connection options. |
| A tool is missing or unsupported | Ask the client to call `codex_help` with the tool name. |
| A task needs approval or input | Open its conversation in an official Codex client. |
| Waiting timed out | Continue with `codex_turn_wait`; the task may still be running. |
| Submission outcome is unknown | Inspect the conversation before submitting again. |
| The bridge disconnected | Inspect stored conversation history. Temporary (ephemeral) conversations depend on the original bridge connection for result retrieval. |

Use `codex-mcp --help` or `codex-mcp serve http --help` for command options. Add `--experimental` to the server command to expose supported experimental controls.

## Development

```sh
cabal build all
cabal test all
cabal run codex-mcp -- schema list
```

See the [Codex App Server protocol](https://learn.chatgpt.com/docs/app-server.md) when contributing controls.

## License

[Apache License 2.0](LICENSE). Upstream schema fixtures retain their original [license and attribution](test/fixtures/codex-0.175.0/README.md).
