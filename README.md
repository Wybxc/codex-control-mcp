# Codex Control MCP

An MCP bridge for Codex. Delegate tasks to Codex from ChatGPT or other MCP clients, continue existing conversations, retrieve results, and receive notifications when tasks finish or need your attention.

Codex Control MCP connects to the Codex Managed Daemon, allowing MCP clients and official Codex clients to work with the same conversations.

## Getting started

### Installation

Requires macOS or Linux and a signed-in Codex CLI with Managed Daemon support.

```sh
brew install wybxc/tap/codex-mcp
```

To upgrade:

```sh
brew update && brew upgrade codex-mcp
```

You can also build from source with GHC 9.6 or later and Cabal:

```sh
git clone https://github.com/Wybxc/codex-control-mcp.git
cd codex-control-mcp
cabal install exe:codex-mcp
```

### Start Codex

Sign in with `codex login` if necessary, then start the managed daemon:

```sh
codex app-server daemon start
```

Alternatively, if you also want to access Codex directly from ChatGPT, set up Codex Remote Control:

```sh
codex remote-control start
codex remote-control pair
```

Both approaches provide the managed daemon used by the bridge. See the [Codex remote connections guide](https://developers.openai.com/codex/remote-connections) for pairing instructions.

To open an interactive session on the same daemon, run `codex --remote unix://` from your project directory.

Check the connection:

```sh
codex-mcp status
```

### Connect a local MCP client

Add the following server to your client's MCP configuration:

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

The client starts the bridge automatically. Use absolute executable paths if necessary.

Try asking your agent:

> Find my existing Codex conversations and tell me which tasks are still running.

Or start a new task:

> Ask Codex to review the implementation in my project and identify the most important improvements.

## Remote access

### OpenAI Secure MCP Tunnel

Secure MCP Tunnel is the recommended way to connect ChatGPT to Codex running on your own machine.

Follow the [Secure MCP Tunnel guide](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels) to install the tunnel client, create a tunnel, and obtain a runtime API key with Tunnels Read and Use permissions.

On the Codex host, run:

```sh
tunnel-client run \
  --control-plane.tunnel-id=tunnel_YOUR_ID \
  --control-plane.api-key=file:/private/runtime/openai-tunnel.key \
  --mcp.command='/usr/bin/env -i PATH=/usr/bin:/bin HOME=/home/codex /absolute/path/codex-mcp serve stdio --codex /absolute/path/codex'
```

Replace the paths and HOME with your own values. Include `CODEX_HOME` if you use a custom Codex home.

Add the server in ChatGPT using the Tunnel connection method and select your tunnel.

### HTTP

The bridge also supports Streamable HTTP. For a local gateway such as Cloudflare Tunnel, use a private Unix socket:

```sh
mkdir -m 700 "$HOME/.codex-mcp"
codex-mcp serve http --socket "$HOME/.codex-mcp/mcp.sock"
```

Example Cloudflare Tunnel configuration with [Cloudflare Access Managed OAuth](https://developers.cloudflare.com/cloudflare-one/access-controls/ai-controls/secure-mcp-servers/):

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

For gateways requiring a TCP backend, use loopback HTTP with bearer authentication:

```sh
mkdir -m 700 "$HOME/.codex-mcp"
(umask 077; openssl rand -hex 32 > "$HOME/.codex-mcp/bridge.token")

codex-mcp serve http \
  --port 8765 \
  --token-file "$HOME/.codex-mcp/bridge.token"
```

The backend endpoint is `http://127.0.0.1:8765/mcp`. Configure the gateway to authenticate clients, attach the backend token, preserve streaming responses, and retain the loopback Host header.

Grant MCP access only to trusted clients. Codex retains its configured sandbox and approval policies.

## Working with Codex

The bridge discovers the capabilities of the connected Codex version and generates MCP tools from its App Server schemas.

Start with `codex_help` to discover the connection status, available controls, and relevant upstream documentation. It also accepts a list of tool or RPC names:

```json
{
  "tools": ["codex_turn_start", "codex_thread_goal_set"]
}
```

Use the published MCP input schemas for exact arguments. See the [Codex App Server protocol](https://learn.chatgpt.com/docs/app-server.md) for native semantics.

### Threads, turns, and goals

A **thread** is a Codex conversation. A **turn** executes an individual request within that conversation. A **goal** represents a persistent objective for sustained work.

| Operation | Tools |
| --- | --- |
| Find conversations | `codex_thread_list`, `codex_thread_loaded_list`, `codex_thread_read` |
| Create or resume a conversation | `codex_thread_start`, `codex_thread_resume` |
| Submit work | `codex_turn_start` |
| Follow a running task | `codex_turn_wait` |
| Add instructions | `codex_turn_steer` |
| Interrupt a task | `codex_turn_interrupt` |
| Read conversation history | `codex_thread_turns_list`, `codex_thread_items_list`, `codex_thread_items_read` |
| Manage persistent goals | `codex_thread_goal_get`, `codex_thread_goal_set`, `codex_thread_goal_clear` |
| Discover available models | `codex_model_list` |

Additional controls are available depending on the connected Codex version.

When delegating work, give Codex the relevant context, previous decisions, constraints, and acceptance criteria. Reuse an existing thread when continuing an ongoing project.

A short task can be submitted with `codex_turn_start`:

```json
{
  "input": [
    {
      "type": "text",
      "text": "Calculate 37 × 19 without using tools."
    }
  ],
  "waitMs": 10000
}
```

Supply a `threadId` to continue an existing conversation, or omit it when automatic thread creation is supported.

For sustained work, use the Goal controls to establish an objective and submit the work with `codex_turn_start`. Track the Goal alongside individual turns.

### Following tasks and retrieving results

Keep the `threadId` and `turnId` returned by Codex, then use `codex_turn_wait`:

```json
{
  "threadId": "<thread-id>",
  "turnId": "<turn-id>",
  "timeoutMs": 10000
}
```

Each wait can observe a turn for up to 15 seconds. The task continues running after the wait returns.

The response distinguishes the execution state (`status`, `terminal`), live observation (`observation`), and answer availability (`answerAvailability`). Retrieve `finalMessage` when it becomes available.

For longer tasks, use Events to receive notifications or wait at appropriate intervals. Use `codex_turn_steer` with the active turn ID to provide additional instructions, and `codex_turn_interrupt` to stop a running turn.

Stored conversation history can be retrieved through the paginated thread and item tools. After a disconnection, a positive wait budget allows the bridge to recover recent stored turn history. Ephemeral conversations depend on live observation.

For approvals and interactive input, direct the user to the conversation in an official Codex client.

## Events

MCP Events allows agents to react to Codex activity without continuously polling running tasks. ChatGPT can use Events in Work chats with cloud execution and in Dots.

For example:

> Notify me when Codex finishes a task or needs my attention. Read the relevant conversation to summarize the outcome.

### Enable Events

Events is designed for private, single-account deployments. The host needs outbound HTTPS and `/usr/bin/curl`.

Create a persistent, owner-only state directory:

```sh
mkdir -m 700 "$HOME/.codex-mcp-events"
```

Enable Events on the bridge:

```sh
codex-mcp serve stdio \
  --private-events-state /absolute/path/to/.codex-mcp-events
```

The same option works with HTTP. For Secure MCP Tunnel, add it to the bridge command inside `--mcp.command`.

The state directory stores subscriptions and signing keys. Use a separate directory for each bridge instance.

### Callback policies

The bridge supports two callback policies:

| Policy | Callback destinations |
| --- | --- |
| **Strict Public** (default) | HTTPS callbacks with validated public DNS addresses and pinned connections. |
| **Private Authorized** | Explicitly authorized HTTPS origins, reached through the host's DNS and network routing. |

Private Authorized is useful for private integrations in network environments where public-address pinning is impractical, such as networks using Fake-IP DNS.

For example:

```sh
codex-mcp serve stdio \
  --private-events-state /absolute/private/events \
  --private-webhook-origin https://hooks.example.test
```

Repeat `--private-webhook-origin` to authorize additional origins. Each grant covers an exact HTTPS origin on port 443.

In Private Authorized mode, the operator trusts the host's DNS and network routing instead of using OpenAI's [public-address validation and pinning policy](https://developers.openai.com/plugins/build/mcp-events#verify-the-callback). Both modes retain TLS verification, signed challenges, and signed event delivery.

A deployment using Bridge 0.3.1.1 and Codex 0.177.3 successfully completed ChatGPT subscription and event delivery to a Dot with `https://connectors.api.openai.com:443` as its authorized origin.

The [one-shot origin check](docs/events-trust-boundary.md#one-shot-origin-check) can help identify the callback origin for your own deployment.

See the [callback configuration guide](docs/events-trust-boundary.md#granting-and-revoking-an-origin) for origin authorization, state migration, and revocation. Changing the policy requires restarting the bridge with a compatible state directory; a Tunnel configuration change may also require restarting the tunnel client.

### Subscribe to events

Rescan the MCP server in your ChatGPT plugin and use your client's Events subscription mechanism.

| Event | Filters |
| --- | --- |
| `codex.turn.finished` | `threadId`, `statuses` (`completed`, `failed`, `interrupted`) |
| `codex.turn.needs_attention` | `threadId`, `kinds` (`approval`, `user_input`) |
| `codex.turn.started` | `threadId` |
| `codex.turn.progress` | `threadId`, `kinds` (`plan_updated`, `item_completed`), `itemTypes` |
| `codex.native.item.started` | `threadId`, `itemTypes` |

The live event catalog determines the supported kinds and item types.

Omitting `threadId` monitors all observable conversations on the connected daemon. Use thread-specific subscriptions when an agent also creates Codex tasks, to avoid self-triggering workflows.

Subscriptions are persisted across bridge restarts and can be renewed automatically by the client. Use `codex_help` to inspect event availability, subscription status, and delivery diagnostics.

See the [MCP Events guide](https://developers.openai.com/plugins/build/mcp-events) for further client configuration.

### Event-driven workflows

Events use best-effort delivery. The bridge observes native Codex notifications and reconciles recent thread history to detect activity in other conversations on the same daemon.

Delivery is bounded by an in-memory queue, concurrent workers, and limited retries. Progress notifications are rate-limited. Event bursts and connection interruptions can result in missed or duplicate notifications.

Agents should use Events as wake-up signals and retrieve the relevant thread or turn to confirm its state and obtain the result. Deduplicate notifications by event ID, and reconcile important tasks against native Codex history when necessary.

Stop subscriptions when they are no longer needed.

## Troubleshooting

| Problem | What to do |
| --- | --- |
| Cannot connect | Run `codex-mcp status` and check the managed daemon or remote gateway. |
| Missing tools or events | Check `codex_help` and rescan the MCP server. |
| Waiting timed out | Continue observing the existing turn. |
| Submission outcome is unknown | Inspect the conversation before submitting again. |
| Callback verification failed | Check the failure category reported by `codex_help`, then review the callback policy, DNS, TLS, and origin configuration. |
| Missing notification | Check the subscription filters and delivery diagnostics, and inspect native Codex history. |

Use `codex-mcp --help` for CLI options, including custom Codex executable paths and experimental controls.

## Development

Codex Control MCP is written in Haskell. Its design follows three main ideas:

- **Schema-driven interfaces.** The bridge compiles Codex's generated schemas into validated MCP tool interfaces, guided by an explicit control policy.
- **Native Codex semantics.** Conversation history, task execution, persistent goals, models, and approvals are managed by Codex.
- **Lightweight event delivery.** The bridge projects native notifications into a small event catalog, reconciles thread state, and delivers signed events through bounded queues.

### Architecture

| Modules | Responsibility |
| --- | --- |
| [Bridge](src/Bridge.hs), [Daemon](src/Daemon.hs), [Rpc](src/Rpc.hs) | Daemon discovery, connections, and native RPC |
| [Schema](src/Schema.hs), [SchemaDocument](src/SchemaDocument.hs), [ToolPolicy](src/ToolPolicy.hs) | Schema compilation, validation, and tool exposure |
| [Mcp](src/Mcp.hs), [MCP.Runtime](src/MCP/Runtime.hs) | MCP protocol and dispatch |
| [TurnControl](src/TurnControl.hs), [TurnObserver](src/TurnObserver.hs) | Task submission, observation, and history recovery |
| [CodexEvents](src/CodexEvents.hs), [CodexReconcile](src/CodexReconcile.hs), [MCP.Events](src/MCP/Events.hs) | Event projections, reconciliation, and subscriptions |
| [MCP.Callback](src/MCP/Callback.hs), [MCP.Egress](src/MCP/Egress.hs), [MCP.Webhook](src/MCP/Webhook.hs), [MCP.EventStore](src/MCP/EventStore.hs) | Callback authorization, transport, signing, and persistence |
| [Documentation](src/Documentation.hs) | Agent instructions and runtime help |

New controls are defined in the control policy and compiled against the upstream schemas. New events follow the same schema-driven approach, with explicit projections and filters.

The [Events trust-boundary document](docs/events-trust-boundary.md) describes the callback model in more detail.

### Build and test

```sh
cabal build all
cabal test all
```

Inspect the live Codex schema and tool exposure decisions:

```sh
cabal run codex-mcp -- schema list
```

Or inspect a saved schema bundle without connecting to Codex:

```sh
cabal run codex-mcp -- schema list \
  --schema-dir test/fixtures/codex-0.175.0/stable
```

The test suite covers schema compilation, RPC and MCP semantics, turn observation, Events, callback authorization, and persistence.

Run the optional HTTPS integration tests with Python 3, OpenSSL, system curl, and dual-stack loopback access:

```sh
CODEX_MCP_TEST_WEBHOOK_LOOPBACK=1 cabal test
```

Useful references:

- [Codex App Server protocol](https://learn.chatgpt.com/docs/app-server.md)
- [Codex releases](https://github.com/openai/codex/releases)
- [Homebrew packaging](https://github.com/Wybxc/homebrew-tap)

## License

[Apache License 2.0](LICENSE). Upstream schema fixtures retain their original [license and attribution](test/fixtures/codex-0.175.0/README.md).
