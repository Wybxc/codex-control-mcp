# Codex Control MCP

A lightweight MCP bridge to an existing Codex Managed Daemon. Delegate work to Codex from ChatGPT or another MCP client, continue the same conversations in official Codex clients, retrieve results, and subscribe to events when tasks finish or need attention.

The bridge exposes compatible Codex App Server controls, not a second task runner. Codex remains responsible for execution, models, project settings, sandboxing, approvals, and conversation history.

- [For users](#for-users) — install, connect, and receive notifications.
- [For contributors](#for-contributors) — design, architecture, and testing.
- [For agents](#for-agents) — discover capabilities and reliably delegate, observe, and continue work.

## For users

### Install and start Codex

Requires macOS or Linux and a signed-in Codex CLI with Managed Daemon support (tested with Codex 0.177.3). See the [latest release](https://github.com/Wybxc/codex-control-mcp/releases/latest).

~~~sh
brew install wybxc/tap/codex-mcp
~~~

To upgrade: `brew update && brew upgrade codex-mcp`. Make sure both `codex` and `codex-mcp` are on your PATH.

<details>
<summary>Install from source</summary>

Requires GHC 9.6 or later, Cabal, and Git.

~~~sh
git clone https://github.com/Wybxc/codex-control-mcp.git
cd codex-control-mcp
cabal install exe:codex-mcp
~~~

</details>

On the Codex host, sign in with `codex login` if necessary. Choose **one** of the following ways to start the daemon:

- **Managed Daemon** — sufficient for local sessions and MCP access. Run `codex app-server daemon start`. To open an interactive session on the same daemon, run `codex --remote unix://` from your project directory.
- **Codex Remote Control** — if you also want direct access from a compatible ChatGPT client, run `codex remote-control start` and `codex remote-control pair`, then follow the [remote connections guide](https://developers.openai.com/codex/remote-connections). Do not use `--no-daemon`. Remote Control uses the managed daemon but does not itself provide MCP access.

Check the connection:

~~~sh
codex-mcp status
~~~

### Connect an MCP client

#### Local stdio

Add the bridge to your client's MCP configuration:

~~~json
{
  "mcpServers": {
    "codex-local": {
      "command": "codex-mcp",
      "args": ["serve", "stdio"]
    }
  }
}
~~~

The client starts the bridge automatically. Use absolute executable paths if needed. Try asking:

> Start a new Codex conversation, calculate 37 × 19 without using tools, and tell me the result.

You can also ask the client to find an existing conversation, check a running task, or continue work in a particular project.

#### OpenAI Secure MCP Tunnel

Recommended for ChatGPT access without exposing a public HTTP endpoint. This is independent of Codex Remote Control.

Follow the [Secure MCP Tunnel guide](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels) to install the tunnel client, create a private tunnel in your ChatGPT workspace, and obtain a runtime API key with Tunnels Read and Use permissions.

On the Codex host, run:

~~~sh
tunnel-client run \
  --control-plane.tunnel-id=tunnel_YOUR_ID \
  --control-plane.api-key=file:/private/runtime/openai-tunnel.key \
  --mcp.command='/usr/bin/env -i PATH=/usr/bin:/bin HOME=/home/codex /absolute/path/codex-mcp serve stdio --codex /absolute/path/codex'
~~~

Replace the paths and HOME with your actual values. Include `CODEX_HOME` if using a non-default Codex home. Keep the API key in an owner-only file outside task workspaces.

In ChatGPT, add a custom MCP server using the Tunnel connection method and select the tunnel. Verify it by asking ChatGPT to list your Codex conversations.

#### Authenticated remote HTTP

<details>
<summary>Cloudflare Tunnel and Access</summary>

Run the bridge on a private Unix socket:

~~~sh
mkdir -m 700 "$HOME/.codex-mcp"
codex-mcp serve http --socket "$HOME/.codex-mcp/mcp.sock"
~~~

Configure [Cloudflare Access Managed OAuth](https://developers.cloudflare.com/cloudflare-one/access-controls/ai-controls/secure-mcp-servers/) and require Access JWT verification at the tunnel. Example `cloudflared` ingress:

~~~yaml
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
~~~

Replace the hostname, socket path, and Access settings. Connect an authorized client to `https://mcp.example.com/mcp` and verify that unauthorized requests are rejected.

</details>

<details>
<summary>Other authenticated gateways</summary>

Use loopback HTTP with a bearer token:

~~~sh
mkdir -m 700 "$HOME/.codex-mcp"
(umask 077; openssl rand -hex 32 > "$HOME/.codex-mcp/bridge.token")
codex-mcp serve http --port 8765 --token-file "$HOME/.codex-mcp/bridge.token"
~~~

The backend is `http://127.0.0.1:8765/mcp`. The gateway must authenticate callers before attaching the backend token, preserve streaming responses, and preserve the upstream loopback Host header.

</details>

### Events and notifications

MCP Events lets a compatible client wake an agent when Codex finishes a turn, needs attention, or reports other supported activity. In ChatGPT, a Work chat with cloud execution or a Dot can subscribe to a bridge that exposes Events.

Events are opt-in and intended for a **private bridge serving one trusted account**. The host needs outbound HTTPS and an executable `/usr/bin/curl`. Create a dedicated, persistent, owner-only state directory:

~~~sh
mkdir -m 700 "$HOME/.codex-mcp-events"
~~~

Add `--private-events-state /absolute/path/to/.codex-mcp-events` to the actual `serve stdio` or `serve http` command. Use one bridge per state directory, since it stores subscriptions and webhook signing keys.

#### Choose a callback policy

| Policy | Destinations | Network behavior |
| --- | --- | --- |
| **Strict Public** (default) | Callbacks that satisfy the HTTPS URL and public-address policy | Resolve before verification and delivery, reject any non-public address in the answer, and pin the approved addresses. |
| **Private Authorized** (opt-in) | Only exact HTTPS origins explicitly granted by the local operator | Use ordinary HTTPS through the host's DNS and routing, without Bridge IP classification or pinning. No fallback to other origins. |

For example, a Secure MCP Tunnel with Events in **Strict Public** mode uses:

~~~sh
tunnel-client run \
  --control-plane.tunnel-id=tunnel_YOUR_ID \
  --control-plane.api-key=file:/private/runtime/openai-tunnel.key \
  --mcp.command='/usr/bin/env -i PATH=/usr/bin:/bin HOME=/home/codex /absolute/path/codex-mcp serve stdio --codex /absolute/path/codex --private-events-state /absolute/private/events'
~~~

Private Authorized is useful when a trusted private integration uses a network with synthetic DNS answers (such as Fake-IP) or transparent routing that does not preserve a pinned public address. To select this policy, append an explicit grant inside the same bridge command; for example, with a fresh private state directory:

~~~sh
codex-mcp serve stdio --private-events-state /absolute/private/events-v2 \
  --private-webhook-origin https://hooks.example.test
~~~

Replace the example origin with one you have verified and chosen to trust. Repeat the flag for additional exact origins if needed. HTTPS DNS names on port 443 only; no wildcard, userinfo, path, query, or fragment. A grant covers all paths and queries on that origin, but not its subdomains. Unlisted origins, including public ones, are denied.

**Security trade-off:** Private Authorized deliberately differs from [OpenAI's public-address validation and pinning guidance](https://developers.openai.com/plugins/build/mcp-events#verify-the-callback). The operator trusts the selected network, DNS, and TLS roots. Connections may reach private addresses before TLS verification. Both modes retain TLS hostname verification, signed challenges and events, owner checks, and rejection of redirects. Neither changes the host network or inherits curl proxy environment variables. No ChatGPT callback origin is built in.

**Tested configuration:** On December 13, 2026, a private deployment of Bridge 0.3.1.1 with Codex 0.177.3 completed a real ChatGPT subscription, verified the HTTPS challenge, delivered a turn-completion event that woke a Dot, and successfully removed the test subscription. The operator explicitly authorized `https://connectors.api.openai.com:443` after observing it with the one-shot origin check. This is evidence for that deployment, not an official callback allowlist, independent proof of platform identity, or a guarantee of future callback origins.

Use the [one-shot origin check](docs/events-trust-boundary.md#one-shot-origin-check) (available since 0.3.1.1) when the intended callback origin is unknown. It records only the first eligible thread-filtered completion subscription's normalized origin and rejects that request before DNS, challenge or persistence. It does not grant access or intercept later retries. No separate diagnostic bridge or service is required.

Read [the callback trust boundary](docs/events-trust-boundary.md#granting-and-revoking-an-origin) before switching modes or changing grants. Use a fresh owner-only state directory when switching modes; do not reinterpret a populated Strict Public v1 store as a Private Authorized v2 store. Removing grants on restart deletes the affected subscriptions and keys. To disable Events, omit both Events flags and keep the old state protected. Change the actual bridge startup command and restart the bridge; a running tunnel client may cache the command, so a configuration change can require reloading or restarting the tunnel. Do not restart the Codex daemon just to change the bridge.

#### Subscribe and verify

Rescan the MCP server in your ChatGPT plugin. Check that Events are listed and ask the client to subscribe, for example:

> Tell me when a Codex conversation finishes or needs attention. Include the conversation and outcome, and read the relevant history only when needed. Leave approvals and task creation to me.

Start with a single thread to verify that subscriptions and notifications work before monitoring more broadly. Use `codex_help` to inspect the active policy, available events, paused subscriptions and redacted failure counters. The [agent workflow](#event-driven-workflows) describes event filters and delivery limitations. Ask the client to stop monitoring to unsubscribe; see the [MCP Events guide](https://developers.openai.com/plugins/build/mcp-events) for client setup.

### Security and troubleshooting

Only grant access to clients you trust to direct Codex. Never expose unauthenticated MCP. Protect daemon sockets, credentials, and Events state; use OS-level isolation where tasks must not access host-user resources. MCP does not replace Codex's sandbox or approval policies.

| Problem | What to do |
| --- | --- |
| Cannot connect | Check the daemon and `codex-mcp status`; for remote access also check the tunnel or authenticated gateway. |
| Wrong Codex executable | Use `--codex PATH`; see `codex-mcp --help` for command options. |
| Missing tool or event | Rescan and call `codex_help`; availability depends on the running Codex schema and backend. |
| Callback verification fails | Read the redacted failure category in `codex_help`. Check HTTPS, DNS/address policy, origin grants, TLS trust and the challenge. Fake-IP or transparent retargeting can conflict with Strict Public. Do not disable TLS or authorize an unknown origin to work around the error. |
| Missing or duplicate notification | Check the subscription filters, expiration, paused status and delivery counters; consult native Codex history for the outcome. |
| Approval or interactive input | Open the conversation in an official Codex client. |
| Wait timed out or submission outcome unknown | The task may still be running. Inspect its thread or continue waiting rather than submitting the same work again. |

Use `codex-mcp serve stdio --help` or `codex-mcp serve http --help` for transport options. Upgrade the running bridge as well as its installed binary. An installed new version is not necessarily the version serving an existing connection; check `codex_help`.

## For contributors

### Design and scope

The bridge is written in Haskell. It deliberately preserves native Codex semantics and avoids maintaining a separate conversation store, task scheduler, execution policy or approval system. The same Codex daemon is used by MCP and official clients.

- **Schema-driven, policy-constrained tools.** Compile the connected Codex version's generated schemas into a tool registry, intersected with an explicit control policy. Validate arguments before forwarding. Do not expose arbitrary RPC or widen Codex execution permissions. Unsupported controls should degrade individually, not disable unrelated capabilities.
- **Native execution and observation.** A turn runs independently of a client's wait. Track execution facts separately from live observation and answer availability; recover stored history where possible. Avoid manufacturing missing answers or treating transport loss as execution failure.
- **Small, best-effort Events.** Compile projections from native notification schemas, reduce status and attention signals, and reconcile recent history where necessary. Keep delivery bounded, isolate slow subscribers, and expose redacted diagnostics. Notifications are not a durable task log.
- **Explicit trust boundaries.** An authorized callback value is required by the verification and delivery interface. Strict Public is the default; Private Authorized is a distinct local grant policy, not a general bypass. Keep owner checks, persistence protections and signing intact.

### Repository map

| Code | Responsibility |
| --- | --- |
| [app/Main.hs](app/Main.hs), [src/Bridge.hs](src/Bridge.hs), [src/Daemon.hs](src/Daemon.hs) | CLI, daemon discovery, lifecycle, and runtime schema acquisition |
| [src/Schema.hs](src/Schema.hs), [src/SchemaDocument.hs](src/SchemaDocument.hs), [src/ToolPolicy.hs](src/ToolPolicy.hs) | Schema compilation, closed argument validation, and control exposure policy |
| [src/Rpc.hs](src/Rpc.hs), [src/Mcp.hs](src/Mcp.hs), [src/MCP/Runtime.hs](src/MCP/Runtime.hs) | Native RPC, MCP dispatch, transports, and capability changes |
| [src/TurnControl.hs](src/TurnControl.hs), [src/TurnObserver.hs](src/TurnObserver.hs) | Submission, waiting, bounded observation, and recovery |
| [src/CodexEvents.hs](src/CodexEvents.hs), [src/CodexReconcile.hs](src/CodexReconcile.hs), [src/MCP/Events.hs](src/MCP/Events.hs) | Event compatibility, projections, reconciliation, subscriptions, and bounded delivery |
| [src/MCP/Callback.hs](src/MCP/Callback.hs), [src/MCP/Egress.hs](src/MCP/Egress.hs), [src/MCP/Webhook.hs](src/MCP/Webhook.hs), [src/MCP/EventStore.hs](src/MCP/EventStore.hs) | Callback authorization, HTTPS transport, signing, persistent state, and the one-shot diagnostic |
| [src/Documentation.hs](src/Documentation.hs) | Runtime instructions and `codex_help` |

When adding a control, start with the [Codex App Server protocol](https://learn.chatgpt.com/docs/app-server.md) and the generated schemas. Update the explicit policy and the tool's semantic guidance together. Preserve native validation and failure semantics rather than introducing an unrestricted forwarding method. When adding an event, update schema-driven projections, supported selectors, reduction and tests; never forward an entire native payload merely because its schema permits it.

### Build and test

~~~sh
cabal build all
cabal test all
cabal run codex-mcp -- schema list
~~~

The last command inspects the live Codex schema and reports executable, excluded, missing and unsupported methods. A saved bundle can be inspected without a daemon:

~~~sh
cabal run codex-mcp -- schema list --schema-dir test/fixtures/codex-0.175.0/stable
~~~

The test suite includes generated-schema fixtures, simulated Codex RPC, turn observation and recovery, Event projection and queue behavior, callback authorization, state recovery and revocation, and HTTP/stdio boundaries. See [test/Main.hs](test/Main.hs) and [test/EventsTests.hs](test/EventsTests.hs).

Run the optional isolated HTTPS integration test with Python 3, OpenSSL, system curl and dual-stack loopback available:

~~~sh
CODEX_MCP_TEST_WEBHOOK_LOOPBACK=1 cabal test --test-show-details=direct
~~~

Use isolated state and synthetic callbacks for automated tests. A local fixture is not proof of a real platform delivery; see the [trust-boundary and acceptance notes](docs/events-trust-boundary.md#implementation-and-acceptance). Homebrew packaging is maintained in [Wybxc/homebrew-tap](https://github.com/Wybxc/homebrew-tap).

## For agents

### Discover the live interface

Treat this section as a workflow guide, not a frozen tool specification. The current MCP tool list and input schemas define the available calls and accepted arguments. Use `codex_help` to check the Bridge and Codex versions, connection status, supported Events and the availability of one or more controls. For example:

~~~json
{"tools":["codex_turn_start","codex_thread_goal_set","thread/items/list"]}
~~~

An exposed control is declared by the backend's schema and supported by the Bridge's policy; the actual backend can still reject it. A missing control, an incompatible schema, and a native method-not-found response are different cases. Use the linked [App Server documentation](https://learn.chatgpt.com/docs/app-server.md) for native semantics. Do not invent tool arguments or assume that every control is available on every Codex version.

### Delegate and continue work

| Intent | Typical tools |
| --- | --- |
| Find conversations or projects | `codex_thread_list`, `codex_thread_loaded_list`, `codex_thread_read`; project controls if available |
| Create or resume a conversation | `codex_thread_start`, `codex_thread_resume` |
| Submit or continue a task | `codex_turn_start` |
| Follow a running turn | `codex_turn_wait` |
| Add instructions to the active turn | `codex_turn_steer` with its `expectedTurnId` |
| Request interruption | `codex_turn_interrupt` with its active turn ID |
| Retrieve stored work | `codex_thread_turns_list`, `codex_thread_items_list`, `codex_thread_items_read` where supported |
| Manage a persistent objective | `codex_thread_goal_get`, `codex_thread_goal_set`, `codex_thread_goal_clear` where supported |
| Discover models | `codex_model_list` where supported |

Find and reuse the appropriate thread when the user wants to continue work. Use project association if the live schema supports it; otherwise use a conversation in the correct project, or ask the user to open one in Codex. The Bridge does not allow arbitrary overrides of trust, sandbox, working-directory or approval settings.

Submit enough context for Codex to work independently: the user's actual objective, relevant earlier decisions, constraints, paths or references, and acceptance criteria. Avoid over-compressing information that may affect the result. For example, a short task can be submitted with:

~~~json
{
  "input": [{"type":"text","text":"Calculate 37 × 19. Do not call tools."}],
  "waitMs": 10000
}
~~~

Omit `threadId` only when the tool's schema supports automatic creation of a normal thread. Otherwise provide an existing thread ID. Save both returned IDs. Choose model and effort only from available values or the user's explicit choice. If submission is indeterminate, inspect the existing conversation before retrying to avoid duplicate work.

Goals and turns are different. A Goal records a persistent objective and its status, while a turn executes an individual request. Use the Goal controls for sustained work where supported, and `codex_turn_start` to submit the work. Inspect both Goal and turn state when reporting progress. A completed turn need not mean the overall Goal is complete; clearing a Goal does not interrupt an active turn.

### Observe and retrieve results

Use `codex_turn_wait` with the original IDs. The maximum observation budget is 15 seconds per call; a wait timeout never interrupts the turn.

~~~json
{
  "threadId": "<thread-id>",
  "turnId": "<turn-id>",
  "timeoutMs": 10000
}
~~~

Interpret the result carefully:

- `status` and `terminal` describe the known execution state; `observation` describes live observation. Connection loss does not prove task failure.
- `answerAvailability` describes whether the matching final answer is available. Read `finalMessage` when observed. A completed turn may still be `notYetObserved`; use another bounded wait or inspect stored history. `noAnswer` is not inferred from a timeout.
- `pendingRequests` and attention flags are hints for human action, not permissions to respond on the user's behalf. Direct the user to the official Codex client that owns the request.
- Use a positive `timeoutMs` to recover recent native history after loss of observation; zero returns a cached snapshot. Page older history using `nextCursor` and the exact corresponding thread/turn/items tool. Ephemeral answers depend on the original live observation and bounded cache.
- Interrupting a turn does not undo effects. Verify the terminal status after requesting interruption.

For long-running tasks prefer Events when the client supports them, or use appropriately paced waits. Do not continuously call short waits merely to simulate progress. Report verified outcomes and meaningful blockers; distinguish a request for approval, an unknown state, and a confirmed failure.

### Event-driven workflows

Subscribe through the client's MCP Events mechanism, not by fabricating a tool name or supplying a guessed webhook. In the normal ChatGPT integration, the platform supplies the callback URL and signing secret. The available event types and filters are determined by the live event catalog.

| Event | Filters and meaning |
| --- | --- |
| `codex.turn.finished` | `threadId`, `statuses` (`completed`, `failed`, `interrupted`); useful for waking on task outcomes |
| `codex.turn.needs_attention` | `threadId`, `kinds` (`approval`, `user_input`); prompt the user to handle native requests |
| `codex.turn.started` | `threadId`; turn began |
| `codex.turn.progress` | `threadId`, `kinds` (`plan_updated`, `item_completed`), compatible `itemTypes`; plan updates report step counts |
| `codex.native.item.started` | `threadId`, compatible `itemTypes` from the current catalog |

Prefer a narrow subscription (a specific thread and relevant events), particularly when the responding agent also launches Codex work. Omitting `threadId` matches every observable conversation on the connected daemon; avoid self-triggering loops. Subscribe only with user authorization, and stop or unsubscribe when monitoring is no longer needed.

Events are **best-effort wake-up signals, not the source of truth**. The Bridge observes native signals and makes bounded reconciliation checks for recent activity in other conversations on the same daemon. Missed or duplicate notifications are possible. Specifically:

- The in-memory queue holds 256 entries and drops the oldest on overflow. Four deliveries can run concurrently, with one in flight per subscription; a busy subscriber retains only its latest matching event.
- Progress and native item starts are rate-limited to one per subscription per 10 seconds. Temporary failures get at most three total attempts with the same event ID. Events older than 45 seconds from observation are skipped; queued work is discarded on a connection change.
- Subscriptions are persisted, renewed for up to 24 hours per renewal, and restored across restarts. A subscription whose selectors become unavailable after a Codex update is paused until they are supported again. Reconciliation is bounded (including up to 128 loaded conversations at connection time), so short or unrecorded tasks and activity during disconnects may be missed.

Deduplicate by event ID. After being notified, read the relevant thread or turn to confirm its current state and retrieve results; do not equate an event with a complete answer or a complete Goal. For important tasks, reconcile missing notifications against native history. Use `codex_help` to investigate unavailable events, paused subscriptions, dropped work and callback failures. Do not automatically change operator grants, security policies, or network configuration to make a subscription succeed.

## License

[Apache License 2.0](LICENSE). Upstream schema fixtures retain their original [license and attribution](test/fixtures/codex-0.175.0/README.md).
