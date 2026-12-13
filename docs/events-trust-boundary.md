# Events callback trust boundary

## Product decision

Events serves one trusted account. Stdio has a fixed owner. HTTP requires a protected local transport or authenticated gateway. In the normal ChatGPT flow the platform supplies the callback URL and signing secret. A prompt injection can influence event selection or handling. A client that controls raw MCP requests can also choose a URL, trigger a challenge and arrange persistent delivery of event identifiers and status. That client may lack the Bridge’s network access under Codex sandbox and approval rules. A principal controlling the Bridge’s OS account can already replace its state and configuration.

A [Secure MCP Tunnel](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels) protects ingress. The owner, `clientInfo`, client-supplied secret, TLS certificate and challenge echo provide no independent binding between a platform and a callback origin. No ChatGPT origin is built in. The deployment-specific observation and acceptance test described below do not independently establish such a binding.

| Startup policy | Allowed destinations | Connection behavior |
| --- | --- | --- |
| **Strict Public** (default) | Any callback meeting the URL rules and public-address policy | Resolve before every dial. Reject lookup failure, empty answers and any unsafe IPv4 or IPv6 candidate. Pin the complete approved set with curl `--resolve`. |
| **Private Authorized** | Only the exact HTTPS origins explicitly granted by the local operator | Use ordinary curl HTTPS through the host’s DNS and routing. No Bridge IP classification or pinning. No fallback for an unlisted origin or a failed request. |

[OpenAI’s Events guide](https://developers.openai.com/plugins/build/mcp-events#verify-the-callback) requires public-address checks and pinned connections for both verification and delivery. Strict Public needs a resolver returning real addresses and a route preserving the selected IP. Private Authorized deliberately departs from that guidance. Even the [extension draft](https://github.com/modelcontextprotocol/ext-events/blob/main/docs/design-sketch-proposal.md#webhook-security) retains delivery-time checks and pinning when allowing configured exceptions to non-public rejection. There is no claim of platform support for this private policy.

## Granting and revoking an origin

Use `--private-events-state DIR` alone for Strict Public. The following example uses reserved test names for a separate private integration. Put these arguments on `serve stdio` or `serve http`. For a Tunnel put them inside the actual `--mcp.command`, including under `env -i`.

```sh
--private-events-state /absolute/private/events \
  --private-webhook-origin https://hooks.example.test \
  --private-webhook-origin https://second.example.test:443
```

* Use ASCII, multi-label DNS names. Scheme and host are case-insensitive. Only HTTPS on port 443 is supported. The port and a single trailing slash are optional in a grant. No userinfo, IP literals, wildcards, trailing dots, encoded hostnames, additional path, query or fragment. Any invalid entry fails startup.
* A grant covers **all paths and queries** at that origin, including ones a raw client chooses. Subdomains require separate grants. Check who controls the entire origin, especially on shared services. Trust its DNS, network and TLS roots. A compromised or synthetic DNS answer can cause a private-network connection attempt before TLS verification can help.
* Flags are local and immutable for the process. Origin names can be visible in process arguments. Keep paths, queries and secrets out of the command line. RPC data, stored URLs and environment variables cannot add grants.
* Curl keeps its empty environment and ignores user configuration. Strict Public also disables explicit curl proxies to preserve the pin. Neither mode changes host routing or TUN policy. A transparent proxy can retarget a connection. An interceptor trusted by the local TLS roots can also read or alter payloads.
* The old `--trusted-webhook-egress-socket` flag and `CODEX_MCP_WEBHOOK_CONNECT_PROXY` cause Events startup to fail. Legacy v1 state cannot identify a former delegated route. Review the network before reusing it in Strict Public.
* Strict Public keeps v1 `events.json`. Private Authorized writes v2 in the same layout with a distinct format marker, even with zero subscriptions. It can start from an empty directory or empty v1 store. A populated v1 store cannot be reinterpreted as private. Strict startup refuses v2. A mismatch leaves the file untouched. Switch modes with a fresh owner-only directory and new subscriptions.
* Stop the old process before changing grants. Restarting with fewer origins atomically removes revoked subscriptions and keys before workers start. Restoring the grant requires resubscription. Owner-authorized unsubscribe remains idempotent and never dials. To pause, omit all Events flags and retain protected state. To revoke the last origin, unsubscribe before stopping or retire the state directory and start fresh. Restoring an old backup can reactivate subscriptions.

## One-shot origin check

First verify the running Bridge includes this change. The original 0.3.1.0 ignores this file. Use a quiet, single-owner Strict Public bridge and coordinate exactly one authorized test. In its existing private Events directory, the operator creates an empty file without overwriting any previous result.

```sh
(umask 077 && set -C && : > callback-origin.once)
```

For 90 seconds from the file's modification time, the first valid owner subscription or renewal for `codex.turn.finished` with a `threadId` consumes the file. The Bridge replaces it with a private JSON string containing only the normalized HTTPS origin and port 443, and returns `-32015` before cache reuse, DNS, challenge or subscription writes. Inspect the file locally. Remove it to cancel or clean up. No command, profile or process change is needed.

Only that one request is intercepted. Other events, unfiltered requests, existing deliveries and subsequent requests (including automatic retries) follow normal policy. An unused expired file has no effect. Do not proceed if the filter or retry behavior is uncertain and every attempt must be prevented from dialing. The sample cannot establish platform identity or authorize a destination.

## Implementation and acceptance

The URL parser retains the original spelling for subscription identity. The same normalized authority drives authorization, TLS and the strict DNS pin. Only an opaque `AuthorizedCallback` can enter verification or the injected `Post`. Authorization precedes the five-minute challenge cache and runs again on each delivery attempt. Both routes sign the exact JSON, check the original TLS name and challenge, reject redirects and limit curl to eight seconds and 4096 response bytes. A cancelled system lookup can finish in one of eight bounded slots without dialing. An uncertain event POST can be retried up to three total attempts with the same ID. Receivers should deduplicate.

Run `cabal build all --offline` and `cabal test --offline`. For isolated HTTPS tests, run `CODEX_MCP_TEST_WEBHOOK_LOOPBACK=1 cabal test --offline --test-show-details=direct` with Python 3, OpenSSL, current system curl and dual-stack loopback access. A test-only port mapping keeps the `.localhost` hostname, Host header and SNI. An ephemeral CA is scoped to test requests.

**Deployment-specific acceptance.** On December 13, 2026 (UTC), a private deployment of Bridge 0.3.1.1 with Codex 0.177.3 completed a real ChatGPT subscription, HTTPS challenge, turn-completion event delivery and Dot wake-up, then removed the test subscription. The operator explicitly authorized `https://connectors.api.openai.com:443` after observing it with the one-shot origin check. This establishes interoperability in that deployment, not a platform-wide callback allowlist, independent proof of platform identity, or compliance with the public-address and pinning guidance.

Independently establish the intended origin and operator acceptance of the network risk before requesting authorization to test another private integration. Use a disposable Bridge and state, an authorized receiver and synthetic data. Verify a signed challenge, event and rejection of an unlisted origin. A real ChatGPT subscription needs separate user or Dot approval. Preserve the previous binary, startup command and protected state. To roll back, stop the test instance and restore the previous command with its matching state and a single writer.
