# Events callback trust boundary

## What the owner can authorize

Events is opt-in for a single account on a private Bridge. Stdio has a fixed owner. HTTP relies on its protected local transport or an authenticated gateway. In the normal ChatGPT flow the platform supplies the callback URL and secret, while the model chooses events and filters. A prompt injection could change those selections or influence how an event is handled. Choosing the raw URL also requires a client or surface that exposes that parameter.

Any authenticated raw MCP client can submit its own URL and signing secret. That gives it a way to make the Bridge send requests across a Codex sandbox or approval boundary. A successful subscription retains this ability across restarts and discloses a limited projection of activity, including identifiers and status. A private Tunnel limits ingress. The owner, `clientInfo`, the supplied secret, TLS, and challenge echo provide no independent evidence of OpenAI destination authorization. Someone who already controls the Bridge's OS account can replace its code, state or configuration. An authenticated client need not have those powers.

An operator who fully controls all clients and their inputs might accept ordinary HTTPS delivery for a separate private integration. This grants those clients the Bridge's HTTPS reach, including internal services and persistent delivery. It would require a separate product decision accepting those risks and incompatibility with the [ChatGPT guide](https://developers.openai.com/plugins/build/mcp-events#verify-the-callback). The guide calls for HTTPS, connection-time public address checks, dialing the checked address, original-host TLS verification and no redirects on both challenges and events. The [extension draft](https://github.com/modelcontextprotocol/ext-events/blob/main/docs/design-sketch-proposal.md#webhook-security) allows explicit exceptions to non-public rejection while still requiring delivery-time validation, pinning and blocked redirects. This implementation has no exception. A platform-specific policy would need a separately verifiable binding from platform identity to authorized destinations.

## Decision and contract

| Responsibility | Enforcement |
| --- | --- |
| Callback authorization | `MCP.Events` checks the owner and event/filter grant. `MCP.Callback` parses a bounded HTTPS URL with a DNS name on port 443. An authenticated owner may choose a destination within this policy. |
| Network enforcement | The local Bridge or the explicitly trusted egress resolves each new connection. An empty answer or any non-public, scoped or unsupported address rejects the entire set. Only checked addresses can become dial candidates. |
| Webhook protocol | The Bridge signs the exact JSON bytes, verifies the challenge and interprets HTTP status. Curl receives the URL, headers and body over stdin, verifies the original TLS identity, refuses redirects, limits the response to 4096 bytes and has an eight-second transfer limit. |
| Runtime | The existing `Post` dependency serves verification, refresh, restored subscriptions and bounded retries. A five-minute successful verification cache is scoped to owner, URL and key. It never caches dial authorization. Route selection is local to startup and absent from RPC and stored state. |

The default uses the system resolver and curl's `--resolve` with all approved addresses and no explicit proxy. It assumes the host routes those addresses faithfully. A transparent TUN may invalidate that assumption. The observed rejection happened before HTTPS and state creation. Both address families failed public checks. The evidence does not distinguish Fake-IP from another upstream failure.

With `--trusted-webhook-egress-socket`, curl sends only a DNS name and port to the private SOCKS5 endpoint before starting end-to-end TLS. The Bridge never asks its resolver for the callback. The reference `webhook-egress` command resolves at the exit, applies the same whole-set check and calls `connect` on the checked numeric address. It alternates families within a bounded TCP budget and checks the socket peer before acknowledging CONNECT. Only pre-connection failures can advance to another address. After that, a lost reply can mean the POST arrived. Only the existing event worker retries, with a fresh lookup and the same event ID, up to three attempts total. Receivers should deduplicate.

A socket must be private, operator-controlled and independently verified. The path and a SOCKS handshake alone cannot attest to the endpoint. A malicious proxy can redirect a numeric destination or probe a private network before TLS fails. Even `getpeername` cannot detect transparent rewriting beyond the socket API. Require trustworthy resolution and no later hostname lookup, sniffing-based retargeting, TLS interception or alternate route on failure. The exit sees the name and connection metadata. It needs neither event signing keys nor a Codex account.

A locally checked numeric CONNECT or SOCKS5 forwarder would still fail before reaching the proxy on this host. A separate resolver plus forwarder would add two trust decisions. The reviewed [Smokescreen selector](https://github.com/stripe/smokescreen/blob/master/pkg/smokescreen/smokescreen.go) and [Caddy forward proxy dialer](https://github.com/caddyserver/forwardproxy/blob/master/forwardproxy.go) can skip denied candidates in a mixed set. The narrow reference implementation reuses the same executable, address policy and private Unix socket code. It supports only domain CONNECT on 443, with no TCP listener, DNS service or routing configuration. Use an existing equivalent egress if its full behavior can be verified.

## Deployment without changing the main TUN

Use the default where system DNS and numeric routing meet the contract. For the current Mihomo/AnyTLS environment, no existing exit has demonstrated it. A second process on the same unresolved network path would have the same problem. The minimum prerequisite is an authorized exit with working DNS and a verifiable final numeric dial, such as an operator-controlled host or isolated network environment. Leave the main TUN, DNS, proxy policy and Codex permissions alone.

On that exit, run `codex-mcp webhook-egress --socket /home/egress/private/dial.sock`. For a remote host with an existing authorized SSH account and verified host key, use [OpenSSH Unix socket forwarding](https://man.openbsd.org/ssh.1#L) from the Bridge host.

```sh
ssh -NT -o ExitOnForwardFailure=yes -o StrictHostKeyChecking=yes \
  -o StreamLocalBindMask=0177 \
  -L /home/bridge/private/dial.sock:/home/egress/private/dial.sock egress-host
```

Use distinct, owner-only socket directories on both hosts. Choose canonical absolute paths under 104 ASCII bytes using letters, digits, slash, dot, underscore or hyphen. On macOS use `/private/tmp` for paths under `/tmp`. The Bridge requires system curl with [libcurl 7.84 or newer](https://curl.se/ch/7.84.0.html) and UnixSockets support. Include both arguments in the actual Tunnel `--mcp.command`, after `serve stdio`, even under `env -i`.

```sh
--private-events-state /home/bridge/events --trusted-webhook-egress-socket /home/bridge/private/dial.sock
```

An invalid socket fails startup. A disappearing or refusing socket fails delivery without switching routes. `codex_help` reports local stage counters. A remote DNS refusal surfaces as a failed tunnel at the Bridge. Check the egress's fixed stderr categories for empty, unsafe or failed DNS and connection problems. Never collect raw requests, destinations, signatures, secrets or arbitrary error text for this check.

**Next acceptance step** — Obtain authorization for one controlled canary through the intended exit, using a separate Bridge, disposable state, synthetic data and a controlled HTTPS receiver. Verify a signed challenge and event with the original TLS name. At the actual exit, compare the selected address to the final dial in memory and confirm no later rewriting. Repeat with a controlled mixed public/non-public answer and require zero destination dials. Record only pass/fail and stage. Stop the temporary processes and discard the test state. If either case fails, keep the production configuration unchanged. A real ChatGPT subscription needs separate user or Dot authorization, a saved working launch command and a protected state backup. To pause delivery, omit the Events flags and retain the state directory. Roll back to the previous binary and launch command with a single state owner. Restoring live state may resume deliveries.

## Local evidence

Run `cabal build all --offline` and `cabal test --offline`. For the isolated transport test, run `CODEX_MCP_TEST_WEBHOOK_LOOPBACK=1 cabal test --offline --test-show-details=direct` with Python 3, OpenSSL and permission to bind loopback and private Unix sockets.

The fixture supplies synthetic DNS to the real validator and records the ordered approved candidates. Only at the final socket dial does it map those candidates to reserved loopback endpoints. The egress compares the connected peer to that endpoint. Independently bound IPv4 and IPv6 TLS origins check their local destination, SNI, Host, signatures and challenge. A lost POST response after state restoration forces a new resolution on another family with identical event ID and payload. The fixture also checks rejection before dialing, cancellation, timeout, TLS failures, response limits, redirect refusal, socket loss and empty-environment startup. These tests exercise the local boundary. They cannot certify a production resolver, SSH route or proxy chain.
