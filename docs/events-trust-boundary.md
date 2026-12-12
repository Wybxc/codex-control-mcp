# Events callback trust boundary

## Decision

Keep local public HTTPS as the default. Add no service on a network that already provides trustworthy resolution and preserves numeric connections. Where either condition fails, the operator can explicitly delegate **both** to one verified exit. Keep the Bridge, state, signing keys and TLS session on the original host. No RPC, subscription, environment variable or retry can change this choice.

This is a private, single-account Bridge. Stdio has a fixed owner. HTTP uses protected local transport or an authenticated gateway. In the ChatGPT flow the platform supplies the URL and secret. A prompt injection can influence event selection, filters or handling. Choosing the raw destination requires a surface that exposes it. An authenticated raw MCP client has that ability, even if Codex sandboxing or approval would prevent the equivalent network request. It can trigger a challenge, then persistent delivery of identifiers and status to a cooperating receiver. An attacker with control of the Bridge OS account could already change the code, state or route.

The [ChatGPT guide](https://developers.openai.com/plugins/build/mcp-events#verify-the-callback) requires HTTPS, connection-time public checks, dialing a checked address with the original TLS identity, and no redirects for both verification and delivery. The [extension draft](https://github.com/modelcontextprotocol/ext-events/blob/main/docs/design-sketch-proposal.md#webhook-security) permits explicit exceptions to non-public rejection while retaining dial-time validation, pinning and redirect restrictions. Its endpoint consent alternatives address unwanted delivery. They grant no ChatGPT exception.

[Secure MCP Tunnel](https://developers.openai.com/api/docs/guides/secure-mcp-tunnels) protects ingress. Its OAuth support and allowlisted HTTP callouts do not document a signed binding of an Events URL to a platform grant or a managed delivery exit. Neither owner, `clientInfo`, the client-supplied HMAC key, TLS nor a challenge echo establishes that grant. A future platform policy needs independently verifiable destination authority. A separate private integration might grant fully controlled clients internal HTTPS reach and accept persistent disclosure. That would require an explicit product decision outside the ChatGPT contract. This build has no bypass.

## What each component enforces

| Boundary | Guarantee |
| --- | --- |
| Owner and callback | `MCP.Events` checks the owner and event/filter grant. `MCP.Callback` accepts bounded HTTPS URLs with a DNS name on port 443. There is no inferred platform hostname. |
| Connection | The selected resolver runs for each new connection. Validate the whole answer before deduplication. Empty, unsupported, scoped or mixed unsafe answers fail. Only an opaque `PublicAddress` yields a curl pin or TCP candidate. The conservative ranges group some public exceptions with reserved space. |
| Webhook | `MCP.Webhook` signs the exact JSON and compares a fresh challenge echo in constant time. `MCP.Egress` sends curl its configuration over stdin with an empty environment. Original-host TLS, no redirects, an eight-second transfer and a 4096-byte response limit apply to both routes. |
| Runtime | The same `Post` handles verification, renewal, restoration and retries. The five-minute owner/URL/key cache grants no dial permission. A lost response may follow a successful POST. Only the existing worker retries an event, at most three total attempts with a stable ID. Receivers should deduplicate. |

Local delivery disables explicit curl proxies and supplies all approved addresses via `--resolve`. A libc lookup can outlast cancellation. Only that lookup can continue, holding one of eight slots until it returns. No abandoned worker can dial.

Delegated delivery sends a domain CONNECT on port 443 through a private SOCKS5 Unix socket. The Bridge has no resolver on this route. The exit must resolve afresh, enforce the same whole-set policy, connect numerically and preserve that destination through the last hop. No subsequent name lookup, sniff-based retargeting, TLS interception or fallback is allowed. The exit sees the name and traffic metadata. A compromised exit can dial a private address before certificate verification fails. Socket ownership, a successful handshake and `getpeername` cannot prove downstream behavior.

## Why a different curl option is insufficient

The incident stopped before challenge and state creation. Both address families failed the public check. The cause remains unconfirmed. In Mihomo v1.19.33, [reverse mapping](https://github.com/MetaCubeX/mihomo/blob/v1.19.33/tunnel/tunnel.go#L289-L314) and [sniffing](https://github.com/MetaCubeX/mihomo/blob/v1.19.33/component/sniffer/dispatcher.go#L169-L181) can restore a hostname. [AnyTLS](https://github.com/MetaCubeX/mihomo/blob/v1.19.33/adapter/outbound/anytls.go#L54) uses [host-first metadata](https://github.com/MetaCubeX/mihomo/blob/v1.19.33/constant/metadata.go#L306-L313). These are possible paths. The live route remains unverified.

* In isolated curl 8.7.1 tests HTTP CONNECT with `--resolve` sent the name. HTTP `--connect-to` and SOCKS5 with local resolution sent digits. Both numeric variants require usable local answers. Identical numeric CONNECT and valid TLS succeeded against two different loopback IPs behind a test proxy.
* OpenSSH dynamic forwarding passed the name for `socks5h` and digits for `socks5`. A refused first IPv6 channel ended curl with code 97 despite an IPv4 candidate. Dynamic forwarding supplies no whole-answer validation. Mihomo’s [DNS query API](https://github.com/MetaCubeX/mihomo/blob/v1.19.33/hub/route/dns.go#L22-L44) uses the configured resolver and would require controller access. Even a verified DNS answer leaves the final dial unresolved.
* An existing exit is sufficient if independently verified against the contract. An ordinary proxy may simply skip denied answers, as in the reviewed [Smokescreen](https://github.com/stripe/smokescreen/blob/master/pkg/smokescreen/smokescreen.go#L450-L480) and [Caddy forward proxy](https://github.com/caddyserver/forwardproxy/blob/master/forwardproxy.go#L525-L545) selectors. No controller credentials, alternate DNS stack or network policy changes are required by this implementation.

## Deployment and rollback

1. On a verified local network, install only `exe:codex-mcp` and use `--private-events-state DIR`. Otherwise leave the main TUN and authorization path unchanged. A helper behind the same failing DNS or rewriting route inherits the failure.
2. If a verified private exit already exists, reuse its socket. Otherwise the optional reference implementation needs an authorized network environment that meets both conditions. Build there with `cabal build exe:codex-mcp-webhook-egress` and run `"$(cabal list-bin exe:codex-mcp-webhook-egress)" /home/egress/private/dial.sock`. It accepts eight sessions with a 12-second lifetime, interleaves address families within one TCP budget, checks the connected peer and stops trying alternatives before acknowledging CONNECT. It needs no Codex account. It has no TCP listener.
3. Only for an already authorized remote host with verified keys, [forward the Unix socket](https://man.openbsd.org/ssh.1#L) along the approved path. The Bridge needs no SSH credentials. Use separate owner-only directories and owner-only sockets. Choose canonical absolute paths shorter than 104 ASCII bytes using letters, digits, slash, dot, underscore or hyphen. On macOS use `/private/tmp` for paths under `/tmp`.

```sh
ssh -NT -o ExitOnForwardFailure=yes -o StrictHostKeyChecking=yes \
  -o StreamLocalBindMask=0177 \
  -L /home/bridge/private/dial.sock:/home/egress/private/dial.sock egress-host
```

For delegated delivery, use system curl with [libcurl 7.84+](https://curl.se/ch/7.84.0.html) and UnixSockets. Include both arguments in the actual Tunnel `--mcp.command` after `serve stdio`, including under `env -i`.

```sh
--private-events-state /home/bridge/events --trusted-webhook-egress-socket /home/bridge/private/dial.sock
```

Startup checks the path and permissions. A stale listener can still fail at use. A missing or refusing exit never causes a switch to local resolution or dialing. Check `codex_help` for the failing stage. The exit reports fixed DNS and TCP categories to stderr. Remote DNS refusal appears as a tunnel failure on the Bridge.

**Next authorized acceptance** — Use one isolated canary through the proposed exit with disposable state, synthetic data and a controlled HTTPS receiver. Compare approved and final addresses in memory at the actual exit, confirm no downstream retargeting and verify a signed challenge and event under the original TLS name. Require zero dials for a controlled mixed answer and no fallback on exit loss. Retain only stage and pass/fail. Stop the canary and discard temporary state. If the last hop cannot be checked, keep production unchanged.

A real subscription requires separate user or Dot authorization, the previous launch command and a protected state backup. To pause, omit both Events flags. Roll back with the previous binary and command and a single owner of the state directory. Restoring state may restart delivery.

## Local acceptance

Run `cabal build all --offline` and `cabal test --offline`. With Python 3, OpenSSL and permission to bind loopback and private Unix sockets, run `CODEX_MCP_TEST_WEBHOOK_LOOPBACK=1 cabal test --offline --test-show-details=direct`.

The fixture maps synthetic approved candidates to isolated sockets only at dial time. Independent IPv4 and IPv6 origins check the actual local endpoint, SNI, Host, signature and challenge. A lost POST response after state restoration forces a fresh lookup, then delivery to the other family with identical event ID and body. These observations cover the fixture only.
