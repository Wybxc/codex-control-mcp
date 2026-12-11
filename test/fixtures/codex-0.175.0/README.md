# Codex 0.175.0 schema fixtures

These excerpts come from the Apache-2.0-licensed Codex CLI 0.175.0 schema generator. Copyright 2025 OpenAI. [Codex source and license](https://github.com/openai/codex/tree/rust-v0.175.0)

```sh
codex app-server generate-json-schema --out ./stable
codex app-server generate-json-schema --experimental --out ./experimental
```

Each excerpt retains selected client request variants and the definitions reachable from their parameter schemas. The parameter definitions have been moved into a separate file to exercise relative references. Titles, descriptions, and comments were removed. Validation constraints and request ID definitions come from the generated bundles.

## Offline interaction measurements

Both runs compiled the same fixture files. The baseline was `0e9ec530a6bce8b8993c2a18ebd1119e3a863323`. Tool definitions, schemas, and help results are measured in compact UTF-8 JSON bytes, excluding the JSON-RPC envelope. Description size counts the UTF-8 text. Batch help queried `thread/start`, `codex_turn_start`, and `turn/steer` in a single call.

| Metric | Stable before | Stable after | Experimental before | Experimental after |
| --- | ---: | ---: | ---: | ---: |
| Tool definitions | 7 | 8 | 10 | 11 |
| Complete tools array | 18,510 | 8,168 | 27,461 | 10,032 |
| Descriptions | 321 | 1,977 | 464 | 2,512 |
| Unreachable definitions | 7 | 0 | 10 | 0 |
| Default help result | — | 818 | — | 825 |
| Three-tool help result | — | 1,541 | — | 1,548 |

| Input schema | Stable before → after | Experimental before → after |
| --- | ---: | ---: |
| `codex_help` | — → 112 | — → 112 |
| `codex_project_list` | — | 722 → 442 |
| `codex_project_read` | — | 248 → 139 |
| `codex_thread_goal_set` | 1,170 → 769 | 1,170 → 769 |
| `codex_thread_items_read` | — | 442 → 236 |
| `codex_thread_list` | 2,217 → 1,326 | 2,659 → 1,547 |
| `codex_thread_read` | 312 → 171 | 312 → 171 |
| `codex_thread_start` | 2,758 → 303 | 6,092 → 399 |
| `codex_turn_interrupt` | 316 → 173 | 316 → 173 |
| `codex_turn_start` | 7,786 → 1,533 | 10,402 → 1,537 |
| `codex_turn_steer` | 3,196 → 1,316 | 4,009 → 1,316 |

### Workflow review

The review used the instructions, tool descriptions, and published schemas. The counts are additional documentation lookups and assume the relevant controls are available.

| Task | Information available in the MCP interface | Lookups |
| --- | --- | ---: |
| Find or resume a thread | `data[].id`, `nextCursor`, and the resume-to-turn sequence | 0 |
| Create a thread and submit work | `thread.id`, the accepted text input shape, and the returned `turn.id` | 0 |
| Monitor a turn | `thread.status`, turn pagination, and the distinction between submission and completion | 0 |
| Steer or interrupt a turn | The active `turnId`, `expectedTurnId` for steering, and a follow-up status check | 0 |
| Configure a persistent Goal | The thread ID, objective, accepted provenance, and separation from individual tasks | 0 |
| Check version, mode, or support | One `codex_help` call with the current connection and catalog status | 1 |
| Look up several controls | One `codex_help` call with exact MCP or native RPC names | 1 |
| Repair a common parameter error | The field path, expected type, allowed fields, or wrapper in the diagnostic | 0 |
| Investigate unfamiliar App Server behavior | The official chapter or exact native method in the tool description | 1 |
