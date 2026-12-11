# Codex 0.175.0 schema fixtures

These excerpts come from the Apache-2.0-licensed Codex CLI 0.175.0 schema generator. Copyright 2025 OpenAI. [Codex source and license](https://github.com/openai/codex/tree/rust-v0.175.0)

```sh
codex app-server generate-json-schema --out ./stable
codex app-server generate-json-schema --experimental --out ./experimental
```

Each excerpt retains selected client request variants and the definitions reachable from their parameter schemas. The parameter definitions have been moved into a separate file to exercise relative references. Titles, descriptions, and comments were removed. Validation constraints and request ID definitions come from the generated bundles.
