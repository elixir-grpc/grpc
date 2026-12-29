# Elixir review conventions

Apply these preferences to new and changed code. Keep unrelated cleanup out of the diff.

## Control flow and APIs

- Prefer `do ... end` blocks for control flow, even when an `if` fits on one line.
- Use `case` or pattern-matched function clauses when branching on the shape of a value. Avoid `if match?(...)`. Reserve `if` for boolean conditions.
- Name predicates positively and end them with `?`. For example, use `known_content_type?` so the success branch reads directly.
- Require explicit arguments in private functions, internal modules, and test helpers. Keep defaults at public API boundaries and preserve existing public call forms.

## Adapters and state

- Keep behavior shared by Gun and Mint in `GRPC.Client.Adapter` or the relevant shared module. Keep transport-specific details in each adapter.
- Check whether the codec can provide media-type or encoding decisions before adding codec-specific branches to a handler.
- Declare fields on the state struct. Read them with `state.field` and update them with `%{state | field: value}`. Bracket access requires the `Access` behaviour.

## Tests

- Unit-test status mappings and other pure decisions. Exercise shared client behavior through both Gun and Mint when supported.
- For stream lifecycle changes, verify cleanup on early cancellation and normal completion. Use process monitors or explicit messages to synchronize tests and scope telemetry assertions to the server or RPC under test.
- Use `async: true` when tests isolate their resources and clean them up on exit.

## Conformance

- Before opening a PR with client or server changes, run the affected conformance suites from the repository root. For client changes, run both adapters. For server changes, run the server suite. For shared changes that affect both, run all three. See [conformance setup](conformance/README.md#setup).

  ```sh
  CLIENT_ADAPTER=mint conformance/run.sh config/client.yaml
  CLIENT_ADAPTER=gun conformance/run.sh config/client.yaml
  conformance/run.sh config/grpc.yaml
  ```

- When a fix makes a conformance case pass reliably, remove its entries from the relevant `conformance/config/*.skip.txt` and `conformance/config/*.known_flaky.txt` files in the same PR. If a pattern also covers cases that still fail, narrow it to those cases. Rerun the affected suites with the updated lists to verify the fixed cases now count toward passing coverage.
