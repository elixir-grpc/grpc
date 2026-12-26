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
