# Changelog

## Unreleased

### Enhancements

  * You can now retry unary calls on both adapters (#239). The `retryPolicy` and `retryThrottling` fields of a service config control the retries. You can use the new connect options `:default_service_config`, `:max_retry_attempts` and `:retry_buffer_size`. See "Retries" in `GRPC.Stub`. The client uses retry policies from the resolver.
  * Use `GRPC.Client.Interceptors.BearerAuth` to fetch a fresh bearer token for each RPC on a shared channel.
  * Pass `return_headers: :lists` to keep repeated response metadata values in wire order. With `return_headers: true`, the last value still wins.
  * Unary and server-streaming calls accept an `:on_request` callback. It receives a function you can call to cancel the request before the first reply or while reading replies.

### Behavior Changes

  * Mint reports `CANCELLED` when an open RPC is cancelled before or after initial headers, including headers with a provisional status.

  * Both adapters now report `UNIMPLEMENTED` when a successful unary or client-streaming call returns no reply or more than one reply. They still reset the stream as soon as they detect an extra message.

### Bug Fixes

  * `pick_first` now respects resolver address order. Both `pick_first` and `round_robin` skip unavailable backends while they reconnect and use them again after recovery (#257).

  * Gun reports `DEADLINE_EXCEEDED` when it processes a server `CANCEL` reset at or after the call deadline, even if its timer has yet to fire.
  * Gun detects missing final status and incomplete response frames when an HTTP/2 stream ends. A connection failure still returns `UNAVAILABLE`.
  * Mint reports an incomplete response frame at the end of a stream and uses the final trailers when an initial status is followed by data or another status.

## v1.2.1 - 2026-12-26

### Bug Fixes

  * The Gun adapter no longer cancels a server stream that was read to the end. The cancel did nothing to the stream, but it cost a call to the connection process and could log "The stream cannot be found." at debug level (#678).

## v1.2.0 - 2026-12-26

### Behavior Changes

  * Elixir 1.17 or later is now required. The package declared `~> 1.15`, and CI tests 1.17 and later (#664).
  * With the Gun adapter, a server stream that the caller stops reading early, as with `Enum.take/2`, is now cancelled. Before, the call stayed open and the rest of the reply stayed queued until the connection closed. A second read of the same stream no longer continues it (#659).
  * The Gun adapter fails a call with `UNAVAILABLE` at once while Gun reconnects after a dropped connection. Before, Gun queued the call until it reconnected or the deadline passed, so the call returned `DEADLINE_EXCEEDED`, and Gun could still send it after the caller had given up (#662). Gun's first reconnect attempt, after a drop or a failed connect, now waits about 100 ms instead of about 1 s, and the backoff after it is as before.
  * `GRPC.Stub.recv/2` without `:timeout` now waits without limit on a streaming call. It gave up after 10 seconds. Unary calls keep the 10 second default.
  * The optional `:gun` dependency is now `~> 2.8.0` (was `~> 2.7.0`), with cowlib 2.22.0. Gun 2.7 and earlier crash on a DATA frame that cowlib 2.22 reports for a stream that was already reset, and gun 2.8 handles it, so an app on cowlib 2.22 or later needs gun 2.8. Gun 2.8 requires cowlib 2.22.0 or newer. The lock files now use cowboy 2.21.0, the first cowboy that handles the same cowlib 2.22 return value.
  * The Mint adapter's `connect` now waits for the server's first HTTP/2 SETTINGS frame, and fails if it does not arrive. The default connect timeout, `timeout` in `:transport_opts`, is now 20 seconds (was `:infinity`). The `:connected` telemetry event is emitted once the frame has arrived (#668).

### Bug Fixes

  * A unary or client-streaming call now fails with `INTERNAL` when the server sends more than one reply message, and the request is cancelled. Before, both adapters read every message into memory, whatever `:max_message_length` was, and returned the first. (GHSA-56gh-prj9-g47c)
  * The Mint adapter no longer leaks a `StreamResponseProcess` when the call to the connection process exits, because the process is gone, dies during the call, or takes longer than the call timeout.
  * `GRPC.Client.Connection` no longer crashes in `terminate/2` when its pool supervisor is already stopping, as it can be when the node shuts down. `GRPC.Client.Pool.stop_for_address/1` rescued exceptions but not exits, and `Supervisor.stop/2` exits when the supervisor ends with another reason than the one asked for (#672).
  * The Mint adapter no longer keeps a dead connection after a send finds the socket closed. With Mint 1.12 or later every later call on that connection failed with `UNAVAILABLE` "the connection is closed", with or without `:retry` and the connection pool, until the application connected again. The connection process waited for a `:tcp_closed` message, but Mint now closes the socket when a send fails, and that discards the message.
  * The Mint adapter closes the old socket when a GOAWAY makes it connect again. The socket stayed open before (#674).
  * With the connection pool, calls on the channel from `GRPC.Client.Connection.get_channel/1` for a named connection no longer all fail with `UNAVAILABLE` (#657).
  * The `round_robin` load balancer keeps its position when addresses are resolved again. It went back to the first channel each time, so a client with few calls sent most of them to one backend (#654).
  * The Gun adapter no longer cancels a stream Gun has already dropped, which logged "The stream cannot be found." at debug level after every successful call (#658).
  * A project that uses the Mint adapter without `:gun` no longer gets undefined `:gun` warnings when it compiles (#663).

## v1.1.0 - 2026-11-13

### Enhancements

  * `config :grpc, max_message_length: bytes` now limits the size of one message the client sends or receives, and `guides/advanced/message_size_limits.md` documents it (#387). The default stays 2 GiB. A request over the limit is not sent: a unary call returns `{:error, %GRPC.RPCError{status: RESOURCE_EXHAUSTED}}`, and `GRPC.Stub.send_request/3` raises. A reply message over the limit fails with the same status, as a unary result, or on a response stream as an `{:error, _}` item, with both adapters. The client checks the length prefix itself, so this works with `grpc_core` 1.0.6, and it checks it in the first chunk that holds it: the Gun and Mint adapters then cancel the request instead of reading the rest of the message. Before, an oversize request crashed the adapter with a `MatchError`. The Mint adapter no longer crashes its response process when `GRPC.Message.get_message/2` raises, for instance on a gzip bomb: it returns the `GRPC.RPCError` instead.
- The Mint adapter can now be configured to send HTTP/2 keepalive pings. `:keepalive` sets the interval in milliseconds, and `:keepalive_tolerance` the number of unacknowledged pings after which the connection is treated as dead, and forcibly closed.
   Both default to `nil`, keeping the previous behavior.
  * The Mint adapter's `:retry` option explicitly supports `:infinity`, reconnecting for as long as the connection process lives. This previously worked due Erlang term ordering (every atom sorts above every integer).
  * `GRPC.Client.Adapter` gained an optional `validate_opts/1` callback. Adapters that implement it have their `:adapter_opts` validated in the caller by `GRPC.Client.Connection.connect/2`, so configuration errors raise there instead of crashing the spawned connection process.
  * The functions `use GRPC.Stub` generates now have a `@doc` built from the RPC. It names the RPC, its request and reply types and its streaming kind, and shows an example. The `GRPC.Stub` moduledoc has a new "Generated functions" section with the arity, return value and call options for each RPC kind (#339).
  * A client interceptor can read response headers and trailers. It opts in with the new optional `GRPC.Client.Interceptor.return_headers?/1` callback. If it returns `true`, `next` returns `{:ok, reply, %{headers: headers, trailers: trailers}}` for unary calls, and `{:ok, replies, %{headers: headers}}` with a final `{:trailers, trailers}` item for server streaming. Interceptors without the callback get `{:ok, reply}` and `{:ok, replies}`, as before. The optional `handle_recv/3` callback, called from `GRPC.Stub.recv/2` for client-streaming and bidirectional RPCs, always gets the headers and trailers. Callers get the same return values as before (#388).
  * A client interceptor without `return_headers?/1` can call `next` in another process, or read a server stream to a list. An interceptor outside it still gets the headers and trailers (#388, #642). The stub passes them in messages, not in the process dictionary. A call to `next` that ends after the interceptor returned usually sends no message. Gun limit: if `next` runs in a Task and the interceptor returns the lazy server stream, the stream fails on Gun. Gun cancels a stream when the process that opened it exits. Read the stream inside the Task instead.

### Behavior Changes

  * With the connection pool, the Mint adapter sends a call that starts after a server GOAWAY with `NO_ERROR` to a new connection. One cause of GOAWAY is `:max_connection_age`. It failed with `UNAVAILABLE` before. The pool opens a replacement when the old connection starts to drain, and removes the old one when its last call ends. Without the pool, such a call still fails. Mint refuses all request bodies after GOAWAY. A client-streaming call that has not ended its request stream now ends with `UNAVAILABLE`, so the drain can end (#355).
  * The Gun adapter now limits how far a response stream reads ahead of the caller. It opens each stream with a finite Gun `flow` and returns one frame of credit each time the caller takes a data message off the queue, so a slow reader makes the server wait instead of filling `StreamResponseProcess`'s queue without limit. The window is `:response_window` in `:adapter_opts`, in bytes, default `1_048_576`, least `16_384` (one frame; a smaller value is rejected, because a cowlib peer holds back a message that does not fit a stream window under 16,384 bytes); `:infinity` turns it off. Gun counts the window in DATA frames. Unless `:http2_opts` sets `:initial_stream_window_size`, Gun's stream window is set to the same size (it was 8 MB), and Gun adds 65,535 bytes to it each time it reopens it, so the queue holds at most the window in frames plus the window and 65,535 bytes. Many small messages queue many small entries within those bytes (#599).
  * The Gun adapter now rejects `http2_opts: %{initial_stream_window_size: n}` when `n` is not an integer, or is under `16_384`, in `:adapter_opts`, for the same reason: a cowlib peer holds data back while the stream window is under 16,384 bytes and the data does not fit (#599).
  * The Gun adapter now rejects `http2_opts: %{initial_connection_window_size: n}` when `n` is not an integer, or is under `65_535`, in `:adapter_opts`. cowlib subtracts 65,535 in `cow_http2_machine:common_preface/1`, and `update_window/2` raises `FunctionClauseError` for such a value, so the connection did not open. `GRPC.Stub.connect/2` now raises `ArgumentError` (#599).
  * The Mint adapter now rejects `:adapter_opts` keys it does not read, such as `custom_opts`, and lists the valid ones: `:retry`, `:transport_opts`, `:client_settings`, `:keepalive`, `:keepalive_tolerance` and `:config_options` (`:logical_connection_ref`, which the connection pool sets, is also accepted but not listed). They were ignored before, so certificates passed that way never reached TLS. A new guide, "TLS and Mutual TLS", shows where TLS options go for both adapters and the server (#393).
  * The Mint adapter now sets `TCP_NODELAY` by default, over TCP and TLS, as the Gun adapter already did. Without it, Nagle's algorithm and delayed ACKs can add tens of milliseconds to sequential calls (#323). Pass `transport_opts: [nodelay: false]` to turn it off.
  * The optional `:gun` dependency is now `~> 2.7.0` (was `~> 2.4.0`), which picks up the security fixes in gun 2.5, 2.6 and 2.7. Gun 2.6 and later require Erlang/OTP 27 or newer, so apps that use the Gun adapter must run on OTP 27+.
  * Test suites that define a Mox mock for the `GRPC.Client.Adapter` behaviour must stub the new validation callback. Mox generates optional callbacks on mocks, so `GRPC.Client.Connection` calls `validate_opts/1` on the mock and Mox raises `UnexpectedCallError` when it is not stubbed. Adapters that implement the behaviour with `@behaviour` and do not define `validate_opts/1` are unaffected.
  * The Mint adapter now returns `%GRPC.RPCError{}` instead of a bare string when a request or a queued stream body write hits a closed connection (`UNAVAILABLE`) or a cancelled request (`CANCELLED`), matching how the Gun adapter surfaces transport errors.
* Connection errors under the Mint adapter now uniformly surface errors with gRPC status `UNAVAILABLE` instead of `UNKNOWN`.

### Bug Fixes

  * `GRPC.Stub.connect/2` now connects to IPv6 targets without extra options. `"[::1]:50051"` raised a `CaseClauseError`, and `connect("::1", port, [])` built a target the `ipv6:` resolver rejected. The Mint adapter now gets `transport_opts: [inet6: true]` for IPv6 addresses (it opened IPv4 sockets and failed), and a host name with AAAA records and no A records now resolves to its IPv6 address for both adapters. A `:inet6` you set yourself is kept (#361).
  * The Mint adapter no longer leaks a `StreamResponseProcess` when the connection process refuses a request.
  * `GRPC.Stub.disconnect/1` with the Mint adapter no longer times out after a TLS connection fails. The Mint connection process closed the socket before it replied, and `:ssl.close/1` can wait up to 5 seconds, so the 5-second `disconnect` call could exit. It now replies first and then closes the socket, as the Gun adapter does. `disconnect` now returns before the socket is closed (#644). A connection process that is dead or does not reply now gives `:ok` instead of an exit, as with the Gun adapter (#647).
  * Invalid Mint `:retry` values now raise `ArgumentError`. Because the old comparisons relied on term ordering, bad input failed silently and in two different directions: a negative integer behaved as no-retry, while *any* atom lead to infinite reconnection.
  * The Mint adapter now drops a request's queued body chunks when the request ends. A chunk left behind outlived its stream and killed the connection process, because draining the queue called `Mint.HTTP2.get_window_size/2` on a stale ref.
  * Request headers (including `authorization`) and bodies no longer leak through client exits. When a call to the Gun or Mint adapter's connection process exits (the process is busy past the 5s call timeout, or dead), the exit reason embeds the call message; `GRPC.Telemetry.client_span/3` logged it at `:error`, `[:grpc, :client, :rpc, :exception]` metadata carried it, and crash reports printed it. The headers and body in that message are now replaced with `:redacted`; the exit still propagates with the same `{reason, {GenServer, :call, [pid, message, timeout]}}` shape and the request path.
  * The Mint adapter now returns `{:error, %GRPC.RPCError{}}` instead of raising when a response's HTTP status is not 200, like the Gun adapter.
  * A Gun connect to a slow or unreachable host no longer blocks other connects on the node for up to `:await_timeout`. The handshake ran inside `init/1`, under the node-wide `GRPC.Client.Supervisor`, so every other connect waited for it. The connection process now does the handshake after it starts, and `connect/2` waits for it outside the supervisor. Failed connects return the same errors as before.
  * Gun calls on a connection that is gone now return `{:error, %GRPC.RPCError{status: UNAVAILABLE}}` instead of exiting, raising `MatchError`, or waiting for the deadline. This covers a connection process that died or was disconnected after the channel was checked, and in-flight calls when it stops normally (`GRPC.Stub.disconnect/1`), which used to wait for their deadline. Failed `send_headers`, `send_request`, `send_data` and `end_stream` calls report the error from `GRPC.Stub.recv/2`, and `GRPC.Stub.cancel/1` returns `:ok`. Errors Gun reports as `{:down, _}`, `{:noproc, _}`, `{:normal, _}` or `{:shutdown, _}` also map to `UNAVAILABLE` instead of `UNKNOWN`.
  * With the pool enabled, a call made when every pooled connection is gone and the pool cannot open a new one (for example the server stopped and Gun gave up) now returns `UNAVAILABLE` instead of `RESOURCE_EXHAUSTED` ("no pool channel available"). `RESOURCE_EXHAUSTED` stays for a pool at its stream or overflow limit.
  * The Gun adapter now honors `:retry` and `:retry_fun` in `:adapter_opts`. It used to overwrite them with its own defaults.
  * The Mint adapter now lets in-flight calls finish when the server sends GOAWAY with `NO_ERROR`, for example after the server's `:max_connection_age`. It failed them with `UNAVAILABLE` at once. When the last call ends, the connection process stops or reconnects, as before. Without the connection pool, a call that starts after GOAWAY still fails (#355).

## v1.0.6

No changes. Released for version sync with `:grpc_server`

## v1.0.5

### Behavior Changes

  * The Mint adapter now enforces the requested `:timeout`/`:deadline` on unary receives. A unary call that never receives a response fails with `DEADLINE_EXCEEDED` after the documented 10s default instead of blocking indefinitely, and an explicit `:deadline` now takes precedence over `:timeout`.
  * `GRPC.Client.Adapters.Mint.connect/2` now returns errors directly, instead of formatting as a string.

### Bug Fixes

  * The Gun adapter no longer shares a named channel's connection process across Erlang nodes. It was registered in `:global`, so a node connecting with a `:name` already used on another node adopted the remote connection process; `connect/2` returned `{:ok, channel}`, but every RPC on it then raised `ArgumentError` because `GRPC.Stub.call/5` calls `Process.alive?/1` on the connection pid and that raises for remote pids. Connection processes are now registered in the node-local `GRPC.Client.Registry`, so reuse is per node.

## v1.0.4 (2026-10-15)

### Bug Fixes

  * Remove dangling typespecs

## v1.0.3 (2026-07-27)

### Enhancements

  * Client connections can now be declared in an application's supervision tree as a `GRPC.Client.Connection` child spec. Supervised connections establish asynchronously and retry with exponential backoff when the backend is unreachable, instead of failing supervisor startup. New public API: `GRPC.Client.Connection.get_channel/1`, `get_channel!/1`, and `await_ready/2`.
  * Connection processes emit telemetry events for lifecycle transitions (`[:grpc, :client, :connection, :connected]`, `[:grpc, :client, :connection, :connect_error]`, `[:grpc, :client, :connection, :disconnected]`) and for callers blocking in `await_ready/2` (`[:grpc, :client, :connection, :await_ready, :start]` and `[:grpc, :client, :connection, :await_ready, :stop]`).

### Behavior Changes

  * `GRPC.Client.Connection.connect/2` now waits at most `:connect_timeout` (default: 15000 ms) for the first establishment attempt instead of blocking indefinitely.
  * When all resolved addresses fail to dial, `connect/2` returns the first underlying dial error (e.g. `{:error, :connection_refused}`) instead of `{:error, :no_addresses}`.
  * Calling `connect/2` with a `:name` already registered to a different target now returns `{:error, {:already_started_with_different_target, target}}` instead of silently returning the existing connection's channel.

### Bug Fixes

  * Fixed a client supervisor child leak on failed and closed connections in `GRPC.Client.Connection`.
  * Fixed Mint adapter connection stability when a stream response process exits unexpectedly, preventing the whole connection process from crashing.
  * Fixed a Mint adapter `BadMapError` in `State.stream_response_pid/2`.
  * Removed the `GRPC.Channel.t()` typespec. It declared `host`/`port` non-nil and `interceptors` as `[]`, but a virtual channel (built with `host: nil`/`port: nil` and a non-empty `interceptors` list) violated the type. Combined with `pick_channel/2`'s `@spec`, this made Dialyzer infer `connect/2` could only return `{:error, _}`, spuriously flagging `{:ok, channel}` matches in downstream code as unreachable. References to the type are now `struct()`.

## v1.0.0 (2026-06-15)

### Enhancements

  * The client and server implementations were separated into two distinct packages to improve modularity and maintainability.
  * A t() typespec was added to GRPC.Server.Adapters.ReportException to improve type documentation and tooling support.
  * IPv6 support was added to the gRPC gun adapter, enabling connections over IPv6 networks.
  * Virtual channels can now be explicitly named, allowing clearer identification and management of channels.
  * Support was added for grpc-web trailers encoded in the message body, improving compatibility with grpc-web clients.
  * Periodic DNS re-resolution is now supported for client-side service discovery, enabling automatic detection of new backends and removal of stale ones. New connect options: `resolve_interval`, `max_resolve_interval`, `min_resolve_interval`. Public API: `GRPC.Client.Connection.resolve_now/1`.
  * `:gun` and `:mint` are now optional dependencies, allowing users to include only the HTTP client adapter they need.
  * Elixir 1.20 is now supported with updated dependency constraints.

### Bug Fixes

  * Fixed an issue in stream map_error where send_response handling could behave incorrectly.
  * Resolved a persistent_term memory leak in GRPC.Client.Connection that occurred when a connection was disconnected.
  * Corrected the cacertfile option name.
  * Added detection of name collisions and introduced a fallback mechanism for the call function.
  * Fixed broken benchmark links in the project.
  * Resolved two compiler warnings/errors in grpc.
  * Ensured $callers are properly propagated in GRPC.Stream Flow workers.
  * Fixed address key generation in handle_info(:refresh) to correctly support Unix domain sockets.
  * Fixed an issue where buffers were not fully drained when a single HTTP/2 frame carried multiple gRPC messages.
  * Resolved a client disconnection handling issue.
  * Fixed type system warnings related to Elixir 1.19.
  * Fixed an error handling issue in stream map_error.
  * Corrected the connection state initialization created by build_direct_state.
  * Fixed IPv6 target normalization and parsing crashes in `GRPC.Client.Connection`. Bracketed IPv6 addresses and bare IPv6 addresses are now correctly parsed across all resolver scheme prefixes.
  * Fixed named Gun channels being terminated when the original caller process exits by moving connection ownership into adapter-owned processes.
  * Fixed named channels to be scoped to the local node, preventing cross-node name collisions.
  * Fixed a zip bomb vulnerability in the gzip compressor.
  * Fixed the `GRPC.RPCError` type specification.

### Documentation Fixes

  * Corrected documentation related to unary responses and added clarification about the adapter_opts.cred option.

## v0.11.5 (2025-11-14)

### Enhancements

  * Feat add `exception_log_filter` option to server

### Bug fixes

  * Fix ensure thers is only one `GRPC.Client.Supervisor`.
  * Fix report `GRPC.Errors` as normal shutdowns

## v0.11.4 (2025-11-07)

### Enhancements

  * Feat added new function to handle side-effects.
  * Feat added error handler for unary and stream pipelines.
  * Docs adds a better explanation of the different types of input.
  * Docs improvements to module documentation.
  * Docs livebooks added directly to the documentation.

### Bug fixes

  * Fix refresh error spam on direct_state (no lb).
  * Fix correct return type in doc.
