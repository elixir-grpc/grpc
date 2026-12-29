# Writing a server

> #### Experimental API {: .warning}
>
> The custom server API may introduce breaking changes in a future release.

`GRPC.Server.Supervisor` serves your services over gRPC, gRPC-Web and HTTP
transcoding. To serve the same services over another protocol, write a server
that owns its listener and wire format, and have it call them through three
public pieces:

* `GRPC.Server.method/2` resolves a procedure path to its request module,
  response module and streaming shape.
* `GRPC.Server.invoke/4` runs one call: interceptors, handler, deadline.
* `GRPC.Server.Transport` is what your server implements to send the response.

The services, handlers and interceptors stay as they are.

The [`examples/custom_server`](https://github.com/elixir-grpc/grpc/tree/master/examples/custom_server)
project in the repository is a complete server over its own TCP protocol, with a
matching `GRPC.Client.Adapter`, tested against the Cowboy server.

## One call

Run each call, or each connection, in a process of its own: `invoke/4` blocks,
and `c:GRPC.Server.Transport.handle_info/2` receives the other messages of that
process. Do not call it from a `GenServer` that has other work.

```elixir
with {:ok, method} <- GRPC.Server.method(MyEndpoint, path) do
  request = method.request.decode(body)

  context = %GRPC.Server.Context{
    transport: MyTransport,
    state: %{socket: socket},
    metadata: %{"authorization" => token},
    deadline: System.monotonic_time(:millisecond) + timeout
  }

  GRPC.Server.invoke(MyEndpoint, path, request, context)
end
```

For an unknown path, call `invoke/4` anyway, with any request: it ends the call
as `UNIMPLEMENTED` through your transport.

A request that cannot be decoded has no call to run. Answer it in your own
protocol, as `INVALID_ARGUMENT` or `INTERNAL`.

## Request streams

Pass an enumerable that yields one request struct at a time. The handler reads
it from another process, and only as fast as it handles the messages, so read
from the socket on demand to hold the client back. The example asks the owner of
the socket for each message and answers from `handle_info/2`.

Raise a `GRPC.RPCError` from the enumerable to end the call with that error.

## Responses

The transport gets `send_headers/2` once, then `send_message/3` for each reply,
then `finish/3` once. Replies arrive as structs: encode them, and compress them
if `:compressor` is set, or return an error if your protocol can't. Header and
trailer values are raw; encode them for your protocol. Request metadata is the
other way around: pass it as received, with `-bin` values base64 encoded.

## Disconnects, cancellation and deadlines

Give the deadline in the context. Report a disconnect or a cancellation by
returning `{:cancel, state}` from `handle_info/2`. In both cases the runtime
kills the handler and calls `finish/3` with the error. A handler that owns
resources must tie them to a linked or monitoring process, since its `after`
blocks don't run.

A write that blocks is yours to bound: the runtime can't interrupt
`send_message/3`. It gets the time left as `:timeout`.

## What a server does not get

HTTP transcoding routes, the gRPC wire format, CORS preflights and the
`GRPC.Server.Supervisor` options belong to the Cowboy server.
`GRPC.Server.Interceptors.CORS` does nothing for a call made with `invoke/4`.
