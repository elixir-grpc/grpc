# A server of your own

A separate Mix project that serves one service and one interceptor twice: on the
Cowboy server, and on `CustomServer.Listener`, a server with its own TCP
protocol. It uses public APIs only. See the "Writing a server" guide of
`grpc_server`.

* `lib/custom_server/application.ex` - the service, interceptor and endpoint
* `lib/custom_server/listener.ex` - the listener and its `GRPC.Server.Transport`
* `lib/custom_server/client_adapter.ex` - a `GRPC.Client.Adapter`, so that the
  generated stubs call the listener
* `test/custom_server_test.exs` - the same calls against both servers

```sh
mix deps.get
mix test
```

The message modules come from `proto/greeter.proto`:

```sh
protoc --elixir_out=plugins=grpc:lib/custom_server -I proto proto/greeter.proto
```

The protocol is for illustration. It supports no compression, has no TLS and
opens a connection for each call. A connection that closes while a request is
still unread is noticed only when the handler reads it, or at the deadline.
