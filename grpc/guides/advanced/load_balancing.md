# Load Balancing

When a resolver returns several backend addresses, the client chooses a backend
for each new RPC. For example, a Kubernetes headless service can return the IP
addresses of several pods.

## Choose a policy

Pass `:lb_policy` to `GRPC.Stub.connect/2`. A load-balancing policy supplied by
the resolver's service config takes precedence.

  * `:pick_first` (default) uses the first available address in resolver order.
    If the resolver returns A then B and A is unavailable, new calls use B.
  * `:round_robin` rotates new calls across available addresses. With two
    available backends, successive calls use A, B, A, B. A streaming RPC stays
    on the backend selected when it started.

When a connection drops, the client can route new calls to another backend
while the adapter reconnects. Once the connection is ready again, the client can use
it for new calls. A call already sent to the failed backend can still return
`UNAVAILABLE`. The load balancer does not replay it.

If all backends go down, use `GRPC.Client.Connection.await_ready/2` to wait
for the client to have a usable backend again. A transport's `:connected`
telemetry event can arrive before the load balancer receives the update.

## Target Schemes and Resolvers

The `connect/2` function supports URI-like targets that are resolved via the internal **gRPC** [Resolver](lib/grpc/client/resolver.ex).  
You can connect using `DNS`, `Unix Domain sockets`, and `IPv4/IPv6` for now.

### Supported formats:

| Scheme    | Example                     | Description                                  |
|:----------|:----------------------------|:---------------------------------------------|
| `dns://`  | `"dns://example.com:50051"` | Resolves via DNS `A/AAAA` records            |
| `ipv4:`   | `"ipv4:10.0.0.5:50051"`     | Connects directly to an IPv4 address         |
| `unix:`   | `"unix:/tmp/service.sock"`  | Connects via a Unix domain socket            |
| none      | `"127.0.0.1:50051"`         | Implicit DNS (default port `50051`)          |

---

## Examples:

### DNS

```elixir
iex> target = "dns://orders.prod.svc.cluster.local:50051"
iex> {:ok, channel} = GRPC.Stub.connect(target, lb_policy: :round_robin)
iex> request = Orders.GetOrderRequest.new(id: "123")
iex> {:ok, reply} = channel |> Orders.OrderService.Stub.get_order(request)
```

### Unix Domain Sockets

```elixir
iex> {:ok, channel} = GRPC.Stub.connect("unix:/tmp/my.sock")
```

>__Note__: When using `DNS` target, the connection layer periodically refreshes endpoints.

---

## Performance characteristics

Round-robin balancing makes a real routing decision on every RPC, so each pick
costs a little more than talking to a single static address — roughly **~290 ns
added per pick** in exchange for genuine per-request distribution across
backends. The pick path is lock-free (an ETS read plus an `:atomics` counter,
no table- or key-level lock), so it scales with concurrency and stays well
above any realistic per-connection RPC rate. Workloads that only ever talk to a
single endpoint can use `:pick_first` to skip the rotation cost entirely.

See [#527](https://github.com/elixir-grpc/grpc/pull/527) for detailed benchmarks.