# Connect conformance

This directory runs the [connectrpc/conformance](https://github.com/connectrpc/conformance)
suite against the Elixir gRPC library, as a server (`bin/server`) and as a client (`bin/client`).

It covers what the library does today: a gRPC and gRPC-Web server, and a gRPC client over
HTTP/2. Cases that fail are skipped, with the reason written above each group (see
[Coverage](#coverage)). WebSocket streaming is not implemented or enabled.

## Setup

You need Elixir, `protoc`, and the
[connectconformance v1.0.9 release](https://github.com/connectrpc/conformance/releases/tag/v1.0.9)
for your platform. Nothing here downloads them for you locally. Check the archive against the
release's `connectconformance_1.0.9_checksums.txt` before unpacking it, then either put
`connectconformance` on `PATH`, name it in `CONNECTCONFORMANCE_RUNNER`, or pass its path as
the first argument of `run.sh`:

```sh
export CONNECTCONFORMANCE_RUNNER=/path/to/connectconformance
```

`protoc` is taken from `PATH`, or from `PROTOC`. In CI,
`.github/actions/conformance-tools` installs pinned versions of both and verifies their
checksums.

The Protobuf modules are not checked in. `mix compile` (which `run.sh` runs) generates them
from `proto/` into `_build/proto/`, and again when the protos, `protoc` or the generators
change. See [proto/README.md](proto/README.md) for where the sources come from.

The harness builds against the sibling `grpc`, `grpc_server` and `grpc_core` directories, so
local library changes are used as is.

## Run everything

```sh
conformance/run.sh config/grpc.yaml                        # server: gRPC and gRPC-Web
CLIENT_ADAPTER=mint conformance/run.sh config/client.yaml  # client: gRPC, Mint
CLIENT_ADAPTER=gun  conformance/run.sh config/client.yaml  # client: gRPC, Gun
```

CI runs the ones that the changed paths affect; the mapping is in
`.github/workflows/conformance.yml`.

`run.sh` applies two lists when they exist: `config/<name>.skip.txt` names cases that are not
run, and `config/<name>.known_flaky.txt` cases that run but may fail. For the client, `<name>`
is `client.<adapter>`. The run exits 0 when every other case passes.

To see the real state, run without them:

```sh
SKIP= KNOWN_FLAKY= conformance/run.sh config/grpc.yaml
```

## Run one suite or case

Extra arguments go to the runner. `--run` takes a case name or a glob, where `**` matches
any number of path segments:

```sh
conformance/run.sh config/grpc.yaml --run 'Basic/**'
conformance/run.sh config/grpc.yaml --run 'Errors/**/unary/aborted' --trace
CLIENT_ADAPTER=gun conformance/run.sh config/client.yaml --run 'Timeouts/**' -v
```

`--trace` prints the full HTTP exchange of failing cases. A failing case prints its name,
which is also a pattern a list accepts.

## Shrink the lists

A skipped case is not run, so nothing reports that it started passing. After a library fix,
delete the group it addresses and run the config again.

Patterns match whole path segments, for example
`Errors/**/Protocol:PROTOCOL_GRPC/**/Codec:CODEC_PROTO/**/unary/aborted`. A `*` only works
as a full segment, so partial wildcards such as `Protocol:*` do not match.

## Coverage

Measured with connectconformance v1.0.9 on OTP 28 and Elixir 1.20:

| Run | Cases | Skipped | Run | of which may fail |
| --- | ---: | ---: | ---: | ---: |
| Server, `config/grpc.yaml` | 2220 | 854 | 1366 | 422 |
| Client, `config/client.yaml`, Mint | 1092 | 302 | 790 | 0 |
| Client, `config/client.yaml`, Gun | 1092 | 318 | 774 | 0 |

| Why | Server | Mint | Gun |
| --- | ---: | ---: | ---: |
| `grpc-status-details-bin` is padded | 784 | | |
| `:max_message_length` also limits sent messages | 66 | | |
| Unsupported gRPC-Web compression answered without the gRPC-Web content-type | 4 | | |
| `GRPC.RPCError` carries no headers or trailers | | 120 | 120 |
| Headers and trailers are maps: one value per repeated name | | 120 | 120 |
| No way to cancel a unary or server-streaming call | | 30 | 30 |
| Failed calls drop trailers and collapse repeated names (`gRPC Trailers`) | | 16 | 16 |
| Malformed or unusual replies reported differently | | 16 | 22 |
| Deadline reported as a reset or closed stream, timing dependent | | | 10 |

The 422 server cases that may fail belong to the same families as the padded ones. Whether a
value needs padding depends on its length, which changes between runs, so none of their
assertions are enforced. Fixing the padding restores 1206 server cases.

Not covered at all: the Connect protocol, which the library does not implement; the client over
gRPC-Web or HTTP/1.1; Connect GET; and the client's message receive limit, which is one
application-wide setting with no per-call option.

## Layout

- `proto/`: vendored protocol sources.
- `bin/server`, `bin/client`: launchers started by the runner.
- `lib/conformance/main.ex`, `service.ex`: server handshake and the conformance service.
- `lib/conformance/client/`: client program. `call.ex` performs one call through the public
  `GRPC.Stub` API and `main.ex` runs calls concurrently with a 25 second deadline each, so a
  call the library never finishes fails only its own case.
- `lib/conformance/message.ex`: builds structs from the maps the JSON codec decodes to.
- `lib/conformance/pinned_cert.ex`: trusts exactly the self-signed certificates the runner
  provides.
