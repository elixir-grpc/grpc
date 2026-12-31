# Connect conformance

This directory runs the [connectrpc/conformance](https://github.com/connectrpc/conformance)
suite against the Elixir gRPC library, as a server (`bin/server`) and as a client (`bin/client`).

The suite covers the gRPC and gRPC-Web server and both gRPC client adapters over
HTTP/2. All [4,404 configured cases](#coverage) run without skips or flaky allowances.
WebSocket streaming is not implemented or enabled.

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

To ignore any local exclusions, set both variables to empty strings.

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
| Server, `config/grpc.yaml` | 2220 | 0 | 2220 | 0 |
| Client, `config/client.yaml`, Mint | 1092 | 0 | 1092 | 0 |
| Client, `config/client.yaml`, Gun | 1092 | 0 | 1092 | 0 |

The 1,092 client cases run once per adapter.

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

## ORCA server interoperability

The server job also runs the [grpc-go interop client](https://github.com/grpc/grpc-go/blob/v1.85.0/interop/test_utils.go#L893-L989)
against an Elixir endpoint on an ephemeral loopback port. The `orca_per_rpc` case
checks the binary trailer. The `orca_oob` case changes the metrics twice and
checks the reports received by the Go load balancer over its subscription.

Run from the repository root with Go 1.26 and Elixir:

```sh
cd interop
GOBIN="$PWD/_build/bin" go install google.golang.org/grpc/interop/client@v1.85.0
mix deps.get
mix run --no-start script/orca.exs "$PWD/_build/bin/client"
```
