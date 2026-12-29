defmodule Fixture.Request do
  @moduledoc false

  use Protobuf, full_name: "fixture.Request", protoc_gen_elixir_version: "0.16.0", syntax: :proto3

  field(:text, 1, type: :string)
end

defmodule Fixture.Reply do
  @moduledoc false

  use Protobuf, full_name: "fixture.Reply", protoc_gen_elixir_version: "0.16.0", syntax: :proto3

  field(:text, 1, type: :string)
end

defmodule Fixture.Greeter.Service do
  @moduledoc false

  use GRPC.Service, name: "fixture.Greeter", protoc_gen_elixir_version: "0.16.0"

  rpc(:Unary, Fixture.Request, Fixture.Reply)

  rpc(:Collect, stream(Fixture.Request), Fixture.Reply)

  rpc(:Expand, Fixture.Request, stream(Fixture.Reply))

  rpc(:Chat, stream(Fixture.Request), stream(Fixture.Reply))
end

defmodule Fixture.Greeter.Stub do
  @moduledoc false

  use GRPC.Stub, service: Fixture.Greeter.Service
end
