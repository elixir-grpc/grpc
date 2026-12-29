defmodule GRPC.Protoc.Generator.ServiceTest do
  use ExUnit.Case, async: true

  alias GRPC.Protoc.CLI
  alias GRPC.Protoc.Generator.Service
  alias Google.Protobuf.MethodOptions
  alias Protobuf.Protoc.Context

  describe "generate/2" do
    test "generates service and stub modules by default" do
      {_module, content} = Service.generate(context(), service())

      assert content =~ "defmodule Helloworld.Greeter.Service do"
      assert content =~ "defmodule Helloworld.Greeter.Stub do"
      assert content =~ "use GRPC.Stub, service: Helloworld.Greeter.Service"
    end

    test "generates service module without stub when gen_stubs=false" do
      ctx = CLI.parse_params(context(), "gen_stubs=false")

      {_module, content} = Service.generate(ctx, service())

      assert content =~ "defmodule Helloworld.Greeter.Service do"
      refute content =~ "defmodule Helloworld.Greeter.Stub do"
      refute content =~ "use GRPC.Stub"
    end

    test "preserves idempotency with and without extensions and accepts absent options" do
      ctx = CLI.parse_params(context(), "gen_stubs=false")
      [method] = service().method
      extension = %Google.Api.HttpRule{pattern: {:get, "/v1/hello"}}
      extensions = %{{Google.Api.PbExtension, :http} => extension}

      methods = [
        %{method | name: "Read", options: %MethodOptions{idempotency_level: :NO_SIDE_EFFECTS}},
        %{method | name: "Write", options: %MethodOptions{idempotency_level: :IDEMPOTENT}},
        %{
          method
          | name: "Transcode",
            options: %MethodOptions{
              idempotency_level: :NO_SIDE_EFFECTS,
              __pb_extensions__: extensions
            }
        },
        %{method | name: "Default", options: %MethodOptions{}},
        %{method | name: "Absent", options: nil}
      ]

      {_module, content} = Service.generate(ctx, %{service() | name: "Options", method: methods})
      [{generated, _}] = Code.compile_string(content)
      [read, write, transcode, default, absent] = generated.__rpc_calls__()

      assert GRPC.Service.rpc_options(read, :__idempotency_level__) == :NO_SIDE_EFFECTS
      assert GRPC.Service.rpc_options(write, :__idempotency_level__) == :IDEMPOTENT
      assert GRPC.Service.rpc_options(transcode, :__idempotency_level__) == :NO_SIDE_EFFECTS

      assert GRPC.Service.rpc_options(transcode, :http) == %{
               type: Google.Api.PbExtension,
               value: extension
             }

      assert GRPC.Service.rpc_options(default) == %{}
      assert GRPC.Service.rpc_options(absent) == %{}
    end
  end

  describe "parse_params/2" do
    test "accepts gen_stubs=true and gen_stubs=false" do
      assert CLI.gen_stubs?(CLI.parse_params(context(), "gen_stubs=true"))
      refute CLI.gen_stubs?(CLI.parse_params(context(), "gen_stubs=false"))
      refute CLI.gen_stubs?(CLI.parse_params(context(), "gen_stubs=false,plugins=grpc"))
    end

    test "raises on invalid gen_stubs values" do
      assert_raise RuntimeError,
                   ~s(invalid value for gen_stubs option, expected "true" or "false", got: "maybe"),
                   fn ->
                     CLI.parse_params(context(), "gen_stubs=maybe")
                   end
    end
  end

  defp context do
    %Context{
      package: "helloworld",
      dep_type_mapping: %{
        ".helloworld.HelloRequest" => %{type_name: "Helloworld.HelloRequest"},
        ".helloworld.HelloReply" => %{type_name: "Helloworld.HelloReply"}
      }
    }
  end

  defp service do
    %Google.Protobuf.ServiceDescriptorProto{
      name: "Greeter",
      method: [
        %Google.Protobuf.MethodDescriptorProto{
          name: "SayHello",
          input_type: ".helloworld.HelloRequest",
          output_type: ".helloworld.HelloReply",
          options: %Google.Protobuf.MethodOptions{}
        }
      ]
    }
  end
end
