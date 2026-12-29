defmodule Mix.Tasks.Compile.ConformanceProto do
  @moduledoc false
  use Mix.Task.Compiler

  @protos for name <- ~w(client_compat config server_compat service),
              do: "connectrpc/conformance/v1/#{name}.proto"

  # Outside lib/, so generated modules are never checked in.
  def output, do: "_build/proto/#{Mix.env()}"

  @impl Mix.Task.Compiler
  def run(_args) do
    protoc =
      System.find_executable(System.get_env("PROTOC", "protoc")) ||
        Mix.raise("protoc not found: install it or set PROTOC (see README.md)")

    stamp = Path.join(output(), ".stamp")
    digest = digest(protoc)

    if File.read(stamp) == {:ok, digest} do
      {:noop, []}
    else
      File.rm_rf!(output())
      File.mkdir_p!(output())
      generate(protoc)
      File.write!(stamp, digest)
      {:ok, []}
    end
  end

  @impl Mix.Task.Compiler
  def clean, do: File.rm_rf!(output())

  # Everything the generated source depends on: the protos, protoc, both generators (the
  # service template is compiled into its module) and this file.
  defp digest(protoc) do
    {version, 0} = System.cmd(protoc, ["--version"])
    protos = "proto/**/*.proto" |> Path.wildcard() |> Enum.sort() |> Enum.map(&File.read!/1)

    generators =
      for app <- [:protobuf, :grpc_server],
          _ = Application.load(app),
          module <- Enum.sort(Application.spec(app, :modules)),
          String.contains?(Atom.to_string(module), ".Protoc.") do
        module.module_info(:md5)
      end

    inputs = :erlang.term_to_binary({version, protos, generators, File.read!(__ENV__.file)})
    :crypto.hash(:sha256, inputs) |> Base.encode16(case: :lower)
  end

  # protoc only parses the sources. The generators run here, from the builds under test:
  # protobuf's for the messages and this repository's for the services.
  defp generate(protoc) do
    descriptors = Path.join(output(), "descriptors.pb")

    args =
      ["-I", "proto", "--include_imports", "--descriptor_set_out=" <> descriptors] ++ @protos

    case System.cmd(protoc, args, stderr_to_stdout: true) do
      {_, 0} -> :ok
      {message, status} -> Mix.raise("protoc exited with #{status}: #{message}")
    end

    # The dependencies' modules are named at runtime: mix.exs is compiled before them.
    set = apply(Google.Protobuf.FileDescriptorSet, :decode, [File.read!(descriptors)])

    request =
      struct!(Google.Protobuf.Compiler.CodeGeneratorRequest,
        file_to_generate: @protos,
        proto_file: Enum.map(set.file, &with_method_options/1)
      )

    for generator <- [Protobuf.Protoc.CLI, GRPC.Protoc.CLI],
        file <- plugin(generator, request).file do
      path = Path.join(output(), file.name)
      File.mkdir_p!(Path.dirname(path))
      File.write!(path, file.content)
    end
  end

  # GRPC.Protoc.Generator.Service raises on a method without options, which is what protoc
  # sends for most methods.
  defp with_method_options(file) do
    services =
      for service <- file.service do
        empty = struct!(Google.Protobuf.MethodOptions)
        methods = Enum.map(service.method, &%{&1 | options: &1.options || empty})
        %{service | method: methods}
      end

    %{file | service: services}
  end

  # A plugin talks over standard input and output, so give it a device in memory.
  defp plugin(generator, %module{} = request) do
    input = IO.iodata_to_binary(module.encode(request))
    {:ok, device} = StringIO.open(input, encoding: :latin1)
    previous = Process.group_leader()
    Process.group_leader(self(), device)

    try do
      generator.main([])
    after
      Process.group_leader(self(), previous)
    end

    {:ok, {_, output}} = StringIO.close(device)
    apply(Google.Protobuf.Compiler.CodeGeneratorResponse, :decode, [output])
  end
end

defmodule Conformance.MixProject do
  use Mix.Project

  def project do
    [
      app: :conformance,
      version: "0.1.0",
      elixir: "~> 1.17",
      start_permanent: true,
      compilers: [:conformance_proto] ++ Mix.compilers(),
      elixirc_paths: ["lib", Mix.Tasks.Compile.ConformanceProto.output()],
      deps: deps()
    ]
  end

  def application do
    [extra_applications: [:logger, :crypto, :public_key]]
  end

  defp deps do
    [
      {:grpc_server, path: "../grpc_server", override: true},
      {:grpc, path: "../grpc", override: true},
      {:grpc_core, path: "../grpc_core", override: true},
      {:gun, "~> 2.8.0"},
      {:mint, "~> 1.9"},
      {:castore, "~> 1.0"},
      {:protobuf, "~> 0.17"},
      {:jason, "~> 1.4"}
    ]
  end
end
