defmodule CustomServer.MixProject do
  use Mix.Project

  def project do
    [
      app: :custom_server,
      version: "0.1.0",
      elixir: "~> 1.17",
      deps: deps()
    ]
  end

  def application do
    [extra_applications: [:logger]]
  end

  # A package of its own would depend on the Hex releases instead.
  defp deps do
    [
      {:grpc_server, path: "../../grpc_server", override: true},
      {:grpc, path: "../../grpc", override: true},
      {:grpc_core, path: "../../grpc_core", override: true},
      {:gun, "~> 2.8"},
      {:protobuf, "~> 0.17"},
      {:protobuf_generate, "~> 0.1.3", only: :dev, runtime: false}
    ]
  end
end
