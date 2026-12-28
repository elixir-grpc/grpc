defmodule Conformance.MixProject do
  use Mix.Project

  def project do
    [
      app: :conformance,
      version: "0.1.0",
      elixir: "~> 1.17",
      deps: [
        {:grpc_core, path: "../grpc_core", override: true},
        {:grpc, path: "../grpc", override: true},
        {:protobuf, "~> 0.17.1"}
      ]
    ]
  end

  def application do
    [extra_applications: [:inets, :ssl, :public_key]]
  end
end
