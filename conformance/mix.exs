defmodule Conformance.MixProject do
  use Mix.Project

  def project do
    [app: :conformance, version: "0.1.0", elixir: "~> 1.17"]
  end

  def application do
    [extra_applications: [:inets, :ssl, :public_key]]
  end
end
