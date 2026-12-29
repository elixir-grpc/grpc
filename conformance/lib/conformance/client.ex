defmodule Conformance.Client do
  @moduledoc false

  @adapters %{"mint" => GRPC.Client.Adapters.Mint, "gun" => GRPC.Client.Adapters.Gun}

  @doc """
  The client adapter named by `CONFORMANCE_CLIENT_ADAPTER`, which `bin/client --adapter` sets.

  The variable is required: a client run without it raises instead of testing an adapter
  nobody chose.
  """
  def adapter do
    name = System.fetch_env!("CONFORMANCE_CLIENT_ADAPTER")

    case Map.fetch(@adapters, name) do
      {:ok, adapter} ->
        adapter

      :error ->
        raise ArgumentError,
              "unknown CONFORMANCE_CLIENT_ADAPTER #{inspect(name)}, " <>
                "expected one of #{inspect(Map.keys(@adapters))}"
    end
  end
end
