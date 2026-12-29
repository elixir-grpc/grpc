defmodule GRPC.Server.Adapter do
  @moduledoc """
  HTTP server adapter for GRPC: a listener that `GRPC.Server` starts and stops
  and that reads gRPC requests, such as `GRPC.Server.Adapters.Cowboy`.

  A server that owns its listener and wire format implements
  `GRPC.Server.Transport` instead, and needs none of these callbacks.
  """

  @callback start(
              atom(),
              %{String.t() => [module()]},
              port :: non_neg_integer(),
              opts :: keyword()
            ) ::
              {atom(), any(), non_neg_integer()}

  @callback stop(atom(), %{String.t() => [module()]}) :: :ok | {:error, :not_found}

  @callback send_reply(state :: map(), content :: binary(), opts :: keyword()) :: any()

  @callback send_headers(state :: map(), headers :: map()) :: any()
end
