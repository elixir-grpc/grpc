defmodule Connectrpc.Conformance.V1.Features do
  def decode(_bytes), do: %{supports_websocket: false}
end

defmodule Connectrpc.Conformance.V1.ConfigCase do
  def decode(_bytes), do: %{use_websocket: false}
end
