defmodule Connectrpc.Conformance.V1.ServerCompatRequest do
  def decode(_bytes), do: %{protocol: :PROTOCOL_UNSPECIFIED}
end
