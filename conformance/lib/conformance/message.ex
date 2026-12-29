defmodule Conformance.Message do
  @moduledoc false

  # The library's JSON codec decodes to a plain map, on the server and the client, so the
  # struct is built here. The other codecs already give a struct.
  def cast(%module{} = message, module), do: message

  def cast(map, module) when is_map(map) do
    {:ok, message} = Protobuf.JSON.from_decoded(map, module)
    message
  end
end
