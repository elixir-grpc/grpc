defmodule GRPC.Client.ErrorMetadata do
  @moduledoc """
  Response metadata of a failed call.

  A call made with both `return_headers: true` and `return_error_metadata: true`
  returns an error the server reported with `grpc-status` as a three element tuple:

      {:error, %GRPC.RPCError{}, %GRPC.Client.ErrorMetadata{headers: headers, trailers: trailers}} =
        Greeter.Stub.say_hello(channel, request,
          return_headers: true,
          return_error_metadata: true
        )

  Use `return_headers: :lists` instead of `true` to receive each name's values
  as a list in wire order, including repeated metadata.

  `trailers` is the block that carries the status. A server that fails a call
  before it sends headers sends that block only, so `headers` is then `%{}`.

  Errors raised by the client itself, such as an expired deadline or a lost
  connection, have no metadata and stay `{:error, %GRPC.RPCError{}}`. So handle
  both shapes.

  For client streaming and bidirectional streaming, give both options to
  `GRPC.Stub.recv/2`. In a reply stream, the error item takes the same shape.
  Client interceptors see the three element tuple too.

  The values can hold credentials, such as cookies, so `inspect/2` does not show
  them. Read the fields to get them.
  """

  defstruct headers: %{}, trailers: %{}

  @type t :: %__MODULE__{headers: map(), trailers: map()}

  # Results reach logs and crash reports through `inspect/2`, for example in a
  # `MatchError`.
  defimpl Inspect do
    def inspect(_metadata, _opts), do: "#GRPC.Client.ErrorMetadata<redacted>"
  end
end
