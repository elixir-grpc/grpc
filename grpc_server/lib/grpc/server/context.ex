defmodule GRPC.Server.Context do
  @moduledoc """
  What a server knows about one call, given to `GRPC.Server.invoke/4`.

  > #### Experimental API {: .warning}
  >
  > The fields of this struct may change in a future release.

    * `:transport` - the module that implements `GRPC.Server.Transport`. Required.
    * `:state` - the transport's own data for the call. The runtime passes it to
      every callback and returns it from `GRPC.Server.invoke/4`.
    * `:metadata` - request metadata as received: lowercase names, and `-bin`
      values still base64 encoded. Handlers read it with
      `GRPC.Stream.get_headers/1`.
    * `:peer` - `{address, port}` of the client, or `nil` when unknown.
    * `:cert` - the client's DER certificate, or `:undefined` without one.
    * `:deadline` - the `System.monotonic_time(:millisecond)` by which the call
      must end, or `nil` without a deadline.
    * `:local` - data for the handler and interceptors, in `stream.local`.
  """

  @moduledoc experimental: true

  @enforce_keys [:transport]
  defstruct transport: nil,
            state: nil,
            metadata: %{},
            peer: nil,
            cert: :undefined,
            deadline: nil,
            local: nil

  @type t :: %__MODULE__{
          transport: module(),
          state: term(),
          metadata: %{String.t() => String.t()},
          peer: {:inet.ip_address(), :inet.port_number()} | nil,
          cert: binary() | :undefined,
          deadline: integer() | nil,
          local: term()
        }
end
