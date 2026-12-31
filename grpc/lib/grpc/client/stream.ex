defmodule GRPC.Client.Stream do
  @moduledoc """
  A struct that *streaming* clients get from rpc function calls and use to send further requests.

  ## Fields

    * `:channel`           - `GRPC.Channel`, the channel established by client
    * `:payload`           - data used by adapter in a request
    * `:path`              - the request path to sent
    * `:request_mod`       - the request module, or nil for untyped protocols
    * `:response_mod`      - the response module, or nil for untyped protocols
    * `:codec`             - the codec
    * `:req_stream`        - indicates if request is streaming
    * `:res_stream`        - indicates if reply is streaming
  """

  defstruct channel: nil,
            service_name: nil,
            method_name: nil,
            grpc_type: nil,
            rpc: nil,
            payload: %{},
            path: nil,
            request_mod: nil,
            response_mod: nil,
            codec: GRPC.Codec.Proto,
            server_stream: nil,
            # TODO: it's better to get canceled status from adapter
            canceled: false,
            cancel_flag: nil,
            compressor: nil,
            accepted_compressors: [],
            headers: %{},
            __interface__: %{
              send_request: &__MODULE__.send_request/3,
              receive_data: &__MODULE__.receive_data/2
            }

  # Remote references do not keep an atomics resource alive. Once the
  # local holders have gone away, only the response itself remains.
  @doc false
  def flag_set?(nil), do: false
  def flag_set?(flag) when node(flag) == node(), do: :atomics.get(flag, 1) == 1
  def flag_set?(flag), do: on_flag_node(flag, fn -> flag_set?(flag) end, false)

  @doc false
  def set_flag(flag) when node(flag) == node(), do: :atomics.put(flag, 1, 1)
  def set_flag(flag), do: on_flag_node(flag, fn -> set_flag(flag) end, :ok)

  defp on_flag_node(flag, fun, expired) do
    :erpc.call(node(flag), fn ->
      try do
        fun.()
      rescue
        ArgumentError -> expired
      end
    end)
  end

  @doc false
  def put_payload(%{payload: payload} = stream, key, val) do
    payload = if payload, do: payload, else: %{}
    %{stream | payload: Map.put(payload, key, val)}
  end

  def put_headers(%{headers: existing} = stream, headers) do
    new_headers = Map.merge(existing, headers)
    %{stream | headers: new_headers}
  end

  def put_headers(stream, _) do
    stream
  end

  @doc false
  def drop_authorization(nil), do: []
  def drop_authorization(headers) when is_map(headers), do: Map.reject(headers, &authorization?/1)
  def drop_authorization(headers), do: Enum.reject(headers, &authorization?/1)

  defp authorization?({key, _value}), do: String.downcase(to_string(key)) == "authorization"

  @doc false
  def send_request(
        %{codec: codec, channel: %{adapter: adapter}, compressor: compressor} = stream,
        request,
        opts
      ) do
    encoded = codec.encode(request)
    send_end_stream = Keyword.get(opts, :end_stream) || false

    # Streaming sends return the stream, so an oversize message raises.
    with {:error, error} <- check_message_length(encoded), do: raise(error)

    # If compressor exists, compress is true by default
    compressor =
      if opts[:compress] == false do
        nil
      else
        compressor
      end

    adapter.send_data(stream, encoded,
      send_end_stream: send_end_stream,
      compressor: compressor
    )
  end

  # Checks an encoded message against `:max_message_length` before an adapter
  # sees it, so every adapter fails the same way. `GRPC.Message.to_data/2`
  # enforces the limit too, but the adapters match its result with `{:ok, ...} =`
  # and would crash.
  @doc false
  def check_message_length(encoded) do
    max_length = Application.get_env(:grpc, :max_message_length, Bitwise.bsl(1, 31))
    length = IO.iodata_length(encoded)

    if length > max_length do
      {:error,
       GRPC.RPCError.exception(
         status: :resource_exhausted,
         message:
           "Message to send is too large (#{length} bytes, the limit is #{max_length} bytes)"
       )}
    else
      :ok
    end
  end

  def receive_data(%{channel: %{adapter: adapter}} = stream, opts) do
    adapter.receive_data(stream, opts)
  end
end
