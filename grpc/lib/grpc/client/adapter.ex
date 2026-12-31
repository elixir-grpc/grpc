defmodule GRPC.Client.Adapter do
  @moduledoc """
  HTTP client adapter for GRPC.
  """
  alias GRPC.Client.Stream

  @callback connect(channel :: struct(), opts :: keyword()) ::
              {:ok, struct()} | {:error, any()}

  @callback validate_opts(opts :: keyword()) :: :ok | {:error, String.t()}

  @callback disconnect(channel :: struct()) :: {:ok, struct()} | {:error, any()}

  @callback send_request(stream :: Stream.t(), contents :: iodata(), opts :: keyword()) ::
              Stream.t()

  @doc """
  Check `GRPC.Stub.recv/2` for more context about the return types
  """
  @callback receive_data(stream :: Stream.t(), opts :: keyword()) ::
              GRPC.Stub.receive_data_return() | {:error, any()}

  @doc """
  This callback is used to open a stream connection to the server.
  Mostly used when the payload for this request is streamed.
  To send data using the open stream request, you should use `send_data/3`
  """
  @callback send_headers(stream :: Stream.t(), opts :: keyword()) :: Stream.t()

  @doc """
  This callback will be responsible to send data to the server on a stream
  request is open using `send_headers/2`
   Opts:
      - :send_end_stream (optional) - ends the request stream
  """
  @callback send_data(stream :: Stream.t(), message :: iodata(), opts :: keyword()) :: Stream.t()

  @doc """
  Similarly to the option sent on `send_data/2` - :send_end_stream -
  this callback will end request stream
  """
  @callback end_stream(stream :: Stream.t()) :: Stream.t()

  @doc """
  Cancel a stream in a streaming client.
  """
  @callback cancel(stream :: Stream.t()) :: :ok | {:error, any()}

  @doc """
  Returns the transport status of a connected channel and registers `watcher`.

  An adapter whose connection process stays alive while it reconnects sends
  `{:elixir_grpc, :transport, conn_pid, :up | :down}` on each later change, so that
  no new calls go to it in the meantime. A new watcher replaces the previous one.
  Adapters that send these messages to the process that called `connect/2` do
  not need this callback.
  """
  @callback watch_transport(channel :: struct(), watcher :: pid()) :: :up | :down

  @optional_callbacks validate_opts: 1, watch_transport: 2

  @doc false
  @spec transport_status(struct(), pid()) :: :up | :down
  def transport_status(%{adapter: adapter, adapter_payload: %{conn_pid: pid}} = channel, watcher)
      when is_pid(pid) do
    if function_exported?(adapter, :watch_transport, 2) do
      adapter.watch_transport(channel, watcher)
    else
      :up
    end
  end

  def transport_status(_channel, _watcher), do: :up

  @doc false
  @spec decode_reply(module(), binary(), module()) :: {:ok, term()} | {:error, %GRPC.RPCError{}}
  def decode_reply(codec, message, response_module) do
    {:ok, codec.decode(message, response_module)}
  rescue
    _ -> {:error, GRPC.RPCError.exception(GRPC.Status.internal(), "Failed to decode response")}
  end

  # A client-streaming call can choose its header format at recv/2, after
  # Mint has already received both blocks. Keep repeated values until then.
  # Protocol fields such as grpc-status and grpc-encoding stay scalar.
  @doc false
  def decode_headers(headers) do
    decoded = GRPC.Transport.HTTP2.decode_headers(headers)

    if is_list(headers) and length(headers) > map_size(decoded) do
      headers
      |> Enum.group_by(&elem(&1, 0))
      |> Enum.reduce(decoded, fn
        {"grpc-" <> _, _}, acc ->
          acc

        {name, [_, _ | _] = fields}, acc ->
          values =
            Enum.map(fields, fn field ->
              GRPC.Transport.HTTP2.decode_headers([field])[name]
            end)

          Map.put(acc, name, values)

        _, acc ->
          acc
      end)
    else
      decoded
    end
  end

  @doc false
  def response_headers(nil, _format), do: nil

  def response_headers(headers, :lists) do
    Map.new(headers, fn {key, value} -> {key, List.wrap(value)} end)
  end

  def response_headers(headers, _format) do
    Map.new(headers, fn
      {key, values} when is_list(values) -> {key, List.last(values)}
      pair -> pair
    end)
  end

  # An error the server reported keeps its metadata beside it, not in
  # `GRPC.RPCError`, so the client works with any `grpc_core` it depends on.
  # Both options are needed: callers that pass `return_headers: true` alone
  # match `{:error, error}`.
  @doc false
  @spec scope_error_metadata(result, keyword()) :: result | {:error, GRPC.RPCError.t()}
        when result: term()
  def scope_error_metadata({:error, error, %GRPC.Client.ErrorMetadata{} = metadata}, opts) do
    format = opts[:return_headers]

    if format && opts[:return_error_metadata] do
      {:error, error,
       %{
         metadata
         | headers: response_headers(metadata.headers, format),
           trailers: response_headers(metadata.trailers, format)
       }}
    else
      {:error, error}
    end
  end

  def scope_error_metadata(result, _opts), do: result

  # Calls an adapter's connection process without leaking the request in the exit.
  #
  # When `GenServer.call/3` exits (the connection process is busy past the call
  # timeout, or dead), the exit reason embeds the call message: for request calls
  # that is the request headers, including credentials such as `authorization`,
  # and the encoded body. That reason is logged by `GRPC.Telemetry.client_span/3`,
  # carried in `[:grpc, :client, :rpc, :exception]` metadata, and ends up in crash
  # reports, so headers and bodies are replaced with `:redacted` before the exit
  # propagates. The shape `{reason, {GenServer, :call, [server, message, timeout]}}`
  # and the path are kept, so callers matching on it are unaffected.

  @doc false
  @spec call(GenServer.server(), term(), timeout()) :: term()
  def call(server, message, timeout \\ 5_000) do
    GenServer.call(server, message, timeout)
  catch
    :exit, reason -> :erlang.raise(:exit, redact(reason), __STACKTRACE__)
  end

  @doc false
  @spec redact(term()) :: term()
  def redact({reason, {GenServer, :call, [server, message | rest]}}),
    do: {reason, {GenServer, :call, [server, redact_message(message) | rest]}}

  def redact(reason), do: reason

  # Gun: GRPC.Client.Adapters.Gun.ConnectionProcess
  defp redact_message({:request, path, _headers, _body, deadline}),
    do: {:request, path, :redacted, :redacted, deadline}

  defp redact_message({:open_stream, path, _headers, deadline}),
    do: {:open_stream, path, :redacted, deadline}

  defp redact_message({:send_data, stream_ref, fin, _data}),
    do: {:send_data, stream_ref, fin, :redacted}

  # Mint: GRPC.Client.Adapters.Mint.ConnectionProcess
  defp redact_message({:request, method, path, _headers, _body, opts}),
    do: {:request, method, path, :redacted, :redacted, opts}

  defp redact_message({:stream_body, request_ref, _body}),
    do: {:stream_body, request_ref, :redacted}

  defp redact_message(message), do: message
end
