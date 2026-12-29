defmodule CustomServer.ClientAdapter do
  @moduledoc """
  A `GRPC.Client.Adapter` for the example's protocol, so that generated stubs
  call `CustomServer.Listener`:

      GRPC.Stub.connect("127.0.0.1:50051", adapter: CustomServer.ClientAdapter)
  """

  @behaviour GRPC.Client.Adapter

  alias CustomServer.Wire

  @impl true
  def connect(channel, _opts), do: {:ok, %{channel | adapter_payload: %{}}}

  @impl true
  def disconnect(channel), do: {:ok, channel}

  @impl true
  def send_request(stream, message, opts) do
    stream = send_headers(stream, opts)
    send_data(stream, message, send_end_stream: true)
  end

  @impl true
  def send_headers(%{channel: channel} = stream, opts) do
    {:ok, socket} =
      :gen_tcp.connect(
        String.to_charlist(channel.host),
        channel.port,
        [recbuf: 65_536] ++ Wire.options()
      )

    metadata =
      channel.headers
      |> Map.new()
      |> Map.merge(Map.new(stream.headers))
      |> Map.merge(Map.new(opts[:metadata] || %{}))

    :ok = Wire.write(socket, {:call, stream.path, metadata, opts[:timeout] || :infinity})
    %{stream | payload: %{socket: socket}}
  end

  # A send to a call the server has ended fails; `receive_data/2` says why.
  @impl true
  def send_data(%{payload: %{socket: socket}} = stream, message, opts) do
    Wire.write(socket, {:message, IO.iodata_to_binary(message)})
    if opts[:send_end_stream], do: end_stream(stream), else: stream
  end

  @impl true
  def end_stream(%{payload: %{socket: socket}} = stream) do
    Wire.write(socket, :end)
    stream
  end

  @impl true
  def cancel(%{payload: %{socket: socket}}), do: :gen_tcp.close(socket)

  @impl true
  def receive_data(%{grpc_type: type} = stream, opts)
      when type in [:server_stream, :bidirectional_stream] do
    case read(stream, opts) do
      {:ok, {:headers, headers}} ->
        replies = replies(stream, opts)

        if opts[:return_headers] do
          {:ok, replies, %{headers: headers}}
        else
          {:ok, replies}
        end

      {:error, _} = error ->
        error
    end
  end

  def receive_data(stream, opts) do
    with {:ok, {:headers, headers}} <- read(stream, opts),
         {:ok, reply, trailers} <- read_unary(stream, opts, nil) do
      if opts[:return_headers] do
        {:ok, reply, %{headers: headers, trailers: trailers}}
      else
        {:ok, reply}
      end
    end
  end

  defp read_unary(stream, opts, reply) do
    case read(stream, opts) do
      {:ok, {:message, bytes}} ->
        read_unary(stream, opts, stream.codec.decode(bytes, stream.response_mod))

      {:ok, {:status, 0, _, _, trailers}} ->
        close(stream)
        {:ok, reply, trailers}

      {:ok, {:status, code, message, details, trailers}} ->
        close(stream)
        error = rpc_error(code, message, details)

        if opts[:return_headers] && opts[:return_error_metadata] do
          {:error, error, %GRPC.Client.ErrorMetadata{trailers: trailers}}
        else
          {:error, error}
        end

      {:error, _} = error ->
        error
    end
  end

  defp replies(stream, opts) do
    Stream.resource(
      fn -> :open end,
      fn
        :done ->
          {:halt, :done}

        :open ->
          case read(stream, opts) do
            {:ok, {:message, bytes}} ->
              {[{:ok, stream.codec.decode(bytes, stream.response_mod)}], :open}

            {:ok, {:status, 0, _, _, trailers}} ->
              close(stream)

              if opts[:return_headers] do
                {[{:trailers, trailers}], :done}
              else
                {:halt, :done}
              end

            {:ok, {:status, code, message, details, _trailers}} ->
              close(stream)
              {[{:error, rpc_error(code, message, details)}], :done}

            {:error, _} = error ->
              {[error], :done}
          end
      end,
      fn _ -> :ok end
    )
  end

  defp read(%{payload: %{socket: socket}} = stream, opts) do
    case Wire.read(socket, opts[:timeout] || :infinity) do
      {:ok, _} = ok ->
        ok

      {:error, reason} ->
        close(stream)
        {:error, transport_error(reason)}
    end
  end

  defp close(%{payload: %{socket: socket}}), do: :gen_tcp.close(socket)

  defp transport_error(:timeout),
    do: GRPC.RPCError.exception(:deadline_exceeded, "Deadline expired")

  defp transport_error(reason),
    do: GRPC.RPCError.exception(:unavailable, "Connection failed: #{inspect(reason)}")

  defp rpc_error(code, message, details) do
    error = GRPC.RPCError.exception(status: code, message: message)

    case details do
      [] -> error
      _ -> %{error | details: Enum.map(details, &Google.Protobuf.Any.decode/1)}
    end
  end
end
