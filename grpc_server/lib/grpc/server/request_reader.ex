defmodule GRPC.Server.RequestReader do
  @moduledoc false
  # Turns what a transport received into what a handler takes: it reads the body,
  # unframes, decompresses, decodes and applies the transcoding routes.

  alias GRPC.RPCError
  alias GRPC.Server.Transcode

  # A request stream is returned unread: frames are pulled as the handler asks.
  def read(%{rpc: {_, {_, request_stream?}, _, _}} = stream), do: read(request_stream?, stream)

  defp read(
         false,
         %{
           rpc: rpc,
           request_mod: req_mod,
           codec: codec,
           adapter: adapter,
           payload: payload,
           access_mode: :http_transcoding
         }
       ) do
    {:ok, data} = adapter.read_body(payload)
    rule = GRPC.Service.rpc_options(rpc, :http) || %{value: %{}}
    bindings = adapter.get_bindings(payload)
    qs = adapter.get_qs(payload)

    with {:ok, request_body} <- decode_transcoded_body(codec, data, req_mod),
         {:ok, request} <- Transcode.map_request(rule.value, request_body, bindings, qs, req_mod) do
      {:ok, request}
    else
      # Only an RPCError becomes a reply; any other error would end the
      # request with an empty 204.
      {:error, %Protobuf.JSON.DecodeError{} = error} ->
        {:error, RPCError.exception(:invalid_argument, Exception.message(error))}

      resp = {:error, _} ->
        resp
    end
  end

  defp read(false, %{is_preflight?: true}), do: {:ok, []}

  defp read(
         false,
         %{request_mod: req_mod, codec: codec, adapter: adapter, payload: payload} = stream
       ) do
    {:ok, data} = adapter.read_body(payload)

    with {:ok, body} <- unpack_body(codec, data),
         {:ok, message} <- validate_message(stream, body) do
      decode_request(codec, message, req_mod)
    end
  end

  # Transcoding maps one request message from the path, query and body. A request
  # stream has no such mapping, and decoding its frames alone would drop the path
  # bindings (GHSA-xc5v-89vq-hv5m).
  defp read(true, %{access_mode: :http_transcoding}) do
    {:error, RPCError.exception(:unimplemented, "A request stream cannot be transcoded")}
  end

  defp read(true, %{adapter: adapter, payload: payload} = stream) do
    reading_stream =
      adapter.reading_stream(payload)
      |> Elixir.Stream.map(fn {flag, message} ->
        check_message_length!(message)
        decode_stream_message!(stream, flag, message)
      end)

    {:ok, reading_stream}
  end

  defp unpack_body(codec, data) do
    if function_exported?(codec, :unpack_from_channel, 1) do
      {:ok, codec.unpack_from_channel(data)}
    else
      {:ok, data}
    end
  rescue
    error -> {:error, internal_error("Could not decode the request body: ", error)}
  end

  defp validate_message(_stream, <<>>),
    do: {:error, RPCError.exception(:unimplemented, "A unary call takes one message, got none")}

  defp validate_message(stream, body) do
    # from_data/2 knows only :max_message_length, so the receive limit is checked around it.
    with :ok <- check_declared_length(body) do
      parse_message(stream, body)
    end
  end

  defp parse_message(stream, body) do
    case GRPC.Message.from_data(stream, body) do
      {:ok, message, <<>>} ->
        with :ok <- check_decompressed_length(message), do: {:ok, message}

      {:ok, _message, <<_flag, length::32, _::binary-size(length), _::binary>>} ->
        {:error, RPCError.exception(:unimplemented, "A unary call takes one message, got more")}

      {:ok, _message, _not_a_message} ->
        {:error, RPCError.exception(:internal, "The request has bytes after its message")}

      {:trailers, _trailers, _rest} ->
        {:error, RPCError.exception(:internal, "A request cannot carry a trailers frame")}

      {:error, _error} = error ->
        error
    end
  end

  defp decode_request(codec, data, req_mod) do
    {:ok, codec.decode(data, req_mod)}
  rescue
    error -> {:error, internal_error("Could not decode the request message: ", error)}
  end

  defp decode_stream_message!(%{codec: codec, request_mod: req_mod} = stream, flag, message) do
    case decode_request(codec, decompress!(stream, flag, message), req_mod) do
      {:ok, request} -> request
      {:error, error} -> raise error
    end
  end

  defp decompress!(_stream, 0, message), do: message

  defp decompress!(%{compressor: nil}, 1, _message),
    do: raise_internal!("The compressed flag is set, but grpc-encoding names no compressor")

  defp decompress!(%{compressor: compressor}, 1, message) do
    message = compressor.decompress(message)

    case check_decompressed_length(message) do
      :ok -> message
      {:error, error} -> raise error
    end
  rescue
    error in RPCError -> reraise error, __STACKTRACE__
    error -> raise internal_error("Could not decompress the request message: ", error)
  end

  defp decompress!(_stream, flag, _message) when flag in [:trailers, 0x80],
    do: raise_internal!("A request cannot carry a trailers frame")

  defp decompress!(_stream, flag, _message),
    do: raise_internal!("A request message cannot have flag #{flag}")

  defp raise_internal!(message), do: raise(RPCError, status: :internal, message: message)

  defp internal_error(prefix, error) do
    reason = error |> Exception.message() |> String.replace(~r/\s+/, " ") |> String.trim()
    RPCError.exception(:internal, prefix <> reason)
  end

  defp check_message_length!(message) do
    if error = GRPC.Server.message_too_large(byte_size(message)), do: raise(error)
  end

  defp check_declared_length(<<_flag::8, length::32, _::binary>>) do
    case GRPC.Server.message_too_large(length) do
      nil -> :ok
      error -> {:error, error}
    end
  end

  defp check_declared_length(_body), do: :ok

  # Without the server setting a compressed message is bounded by its size on the wire
  # only, as before, and by the compressor's own limit.
  defp check_decompressed_length(message) do
    with limit when limit != nil <-
           Application.get_env(:grpc, :server_max_receive_message_length),
         %RPCError{} = error <- GRPC.Server.message_too_large(byte_size(message)) do
      {:error, error}
    else
      _within_limit -> :ok
    end
  end

  # A body the codec can't parse is the client's error, not the server's.
  defp decode_transcoded_body(codec, data, req_mod) do
    {:ok, codec.decode(data, req_mod)}
  rescue
    error -> {:error, RPCError.exception(:invalid_argument, Exception.message(error))}
  end
end
