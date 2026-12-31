if Code.ensure_loaded?(:gun) do
  defmodule GRPC.Client.Adapters.Gun do
    @moduledoc """
    A client adapter using Gun.

    `conn_pid` stores the adapter-managed connection process pid and per-request
    `stream_ref` values are stored in `GRPC.Client.Stream`.

    This adapter requires a compatible version of `:gun` to use. Add `:gun` to
    your project's dependencies, then recompile `:grpc`:

    ```shell
    mix deps.clean grpc
    mix deps.compile grpc
    ```

    ## Options

    Options in `:adapter_opts` that this adapter reads itself, besides the ones Gun takes:

      * `:response_window` - bytes of a response the adapter reads ahead of the
        caller, per stream (default: `1_048_576`). The least value is `16_384`, one
        HTTP/2 frame. Gun counts the window in DATA frames, `ceil(window / 16_384)`
        of them. Gun stops sending the stream's window updates once that many
        frames are unread, and the adapter reopens the window as the caller takes
        messages, so a slow consumer slows the server instead of filling memory.
        `:infinity` turns the limit off.

    The window limits bytes more than entries. After the frame count is used up,
    the peer can still fill what is left of the HTTP/2 stream window. Gun's
    stream window is set to `:response_window` unless `:http2_opts` gives
    `:initial_stream_window_size`, and cowlib adds 65,535 bytes each time Gun
    reopens it (`cow_http2_machine:ensure_window/3`, option
    `stream_window_margin_size`). The queue therefore holds at most
    `ceil(window / 16_384)` frames of 16 KiB, plus `window + 65_535` bytes.
    Each queued entry is one DATA frame. A server that sends one small message
    per frame fills those bytes with many small entries, for example about 16,000
    entries of 8 bytes for a 64 KiB window. A larger `max_frame_size_received` in
    `:http2_opts` raises the byte limit in the same way.

    A message larger than the window still arrives in full, because each read of
    a frame reopens the window. A stream window under one frame would stall
    cowlib senders, which hold data back when the stream window is under 16,384
    bytes and the data does not fit. A WINDOW_UPDATE would restart such a
    stream. Gun sends none before it receives data. A held-back stream sends
    none. The adapter therefore also rejects
    `http2_opts: %{initial_stream_window_size: n}` when `n` is not an integer,
    or is under `16_384`. The option is the stream window that Gun announces, so
    the check does not depend on `:response_window`.

    `initial_connection_window_size` has no such floor. A cowlib sender holds
    data back only when the stream window is under 16,384 bytes. The adapter
    rejects a value that is not an integer, or is under `65_535`, for another
    reason: cowlib subtracts 65,535 in `cow_http2_machine:common_preface/1`, and
    `update_window/2` raises `FunctionClauseError`, so the connection does not
    open.
    """

    @behaviour GRPC.Client.Adapter

    alias GRPC.Client.Adapter
    alias GRPC.Client.Adapters.Gun.ConnectionProcess
    alias GRPC.Client.Retry.Attempt

    @default_tcp_opts [nodelay: true]
    @max_retries 100
    # Default of `:response_window`, in bytes.
    @default_response_window 1_048_576
    # One frame. A smaller window stalls a cowlib peer, which holds data back
    # while the stream window is under 16,384 bytes and the data does not fit.
    @min_response_window 16_384
    # The HTTP/2 default connection window. cowlib crashes below it.
    @min_connection_window 65_535

    @impl true
    def validate_opts(opts) when is_list(opts) do
      http2_opts = Keyword.get(opts, :http2_opts)

      with :ok <- validate_response_window(opts),
           :ok <- validate_stream_window(http2_opts) do
        validate_connection_window(http2_opts)
      end
    end

    defp validate_response_window(opts) do
      case Keyword.get(opts, :response_window, @default_response_window) do
        :infinity ->
          :ok

        window when is_integer(window) and window >= @min_response_window ->
          :ok

        other ->
          {:error,
           ":response_window must be :infinity or an integer of at least " <>
             "#{@min_response_window} bytes (one HTTP/2 frame), got: #{inspect(other)}"}
      end
    end

    # `:http2_opts` is a map, as Gun takes it. Gun checks its other keys.
    defp validate_stream_window(%{initial_stream_window_size: window}) do
      if is_integer(window) and window >= @min_response_window do
        :ok
      else
        {:error,
         "http2_opts :initial_stream_window_size must be an integer of at least " <>
           "#{@min_response_window} bytes (one HTTP/2 frame), got: #{inspect(window)}. " <>
           "A cowlib peer holds data back while the stream window is under " <>
           "#{@min_response_window} bytes and the data does not fit."}
      end
    end

    defp validate_stream_window(_http2_opts), do: :ok

    # cowlib subtracts 65,535, the protocol default of the connection window, in
    # `cow_http2_machine:common_preface/1`. `update_window/2` raises
    # `FunctionClauseError` for a smaller value.
    defp validate_connection_window(%{initial_connection_window_size: window}) do
      if is_integer(window) and window >= @min_connection_window do
        :ok
      else
        {:error,
         "http2_opts :initial_connection_window_size must be an integer of at least " <>
           "#{@min_connection_window} bytes (the HTTP/2 default), got: #{inspect(window)}. " <>
           "cowlib crashes when it opens a connection with a smaller value."}
      end
    end

    defp validate_connection_window(_http2_opts), do: :ok

    @impl true
    def connect(channel, opts) when is_list(opts) do
      # handle opts as a map due to :gun.open
      opts = Map.new(opts)

      case channel do
        %{scheme: "https"} -> connect_securely(channel, opts)
        _ -> connect_insecurely(channel, opts)
      end
    end

    defp connect_securely(%{cred: %{ssl: ssl}} = channel, opts) do
      transport_opts = Map.get(opts, :transport_opts) || []

      tls_opts = Keyword.merge(ssl, transport_opts)

      open_opts =
        opts
        |> Map.delete(:transport_opts)
        |> Map.merge(%{
          transport: :ssl,
          protocols: [:http2],
          tcp_opts: @default_tcp_opts,
          tls_opts: tls_opts
        })

      do_connect(channel, open_opts)
    end

    defp connect_insecurely(channel, opts) do
      opts =
        Map.update(
          opts,
          :http2_opts,
          %{settings_timeout: :infinity},
          &Map.put(&1, :settings_timeout, :infinity)
        )

      transport_opts = Map.get(opts, :transport_opts) || []

      tcp_opts = Keyword.merge(@default_tcp_opts, transport_opts)

      open_opts =
        opts
        |> Map.delete(:transport_opts)
        |> Map.merge(%{transport: :tcp, protocols: [:http2], tcp_opts: tcp_opts})

      do_connect(channel, open_opts)
    end

    defp do_connect(channel, open_opts) do
      # `:retry` and `:retry_fun` given in `:adapter_opts` take precedence.
      open_opts =
        %{retry: @max_retries, retry_fun: &__MODULE__.retry_fun/2}
        |> Map.merge(open_opts)
        |> Map.update(:http2_opts, %{notify_settings_changed: true}, fn opts ->
          Map.put(opts, :notify_settings_changed, true)
        end)
        |> put_response_window()

      case ConnectionProcess.connect(channel, open_opts) do
        {:ok, adapter_payload} ->
          {:ok, Map.put(channel, :adapter_payload, adapter_payload)}

        {:error, reason} ->
          {:error, reason}
      end
    end

    # Unless `:http2_opts` says otherwise, Gun's stream window is the response window.
    # Gun withholds the stream's WINDOW_UPDATE once the `flow` is used up, but the
    # peer may still fill what is left of the stream window.
    defp put_response_window(open_opts) do
      window = Map.get(open_opts, :response_window, @default_response_window)
      open_opts = Map.put(open_opts, :response_window, window)

      if window == :infinity do
        open_opts
      else
        Map.update!(open_opts, :http2_opts, &Map.put_new(&1, :initial_stream_window_size, window))
      end
    end

    @impl true
    def disconnect(%{adapter_payload: %{conn_pid: conn_pid}} = channel)
        when is_pid(conn_pid) do
      :ok = ConnectionProcess.disconnect(conn_pid)
      {:ok, %{channel | adapter_payload: %{conn_pid: nil}}}
    end

    def disconnect(%{adapter_payload: %{conn_pid: nil}} = channel) do
      {:ok, channel}
    end

    @impl true
    def send_request(stream, message, opts) do
      deadline = deadline(opts[:timeout])

      case do_send_request(stream, message, opts, deadline) do
        {:ok, stream_ref, response_pid} ->
          stream
          |> GRPC.Client.Stream.put_payload(:stream_ref, stream_ref)
          |> GRPC.Client.Stream.put_payload(:response_pid, response_pid)
          |> GRPC.Client.Stream.put_payload(:deadline, deadline)

        {:error, reason} ->
          put_request_error(stream, reason)
      end
    end

    defp do_send_request(
           %{channel: %{adapter_payload: %{conn_pid: conn_pid}}, path: path} = stream,
           message,
           opts,
           deadline
         ) do
      headers = Adapter.request_headers(stream, opts)
      {:ok, data, _} = GRPC.Message.to_data(message, opts)

      case call_connection(conn_pid, fn ->
             ConnectionProcess.request(conn_pid, path, headers, data, deadline)
           end) do
        {:ok, %{stream_ref: stream_ref, response_pid: response_pid}} ->
          {:ok, stream_ref, response_pid}

        {:error, reason} ->
          {:error, reason}
      end
    end

    @impl true
    def send_headers(
          %{channel: %{adapter_payload: %{conn_pid: conn_pid}}, path: path} = stream,
          opts
        ) do
      deadline = deadline(opts[:timeout])
      headers = GRPC.Transport.HTTP2.client_headers_without_reserved(stream, opts)

      case call_connection(conn_pid, fn ->
             ConnectionProcess.open_stream(conn_pid, path, headers, deadline)
           end) do
        {:ok, %{stream_ref: stream_ref, response_pid: response_pid}} ->
          stream
          |> GRPC.Client.Stream.put_payload(:stream_ref, stream_ref)
          |> GRPC.Client.Stream.put_payload(:response_pid, response_pid)
          |> GRPC.Client.Stream.put_payload(:deadline, deadline)

        {:error, reason} ->
          put_request_error(stream, reason)
      end
    end

    # A failed `send_request/3`, `send_headers/2` or `send_data/3` leaves the error
    # in the payload, and `receive_data/2` returns it.
    @impl true
    def send_data(%{payload: %{request_error: _}} = stream, _message, _opts), do: stream

    def send_data(%{channel: channel, payload: %{stream_ref: stream_ref}} = stream, message, opts) do
      conn_pid = channel.adapter_payload[:conn_pid]
      fin = if opts[:send_end_stream], do: :fin, else: :nofin
      {:ok, data, _} = GRPC.Message.to_data(message, opts)

      stream_data(stream, conn_pid, stream_ref, fin, data)
    end

    @impl true
    def end_stream(%{payload: %{request_error: _}} = stream), do: stream

    def end_stream(%{channel: channel, payload: %{stream_ref: stream_ref}} = stream) do
      conn_pid = channel.adapter_payload[:conn_pid]

      stream_data(stream, conn_pid, stream_ref, :fin, "")
    end

    defp stream_data(stream, conn_pid, stream_ref, fin, data) do
      case call_connection(conn_pid, fn ->
             ConnectionProcess.send_data(conn_pid, stream_ref, fin, data)
           end) do
        :ok -> stream
        {:error, reason} -> put_request_error(stream, reason)
      end
    end

    @impl true
    def cancel(%{payload: %{request_error: _}}), do: :ok

    def cancel(stream) do
      %{
        channel: %{adapter_payload: %{conn_pid: conn_pid}},
        payload: %{stream_ref: stream_ref}
      } = stream

      ConnectionProcess.cancel(conn_pid, stream_ref)
    end

    @impl true
    def receive_data(%{payload: %{request_error: error}}, _opts), do: {:error, error}

    def receive_data(
          %{server_stream: true} = stream,
          opts
        ) do
      %{payload: payload} = stream
      deadline = receive_deadline(payload, opts)

      case recv_headers(payload, deadline, stream.codec) do
        {:ok, headers, :fin} ->
          handle_fin_response(headers, opts)

        {:ok, headers, :nofin} ->
          handle_streaming_nofin_response(stream, headers, opts, deadline)

        {:error, _} = error ->
          error
      end
    end

    def receive_data(stream, opts) do
      %{payload: payload} = stream
      deadline = receive_deadline(payload, opts)

      case recv_headers(payload, deadline, stream.codec) do
        {:ok, headers, :fin} ->
          with :ok <- headers |> parse_trailers(%{}) |> Adapter.scope_error_metadata(opts) do
            GRPC.Client.UnaryBody.missing_message()
          end

        {:ok, headers, :nofin} ->
          handle_nofin_response(payload, stream, headers, opts, deadline)

        {:error, _} = error ->
          error
      end
    end

    defp handle_fin_response(headers, opts) do
      # Trailers-only response: headers contain trailers, check status
      with :ok <- headers |> parse_trailers(%{}) |> Adapter.scope_error_metadata(opts) do
        if opts[:return_headers] do
          {:ok, [], %{headers: Adapter.response_headers(headers, opts[:return_headers])}}
        else
          {:ok, []}
        end
      end
    end

    defp handle_streaming_nofin_response(stream, headers, opts, deadline) do
      response = response_stream(stream, headers, opts, deadline)

      if opts[:return_headers] do
        {:ok, response, %{headers: Adapter.response_headers(headers, opts[:return_headers])}}
      else
        {:ok, response}
      end
    end

    defp handle_nofin_response(payload, stream, headers, opts, deadline) do
      # Regular response: fetch body and trailers
      with {:ok, body, trailers} <- recv_body(stream, payload, deadline),
           {:ok, response, embedded_trailers} <-
             stream
             |> parse_response(headers, body, trailers)
             |> Adapter.scope_error_metadata(opts) do
        if opts[:return_headers] do
          all_trailers = Map.merge(trailers, embedded_trailers)

          {
            :ok,
            response,
            %{
              headers: Adapter.response_headers(headers, opts[:return_headers]),
              trailers: Adapter.response_headers(all_trailers, opts[:return_headers])
            }
          }
        else
          {:ok, response}
        end
      end
    end

    defp recv_headers(%{response_pid: response_pid}, deadline, codec) do
      case await(response_pid, deadline, codec) do
        {:response, headers, fin} ->
          {:ok, headers, fin}

        {:error, _} = error ->
          error

        other ->
          {:error,
           GRPC.RPCError.exception(
             GRPC.Status.unknown(),
             "unexpected when waiting for headers: #{inspect(other)}"
           )}
      end
    end

    defp recv_data_or_trailers(%{response_pid: response_pid}, deadline, codec) do
      case await(response_pid, deadline, codec) do
        data = {:data, _, _} ->
          data

        trailers = {:trailers, _} ->
          trailers

        {:error, _} = error ->
          error

        other ->
          {:error,
           GRPC.RPCError.exception(
             GRPC.Status.unknown(),
             "unexpected when waiting for data: #{inspect(other)}"
           )}
      end
    end

    defp await(response_pid, deadline, codec) do
      case GRPC.Client.Adapters.Gun.StreamResponseProcess.await(response_pid, deadline) do
        {:response, fin, status, headers} ->
          with :ok <- GRPC.Client.HTTPStatus.check(status, headers, codec) do
            record_response(fin, headers)
            {:response, Adapter.decode_headers(headers), fin}
          else
            error ->
              Attempt.response_started()
              error
          end

        data = {:data, _, _} ->
          data

        trailers = {:trailers, _} ->
          trailers

        {:error, :timeout} ->
          deadline_exceeded()

        # Connection-level failures are UNAVAILABLE per the gRPC status spec:
        # the RPC never completed on a live connection, so callers can safely
        # retry (deadline errors above stay DEADLINE_EXCEEDED).
        {:error, {:connection_error, :closed}} when is_integer(deadline) ->
          if deadline <= System.monotonic_time(:millisecond) do
            deadline_exceeded()
          else
            Attempt.failed(:transport)
            connection_error(:closed)
          end

        {:error, {:connection_error, msg}} ->
          Attempt.failed(:transport)
          connection_error(msg)

        {:error, {:stream_error, msg}} ->
          GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :stream_error)

          Attempt.failed(reset_origin(msg))

          status =
            case msg do
              {:stream_error, :refused_stream, _} -> GRPC.Status.unavailable()
              _ -> GRPC.Status.internal()
            end

          {:error, GRPC.RPCError.exception(status, "stream_error: #{inspect(msg)}")}

        # Gun's own way to report a gone connection, e.g. `{:down, :normal}`
        {:error, {reason, msg}} when reason in [:down, :noproc, :normal, :shutdown] ->
          Attempt.failed(:transport)
          connection_error({reason, msg})

        {:error, {reason, msg}} ->
          {:error,
           GRPC.RPCError.exception(GRPC.Status.unknown(), "#{inspect(reason)}: #{inspect(msg)}")}

        other ->
          {:error,
           GRPC.RPCError.exception(
             GRPC.Status.unknown(),
             "unexpected message when waiting for server: #{inspect(other)}"
           )}
      end
    end

    # A block with a status that ends the stream is a trailers-only response. Any
    # other block starts the response, after which the call cannot be retried.
    defp record_response(fin, headers) do
      if fin == :fin and List.keymember?(headers, "grpc-status", 0) do
        Attempt.record(%Attempt{headers?: false, origin: :remote, trailers: headers})
      else
        Attempt.response_started()
      end
    end

    # Gun reports its own protocol errors on a stream the same way as a reset, and
    # a lost connection as an error on each of its streams.
    defp reset_origin({:stream_error, _, :"Stream reset by server."}), do: :remote
    defp reset_origin(:closed), do: :transport
    defp reset_origin({:goaway, _, _}), do: :transport
    defp reset_origin(_), do: :unknown

    def retry_fun(retries, _opts) do
      curr = @max_retries - retries + 1

      # Gun starts over at the first attempt after each drop. A short first delay
      # redials soon after a GOAWAY, while calls fail with UNAVAILABLE, and still
      # spaces out the redials of a connection that drops as soon as it is up.
      timeout =
        cond do
          curr == 1 -> 100
          curr < 11 -> :math.pow(1.6, curr - 1) * 1000
          true -> 120_000
        end

      jitter =
        if function_exported?(:rand, :uniform_real, 0) do
          (:rand.uniform_real() - 0.5) / 2.5
        else
          (:rand.uniform() - 0.5) / 2.5
        end

      timeout = round(timeout + jitter * timeout)
      %{retries: retries - 1, timeout: timeout}
    end

    defp recv_body(stream, stream_payload, deadline) do
      recv_body(stream, stream_payload, [], 0, GRPC.Client.UnaryBody.new(), deadline)
    end

    defp recv_body(stream, stream_payload, acc, size, frames, deadline) do
      case recv_data_or_trailers(stream_payload, deadline, stream.codec) do
        {:data, fin, data} ->
          acc = [acc, data]
          new_size = size + byte_size(data)

          with :ok <- check_body_prefix(stream, acc, size, new_size),
               {:ok, frames} <- check_single_message(stream, frames, data, new_size) do
            case fin do
              :fin -> missing_status()
              :nofin -> recv_body(stream, stream_payload, acc, new_size, frames, deadline)
            end
          end

        {:trailers, trailers} ->
          body = IO.iodata_to_binary(acc)
          {:ok, body, Adapter.decode_headers(trailers)}

        err ->
          err
      end
    end

    # Checks the length prefix in the chunk that completes it. A reply over
    # `:max_message_length` is not read to the end: the request is cancelled, which
    # resets the HTTP/2 stream, and the call fails with RESOURCE_EXHAUSTED. A codec
    # that packs the body for the channel (gRPC-web text) hides the prefix until the
    # whole body is unpacked, so it is checked later in `parse_response/4`.
    defp check_body_prefix(%{codec: codec} = stream, acc, size, new_size)
         when size < 5 and new_size >= 5 do
      if function_exported?(codec, :unpack_from_channel, 1) do
        :ok
      else
        case GRPC.Client.MessageLimit.check_prefix(IO.iodata_to_binary(acc)) do
          :ok ->
            :ok

          {:error, _} = error ->
            cancel(stream)
            error
        end
      end
    end

    defp check_body_prefix(_stream, _acc, _size, _new_size), do: :ok

    defp check_single_message(%{codec: codec} = stream, frames, data, size) do
      result =
        cond do
          not function_exported?(codec, :unpack_from_channel, 1) ->
            GRPC.Client.UnaryBody.scan(frames, data)

          size <= GRPC.Client.UnaryBody.max_packed_size() ->
            {:ok, frames}

          true ->
            {:error, GRPC.Client.UnaryBody.error()}
        end

      with {:error, _} <- result do
        cancel(stream)
        result
      end
    end

    defp response_stream(
           %{
             response_mod: res_mod,
             codec: codec,
             payload: payload
           } = stream,
           headers,
           opts,
           deadline
         ) do
      state = %{
        payload: payload,
        stream: stream,
        headers: headers,
        buffer: <<>>,
        fin: false,
        fin_resp: nil,
        need_more: true,
        opts: opts,
        response_mod: res_mod,
        compressor: get_compressor(headers, stream.accepted_compressors),
        codec: codec,
        deadline: deadline
      }

      Stream.resource(
        fn -> state end,
        fn state ->
          case read_stream(state) do
            # `state` is from before the read that found the end of the stream. Without
            # `fin`, `release_stream/1` would cancel a stream that has finished.
            nil -> {:halt, %{state | fin: true}}
            {item, next_state} -> {[item], next_state}
          end
        end,
        &release_stream/1
      )
    end

    # A server stream the caller stops reading early is reset, or its response process
    # keeps the rest of the reply queued until the connection closes. A bidirectional
    # stream is left open, because replies are read one at a time between requests.
    defp release_stream(%{fin: false, stream: %{grpc_type: :server_stream} = stream}),
      do: cancel(stream)

    defp release_stream(_state), do: :ok

    defp read_stream(%{buffer: <<>>, fin: true, fin_resp: nil}), do: nil

    defp read_stream(%{buffer: <<>>, fin: true, fin_resp: fin_resp} = s),
      do: {fin_resp, Map.put(s, :fin_resp, nil)}

    # Trailers after a partial frame cannot turn a truncated reply into a
    # successful one. The response process has already delivered its last event.
    defp read_stream(%{fin: true, need_more: true} = stream) do
      error = GRPC.RPCError.exception(:internal, "Incomplete gRPC response message")
      {{:error, error}, %{stream | buffer: <<>>, fin_resp: nil}}
    end

    defp read_stream(
           %{
             payload: payload,
             buffer: buffer,
             need_more: true,
             opts: opts,
             deadline: deadline
           } = stream
         ) do
      case recv_data_or_trailers(payload, deadline, stream.codec) do
        {:data, fin, data} ->
          stream = %{stream | need_more: false, buffer: buffer <> data}

          # A clean END_STREAM on DATA means no trailers will follow. Drain
          # complete messages before reporting the missing status.
          case fin do
            :fin -> read_stream(%{stream | fin: true, fin_resp: missing_status()})
            :nofin -> read_stream(stream)
          end

        {:trailers, trailers} ->
          update_stream_with_trailers(stream, trailers, opts[:return_headers])

        error = {:error, _} ->
          {error, %{buffer: <<>>, fin: true, fin_resp: nil}}
      end
    end

    defp read_stream(
           %{need_more: false, response_mod: res_mod, codec: codec, opts: opts} = stream
         ) do
      case get_message(stream) do
        {:error, _} = error ->
          # The rest of the message is not read: reset the stream.
          cancel(stream.stream)
          {error, %{buffer: <<>>, fin: true, fin_resp: nil}}

        {{:trailers, trailers}, rest} ->
          new_stream =
            stream
            |> update_stream_with_trailers(trailers, opts[:return_headers])
            |> Map.put(:buffer, rest)

          {{:ok, trailers}, new_stream}

        {{_, message}, rest} ->
          case Adapter.decode_reply(codec, message, res_mod) do
            {:ok, reply} ->
              new_stream = Map.put(stream, :buffer, rest)
              {{:ok, reply}, new_stream}

            {:error, _} = error ->
              cancel(stream.stream)
              {error, %{buffer: <<>>, fin: true, fin_resp: nil}}
          end

        _ ->
          read_stream(Map.put(stream, :need_more, true))
      end
    end

    # A message over `:max_message_length` ends the stream with an error item.
    # The prefix is checked here, as newer `GRPC.Message.get_message/1` does, and
    # that function raises for it.
    # Only a complete compressed frame can be passed to `from_data/2` for decompression.
    defp get_message(%{buffer: buffer} = stream) do
      with :ok <- GRPC.Client.MessageLimit.check_prefix(buffer),
           {{1, _}, _} <- GRPC.Message.get_message(buffer),
           {:ok, message, rest} <- GRPC.Message.from_data(stream, buffer) do
        {{1, message}, rest}
      end
    rescue
      error in GRPC.RPCError -> {:error, error}
    end

    defp deadline(nil), do: :infinity
    defp deadline(:infinity), do: :infinity

    defp deadline(timeout) when is_integer(timeout),
      do: System.monotonic_time(:millisecond) + max(timeout, 0)

    defp receive_deadline(payload, opts) do
      earlier_deadline(Map.get(payload, :deadline, :infinity), deadline(opts[:timeout]))
    end

    defp earlier_deadline(:infinity, deadline), do: deadline
    defp earlier_deadline(deadline, :infinity), do: deadline
    defp earlier_deadline(left, right), do: min(left, right)

    defp deadline_exceeded do
      GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :deadline)

      {:error,
       GRPC.RPCError.exception(
         GRPC.Status.deadline_exceeded(),
         "Deadline expired"
       )}
    end

    defp connection_error(msg) do
      GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :connection_unavailable)

      {:error,
       GRPC.RPCError.exception(
         GRPC.Status.unavailable(),
         "connection_error: #{inspect(msg)}"
       )}
    end

    # Calls the connection process and turns a dead or missing one into
    # `{:error, reason}`. The exit reason of a request call carries its headers, so
    # it goes through `Adapter.redact/1` before it is kept. A call timeout still exits.
    defp call_connection(nil, _fun), do: {:error, :disconnected}

    defp call_connection(_conn_pid, fun) do
      fun.()
    catch
      :exit, {:timeout, _} = reason ->
        :erlang.raise(:exit, reason, __STACKTRACE__)

      :exit, reason ->
        case Adapter.redact(reason) do
          {reason, {GenServer, :call, _}} -> {:error, reason}
          reason -> {:error, reason}
        end
    end

    defp put_request_error(stream, reason) do
      GRPC.Client.Telemetry.mark_rpc_failure(:local_pre_send, :connection_unavailable)

      error =
        GRPC.RPCError.exception(
          GRPC.Status.unavailable(),
          "connection_error: #{inspect(reason)}"
        )

      GRPC.Client.Stream.put_payload(stream, :request_error, error)
    end

    defp parse_response(
           %{response_mod: res_mod, codec: codec, accepted_compressors: accepted_compressors},
           headers,
           body,
           trailers
         ) do
      with :ok <- parse_trailers(trailers, headers),
           compressor <- get_compressor(headers, accepted_compressors),
           body <- get_body(codec, body),
           :ok <- check_reply_body(body),
           :ok <- GRPC.Client.MessageLimit.check_prefix(body),
           {:ok, msg, remaining} <- GRPC.Message.from_data(%{compressor: compressor}, body),
           {:ok, reply} <- Adapter.decode_reply(codec, msg, res_mod) do
        {:ok, reply, check_for_trailers(remaining, compressor)}
      end
    end

    defp check_reply_body(<<>>), do: GRPC.Client.UnaryBody.missing_message()
    defp check_reply_body(_body), do: :ok

    defp check_for_trailers(<<>>, _compressor), do: %{}

    defp check_for_trailers(body, compressor) do
      case GRPC.Message.from_data(%{compressor: compressor}, body) do
        {:trailers, trailers, <<>>} -> trailers
        _ -> %{}
      end
    end

    defp update_stream_with_trailers(stream, trailers, format) do
      trailers = Adapter.decode_headers(trailers)

      case parse_trailers(trailers, stream.headers) do
        :ok ->
          fin_resp =
            if format do
              {:trailers, Adapter.response_headers(trailers, format)}
            end

          stream
          |> Map.put(:fin, true)
          |> Map.put(:fin_resp, fin_resp)
          |> read_stream()

        error ->
          error = Adapter.scope_error_metadata(error, stream.opts)
          {error, %{buffer: <<>>, fin: true, fin_resp: nil}}
      end
    end

    # `trailers` is the block with `grpc-status`; `headers` is the block before it,
    # empty when the response has one block only.
    defp parse_trailers(%{"grpc-status" => grpc_status} = trailers, headers) do
      status = String.to_integer(grpc_status)

      if status == GRPC.Status.ok() do
        :ok
      else
        rpc_error =
          GRPC.RPCError.from_grpc_status_details_bin(%{
            status: status,
            message: trailers["grpc-message"],
            encoded_details_bin: trailers["grpc-status-details-bin"]
          })

        GRPC.Client.Telemetry.mark_rpc_failure(:remote, nil)
        {:error, rpc_error, %GRPC.Client.ErrorMetadata{headers: headers, trailers: trailers}}
      end
    end

    defp parse_trailers(_trailers, _headers), do: missing_status()

    defp missing_status do
      GRPC.Client.Telemetry.mark_rpc_failure(:remote, nil)

      {:error,
       GRPC.RPCError.exception(GRPC.Status.unknown(), "Response ended without grpc-status")}
    end

    defp get_compressor(%{"grpc-encoding" => encoding} = _headers, accepted_compressors) do
      Enum.find(accepted_compressors, nil, fn c -> c.name() == encoding end)
    end

    defp get_compressor(_headers, _accepted_compressors), do: nil

    defp get_body(codec, body) do
      if function_exported?(codec, :unpack_from_channel, 1) do
        codec.unpack_from_channel(body)
      else
        body
      end
    end
  end
end
