if Code.ensure_loaded?(Mint.HTTP) do
  defmodule GRPC.Client.Adapters.Mint do
    @moduledoc """
    A client adapter using Mint.

    This adapter requires a compatible version of `:mint` to use. Add `:mint` to
    your project's dependencies, then recompile `:grpc`:

    ```shell
    mix deps.clean grpc
    mix deps.compile grpc
    ```

    Read replies on the node that opened the call. Mint uses node-local deadlines
    and cancellation flags. A stream is single-pass and a timeout ends the call.

    ## Server GOAWAY

    When the server sends GOAWAY with `NO_ERROR`, for example after `:max_connection_age`,
    the calls that are open finish on the old connection.

    With the connection pool (`config :grpc, pool_enabled: true`), the pool sends new calls
    to a new connection. It removes the old connection when its last call ends.

    Without the pool, a call that starts during the drain fails with `UNAVAILABLE`. The
    client connects again when the drain ends. Gun does not have this limit.

    A call that the pool gave to the old connection just before the GOAWAY fails with
    `UNAVAILABLE` too. The server did not process it, so a retry is safe.

    Mint takes no request body on a connection after GOAWAY, not even the end of the
    stream. A client-streaming or bidirectional call can be open at GOAWAY without an
    ended request stream. It cannot send more messages or end the stream. The adapter
    drops the stream and the call fails with `UNAVAILABLE`. Mint 1.9 sends no RST_STREAM
    after GOAWAY, so the server sees the stream end when the connection closes.

    A send that times out on a busy connection process exits to the caller. The
    response stays open.
    """

    alias GRPC.Channel
    alias GRPC.Client.Adapter
    alias GRPC.Client.Adapters.Mint.ConnectionProcess
    alias GRPC.Client.Adapters.Mint.StreamResponseProcess
    alias GRPC.Credential

    @behaviour GRPC.Client.Adapter

    @default_client_settings [
      initial_window_size: 8_000_000,
      max_frame_size: 8_000_000
    ]
    @default_transport_opts [timeout: 20_000, nodelay: true]
    @cleanup_timeout 1_000
    @unavailable GRPC.Status.unavailable()
    @cancelled GRPC.Status.cancelled()

    @doc """
    Connects using Mint based on the provided configs. Options
      * `:transport_opts`: Defaults to `[timeout: 20_000, nodelay: true]`. `timeout` bounds the whole connect, including
        the wait for the server's first SETTINGS frame, but not streams.
        `nodelay: true` sets `TCP_NODELAY`, so small writes go out at once instead of waiting on Nagle's algorithm and
        delayed ACKs, which adds tens of milliseconds to sequential calls. Pass `nodelay: false` to turn it off. The other
        options may vary based on the transport used for this connection (tcp or ssl). Check [Mint.HTTP.connect/4](https://hexdocs.pm/mint/Mint.HTTP.html#connect/4)
      * `:client_settings`: Defaults to `[initial_window_size: 8_000_000, max_frame_size: 8_000_000]`, a larger default
        window size ensures that the number of packages exchanges is smaller, thus speeding up the requests by reducing the
        amount of networks round trip, with the cost of having larger packages reaching the server per connection.
        Check [Mint.HTTP2.setting() type](https://hexdocs.pm/mint/Mint.HTTP2.html#t:setting/0) for additional configs.
      * `:retry`: Number of reconnection attempts when the connection drops, or `:infinity`
        to keep reconnecting for as long as the process lives. Defaults to `0` (no retries).
        Uses exponential backoff with jitter between attempts.
      * `:keepalive`: Interval in milliseconds between HTTP/2 PING frames sent to the server.
        Defaults to `nil` (no pings).
      * `:keepalive_tolerance`: Number of unacknowledged pings after which the connection is closed,
        triggering `:retry` if configured. Defaults to `nil` (never close). Has no effect without `:keepalive`.
    """
    @impl true
    def connect(%Channel{} = channel, opts \\ []) do
      {retry, opts} = Keyword.pop(opts, :retry, 0)

      with :ok <- validate_retry(retry),
           {:ok, pid} <- start_connection_process(channel, opts, retry) do
        {:ok, %{channel | adapter_payload: %{conn_pid: pid}}}
      end
    catch
      :exit, reason -> {:error, reason}
    end

    # Every key `connect/2` and the connection pool read from the adapter options.
    # `:logical_connection_ref` and `:notify_drain` are added by the pool, not by the caller.
    @valid_opts [
      :retry,
      :transport_opts,
      :client_settings,
      :keepalive,
      :keepalive_tolerance,
      :config_options,
      :logical_connection_ref,
      :notify_drain
    ]

    @impl true
    def validate_opts(opts) do
      with :ok <- validate_known_opts(opts), do: validate_retry(opts[:retry])
    end

    @impl true
    def disconnect(%{adapter_payload: %{conn_pid: pid}} = channel)
        when is_pid(pid) do
      :ok = ConnectionProcess.disconnect(pid)
      {:ok, %{channel | adapter_payload: %{conn_pid: nil}}}
    end

    def disconnect(%{adapter_payload: %{conn_pid: nil}} = channel) do
      {:ok, channel}
    end

    @impl true
    def send_request(%{channel: %{adapter_payload: %{conn_pid: nil}}}, _message, _opts),
      do: raise(ArgumentError, "Can't perform a request without a connection process")

    def send_request(stream, message, opts) do
      {:ok, data, _} = GRPC.Message.to_data(message, opts)
      do_request(stream, opts, data)
    end

    @impl true
    def receive_data(stream, opts) do
      if success_response?(stream) do
        do_receive_data(stream, stream.grpc_type, opts)
      else
        handle_errors_receive_data(stream, opts)
      end
    end

    @impl true
    def send_headers(%{channel: %{adapter_payload: %{conn_pid: nil}}}, _opts),
      do: raise("Can't start a client stream without a connection process")

    def send_headers(stream, opts) do
      do_request(stream, opts, :stream)
    end

    @impl true
    def send_data(
          %{
            channel: %{adapter_payload: %{conn_pid: pid}},
            payload: %{response: {:ok, %{request_ref: request_ref}}}
          } = stream,
          message,
          opts
        ) do
      {:ok, data, _} = GRPC.Message.to_data(message, opts)

      case stream_body(stream, pid, request_ref, data) do
        :ok ->
          if opts[:send_end_stream], do: stream_body(stream, pid, request_ref, :eof)
          stream

        {:error, %GRPC.RPCError{status: @cancelled}} ->
          # The RPC may already have completed. Preserve its result for recv/2.
          stream
      end
    end

    @impl true
    def end_stream(
          %{
            channel: %{adapter_payload: %{conn_pid: pid}},
            payload: %{response: {:ok, %{request_ref: request_ref}}}
          } = stream
        ) do
      stream_body(stream, pid, request_ref, :eof)
      stream
    end

    @impl true
    def cancel(%{payload: %{response: {:error, _}, stream_response_pid: pid}}) do
      quietly(fn -> GenServer.stop(pid, :normal, @cleanup_timeout) end)
      :ok
    end

    def cancel(%{grpc_type: type, cancel_flag: flag} = stream)
        when type in [:unary, :server_stream] and not is_nil(flag) do
      give_up_on_request(stream, stream.payload.stream_response_pid)
      :ok
    end

    def cancel(stream) do
      %{
        channel: %{adapter_payload: %{conn_pid: conn_pid}},
        payload: %{response: {:ok, %{request_ref: request_ref}}}
      } = stream

      ConnectionProcess.cancel(conn_pid, request_ref, 5_000)
    end

    # After GOAWAY the connection process fails the call with UNAVAILABLE and gives the
    # error to the response process, so `receive_data/2` returns it. Do not crash here.
    defp stream_body(stream, pid, request_ref, body) do
      case ConnectionProcess.stream_request_body(pid, request_ref, body) do
        {:error, %GRPC.RPCError{status: @unavailable}} -> :ok
        result -> result
      end
    catch
      # The connection process is gone, or died during the call (`:noproc`, `:normal`,
      # `:killed`, `:shutdown` or a crash). Nothing may have told the response process,
      # so end it here. Else `receive_data/2` waits forever.
      # A `:timeout` means the process is alive but busy. The exit goes to the caller as
      # before, and the response stays open, because the request may still go through.
      :exit, {reason, {GenServer, :call, _args}} when reason != :timeout ->
        fail_response(stream)
    end

    # The response process ignores this error if the response has ended.
    defp fail_response(%{payload: %{stream_response_pid: pid}}) do
      error = GRPC.RPCError.exception(@unavailable, "the connection is closed")
      StreamResponseProcess.consume(pid, :error, error)
      StreamResponseProcess.done(pid)
      :ok
    end

    defp validate_known_opts(opts) do
      case for({key, _value} <- opts, key not in @valid_opts, do: key) do
        [] -> :ok
        unknown -> {:error, unknown_opts_message(unknown)}
      end
    end

    defp unknown_opts_message(unknown) do
      message =
        "unknown option(s) for the Mint adapter: #{inspect(unknown)}. " <>
          "Valid options are: #{inspect(@valid_opts -- [:logical_connection_ref, :notify_drain])}."

      if :custom_opts in unknown do
        message <>
          " TLS certificates and keys go in the :cred option of GRPC.Stub.connect/2, " <>
          "as GRPC.Credential.new(ssl: [...])."
      else
        message
      end
    end

    defp validate_retry(nil), do: :ok
    defp validate_retry(:infinity), do: :ok
    defp validate_retry(retry) when is_integer(retry) and retry >= 0, do: :ok

    defp validate_retry(retry),
      do: {:error, ":retry must be a non-negative integer or :infinity, got: #{inspect(retry)}"}

    defp connect_opts(%Channel{scheme: "https"} = channel, opts) do
      %Credential{ssl: ssl} = Map.get(channel, :cred) || %Credential{}

      transport_opts =
        opts
        |> Keyword.get(:transport_opts, [])
        |> Keyword.merge(ssl)

      client_settings = Keyword.get(opts, :client_settings, @default_client_settings)

      [
        transport_opts: Keyword.merge(@default_transport_opts, transport_opts),
        client_settings: client_settings
      ]
    end

    defp connect_opts(_channel, opts) do
      transport_opts = Keyword.get(opts, :transport_opts, [])
      client_settings = Keyword.get(opts, :client_settings, @default_client_settings)

      [
        transport_opts: Keyword.merge(@default_transport_opts, transport_opts),
        client_settings: client_settings
      ]
    end

    defp mint_scheme(%Channel{scheme: "https"} = _channel), do: :https
    defp mint_scheme(_channel), do: :http

    defp start_connection_process(%{host: host, port: port} = channel, opts, retry) do
      {config_opts, opts} = Keyword.pop(opts, :config_options, [])
      # Pooled connections open with `ref: nil`, so the pool passes the logical ref separately
      {logical_ref, opts} = Keyword.pop(opts, :logical_connection_ref, channel.ref)
      {keepalive_opts, opts} = Keyword.split(opts, [:keepalive, :keepalive_tolerance])
      {notify_drain, opts} = Keyword.pop(opts, :notify_drain, false)
      module_opts = Application.get_env(:grpc, __MODULE__, config_opts)

      transport_metadata = %{
        logical_connection_ref: logical_ref,
        target: {host, port},
        adapter: __MODULE__
      }

      opts =
        channel
        |> connect_opts(opts)
        |> Keyword.merge(module_opts)
        |> Keyword.put(:retry, retry)
        |> Keyword.put(:notify_drain, notify_drain)
        |> Keyword.put(:grpc_transport_metadata, transport_metadata)
        |> Keyword.merge(keepalive_opts)

      # A dns:// target resolves to an address (the host we dial) while the
      # hostname it resolved from must still reach TLS for SNI and certificate
      # verification.
      opts =
        if channel.hostname, do: Keyword.put(opts, :hostname, channel.hostname), else: opts

      Process.flag(:trap_exit, true)

      channel
      |> mint_scheme()
      |> ConnectionProcess.start_link(host, port, opts)
    end

    defp do_receive_data(
           %{payload: %{stream_response_pid: pid}} = grpc_stream,
           request_type,
           opts
         )
         when request_type in [:bidirectional_stream, :server_stream] do
      produce_trailers? = opts[:return_headers] in [true, :lists]

      case StreamResponseProcess.open_stream(
             pid,
             produce_trailers?,
             call_timeout(grpc_stream),
             grpc_stream.cancel_flag
           ) do
        {:ok, raw_headers, replies, drained} ->
          stream =
            replies
            |> Stream.map(&deadline_error(&1, grpc_stream, pid))
            |> Stream.map(&stream_result(&1, opts))
            |> cancel_on_halt(grpc_stream, pid, request_type, drained)

          if opts[:return_headers] do
            {:headers, headers} = stream_result({:headers, raw_headers}, opts)
            {:ok, stream, %{headers: headers}}
          else
            {:ok, stream}
          end

        {:error, :deadline_exceeded} = error ->
          deadline_error(error, grpc_stream, pid)

        {:error, _} = error ->
          # No enumerable will pull EOF after an error in place of headers.
          if node(pid) == node() do
            quietly(fn -> :gen_statem.stop(pid, :normal, @cleanup_timeout) end)
          end

          stream_result(error, opts)

        other ->
          other
      end
    end

    defp do_receive_data(
           %{payload: %{stream_response_pid: pid}} = stream,
           request_type,
           opts
         )
         when request_type in [:client_stream, :unary] do
      responses =
        pid
        |> StreamResponseProcess.build_stream(
          true,
          recv_timeout(stream, request_type, opts),
          stream.cancel_flag
        )
        |> Enum.to_list()

      with :ok <- check_for_error(responses),
           {:ok, data} <- Keyword.fetch(responses, :ok) do
        if opts[:return_headers] do
          {:ok, data, get_headers_and_trailers(responses, opts[:return_headers])}
        else
          {:ok, data}
        end
      else
        :error ->
          GRPC.Client.UnaryBody.missing_message()

        {:error, {%GRPC.RPCError{}, _metadata} = error} ->
          GRPC.Client.Telemetry.mark_rpc_failure(:remote, nil)
          stream_result({:error, error}, opts)

        {:error, :deadline_exceeded} ->
          give_up_on_request(stream, pid)
          GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :deadline)

          {:error, GRPC.RPCError.exception(GRPC.Status.deadline_exceeded(), "deadline exceeded")}

        {:error, %GRPC.RPCError{message: "the connection is closed"} = error} ->
          GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :connection_unavailable)
          {:error, error}

        {:error, %GRPC.RPCError{} = error} ->
          GRPC.Client.Telemetry.mark_rpc_failure(:remote, nil)
          {:error, error}

        {:error, error} ->
          mark_transport_failure(error)
          {:error, rpc_error({:error, error})}
      end
    end

    defp deadline_error({:error, :deadline_exceeded}, stream, pid) do
      give_up_on_request(stream, pid)
      GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :deadline)
      {:error, GRPC.RPCError.exception(GRPC.Status.deadline_exceeded(), "deadline exceeded")}
    end

    defp deadline_error(response, _stream, _pid), do: response

    defp stream_result({:error, {%GRPC.RPCError{} = error, metadata}}, opts),
      do: Adapter.scope_error_metadata({:error, error, metadata}, opts)

    defp stream_result({type, headers}, opts) when type in [:headers, :trailers] do
      {type, Adapter.response_headers(headers, opts[:return_headers])}
    end

    defp stream_result(response, _opts), do: response

    defp call_timeout(%{payload: %{deadline: deadline}}) when is_integer(deadline),
      do: {:deadline, deadline}

    defp call_timeout(_stream), do: :infinity

    defp recv_timeout(_stream, :unary, opts) do
      # An explicit `:deadline` wins: `GRPC.Stub` always fills in a `:timeout`,
      # so a deadline could never take effect otherwise. Both arrive here as a
      # float number of milliseconds, already negative for a deadline in the
      # past, while a receive timeout has to be a non-negative integer.
      case opts[:deadline] || opts[:timeout] do
        nil -> :infinity
        :infinity -> :infinity
        milliseconds when is_number(milliseconds) -> max(0, round(milliseconds))
      end
    end

    defp recv_timeout(stream, :client_stream, opts) do
      earliest_deadline(call_timeout(stream), recv_timeout(stream, :unary, opts))
    end

    defp earliest_deadline(call_timeout, :infinity), do: call_timeout

    defp earliest_deadline(:infinity, timeout),
      do: {:deadline, System.monotonic_time(:millisecond) + timeout}

    defp earliest_deadline({:deadline, deadline}, timeout),
      do: {:deadline, min(deadline, System.monotonic_time(:millisecond) + timeout)}

    defp cancel_on_halt(stream, grpc_stream, pid, :server_stream, drained) do
      Stream.transform(
        stream,
        fn -> false end,
        fn item, completed? -> {[item], completed?} end,
        fn _completed? -> {[], true} end,
        fn completed? ->
          unless completed? do
            :atomics.put(drained, 1, 1)
            give_up_on_request(grpc_stream, pid)
          end
        end
      )
    end

    defp cancel_on_halt(stream, _grpc_stream, _pid, _request_type, _drained), do: stream

    # The caller stopped waiting on a request that is still open. Reset it so the
    # server stops working on it, and stop the process that buffers the response:
    # it is linked to the caller rather than to the connection, so nothing else
    # shuts it down — least of all when the connection process is the very thing
    # that went away.
    defp give_up_on_request(stream, stream_response_pid) do
      %{
        channel: %{adapter_payload: %{conn_pid: conn_pid}},
        payload: %{response: {:ok, %{request_ref: request_ref}}}
      } = stream

      quietly(fn -> ConnectionProcess.cancel(conn_pid, request_ref, @cleanup_timeout) end)
      quietly(fn -> GenServer.stop(stream_response_pid, :normal, @cleanup_timeout) end)
    end

    # Cleanup runs after the deadline already elapsed, against processes that may
    # be gone or wedged — which is what the deadline exists for. Failing to tidy
    # up must neither replace the error the caller is about to get nor keep it
    # waiting much longer.
    defp quietly(cleanup) do
      cleanup.()
    catch
      :exit, _reason -> :ok
    end

    def handle_errors_receive_data(
          %GRPC.Client.Stream{payload: %{response: response, stream_response_pid: pid}},
          _opts
        ) do
      quietly(fn -> GenServer.stop(pid, :normal, @cleanup_timeout) end)

      {:error, rpc_error(response)}
    end

    # A connection that has dropped, or was never there, is a transient condition
    # that should map to the gRPC UNAVAILABLE error status.
    defp rpc_error({:error, %GRPC.RPCError{} = error}), do: error

    defp rpc_error({:error, %Mint.TransportError{} = error}) do
      unavailable(error)
    end

    defp rpc_error({:error, %Mint.HTTPError{reason: :closed} = error}) do
      unavailable(error)
    end

    defp rpc_error({:error, %Mint.HTTPError{reason: :closed_for_writing} = error}) do
      unavailable(error)
    end

    defp rpc_error({:error, %Mint.HTTPError{reason: :unprocessed} = error}) do
      unavailable(error)
    end

    defp rpc_error({:error, %Mint.HTTPError{reason: {:server_closed_connection, _, _}} = error}) do
      unavailable(error)
    end

    defp rpc_error({:error, :closed}) do
      GRPC.RPCError.exception(GRPC.Status.unavailable(), "the connection is closed")
    end

    defp rpc_error(response) do
      GRPC.RPCError.exception(
        GRPC.Status.unknown(),
        "error occurred while receiving data: #{inspect(response)}"
      )
    end

    defp unavailable(error) do
      GRPC.RPCError.exception(GRPC.Status.unavailable(), Exception.message(error))
    end

    defp success_response?(%GRPC.Client.Stream{
           payload: %{response: {:ok, _resp}}
         }),
         do: true

    defp success_response?(_stream), do: false

    defp do_request(
           %{channel: %{adapter_payload: %{conn_pid: pid}}, path: path} = stream,
           opts,
           body
         ) do
      headers = GRPC.Transport.HTTP2.client_headers_without_reserved(stream, opts)
      deadline = request_deadline(opts[:timeout])

      {:ok, stream_response_pid} =
        StreamResponseProcess.start_link(
          stream,
          return_headers_for_request?(stream, opts),
          deadline
        )

      response =
        try do
          ConnectionProcess.request(
            pid,
            "POST",
            path,
            headers,
            body,
            stream_response_pid,
            stream.codec
          )
        catch
          :exit, reason ->
            quietly(fn -> GenServer.stop(stream_response_pid, :normal, @cleanup_timeout) end)
            :erlang.raise(:exit, reason, __STACKTRACE__)
        end

      stream
      |> GRPC.Client.Stream.put_payload(:response, response)
      |> GRPC.Client.Stream.put_payload(:stream_response_pid, stream_response_pid)
      |> GRPC.Client.Stream.put_payload(:deadline, deadline)
    end

    defp request_deadline(timeout) when is_integer(timeout),
      do: System.monotonic_time(:millisecond) + max(timeout, 0)

    defp request_deadline(_timeout), do: nil

    defp get_headers_and_trailers(responses, format) do
      %{
        headers: Adapter.response_headers(Keyword.get(responses, :headers), format),
        trailers: Adapter.response_headers(Keyword.get(responses, :trailers), format)
      }
    end

    def check_for_error(responses) do
      error = Keyword.get(responses, :error)

      if error, do: {:error, error}, else: :ok
    end

    defp return_headers_for_request?(%GRPC.Client.Stream{grpc_type: type}, _opts)
         when type in [:bidirectional_stream, :client_stream, :server_stream] do
      true
    end

    defp return_headers_for_request?(_stream, opts) do
      opts[:return_headers] in [true, :lists]
    end

    defp mark_transport_failure(%Mint.TransportError{}) do
      GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :connection_unavailable)
    end

    defp mark_transport_failure(%Mint.HTTPError{reason: {:server_closed_request, _code}}) do
      GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :stream_error)
    end

    defp mark_transport_failure(%Mint.HTTPError{reason: reason})
         when reason in [:closed, :closed_for_writing, :unprocessed] do
      GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :connection_unavailable)
    end

    defp mark_transport_failure(%Mint.HTTPError{reason: {:server_closed_connection, _, _}}) do
      GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :connection_unavailable)
    end

    defp mark_transport_failure(_error), do: :ok
  end
end
