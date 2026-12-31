if Code.ensure_loaded?(Mint.HTTP) do
  defmodule GRPC.Client.Adapters.Mint.ConnectionProcess do
    @moduledoc false

    #  This module is responsible for managing a connection with a gRPC server.
    #  It's also responsible for managing requests, which also includes checks for the
    #  connection/request window size, splitting a given payload into appropriate sized chunks
    #  and streaming those to the server using an internal queue.

    @behaviour :gen_statem

    # GOAWAY moves an open connection into draining until accepted streams
    # finish. Both phases keep pinging. Only backoff retries a failed connect.
    @check_status {:next_event, :internal, :check_connection_status}
    @flush {:next_event, :internal, :process_request_stream_queue}

    alias GRPC.Client.Adapter
    alias GRPC.Client.Adapters.Mint.ConnectionProcess.State
    alias GRPC.Client.Adapters.Mint.StreamResponseProcess
    alias GRPC.Client.Telemetry

    require Logger
    require State

    @connection_closed_error GRPC.RPCError.exception(
                               GRPC.Status.unavailable(),
                               "the connection is closed"
                             )
    @request_cancelled_error GRPC.RPCError.exception(
                               GRPC.Status.cancelled(),
                               "the request was cancelled"
                             )
    @goaway_error GRPC.RPCError.exception(
                    GRPC.Status.unavailable(),
                    "the server is closing the connection, so the request body cannot be sent"
                  )
    @stream_response_dead_event [:grpc, :client, :mint, :stream_response, :dead]
    @reconnect_stop_event [:grpc, :client, :mint, :reconnect, :stop]
    @reconnect_error_event [:grpc, :client, :mint, :reconnect, :error]
    @reconnect_exhausted_event [:grpc, :client, :mint, :reconnect, :exhausted]
    @mint_default_connect_timeout 30_000

    @doc """
    Starts and links the connection process.
    """
    def start_link(scheme, host, port, opts) do
      opts = Keyword.put(opts, :parent, self())
      :gen_statem.start_link(__MODULE__, {scheme, host, port, opts}, [])
    end

    # GenServer.call and :gen_statem share the call protocol. Keep the existing
    # exit shape for Adapter.call redaction and callers that catch timeouts.
    @doc """
    Sends a request to the connected server.

    If the call exits (the connection process is busy past the call timeout, or
    dead), the exit reason has the headers and body replaced with `:redacted`.

    Responses are sent to stream_response_pid and checked against the requested codec.
    """
    def request(pid, method, path, headers, body, stream_response_pid, codec) do
      Adapter.call(pid, {:request, method, path, headers, body, {stream_response_pid, codec}})
    end

    @doc """
    Closes the given connection.

    Returns `:ok` before the socket is closed. All exits are caught, so a
    connection process that is dead or does not reply in 5 seconds also gives
    `:ok`. A busy process still stops when it reads the message.
    """
    def disconnect(pid) do
      GenServer.call(pid, :disconnect)
    catch
      :exit, _reason -> :ok
    end

    @doc """
    Streams a chunk of the request body on the connection or signals the end of the body.
    """
    def stream_request_body(pid, request_ref, body) do
      Adapter.call(pid, {:stream_body, request_ref, body})
    end

    @doc """
    Cancels an open request.

    `timeout` bounds the wait for the connection process to acknowledge the
    cancellation, for callers that are already past a deadline of their own.
    """
    def cancel(pid, request_ref, timeout) do
      GenServer.call(pid, {:cancel_request, request_ref}, timeout)
    end

    ## Callbacks

    @impl true
    def callback_mode, do: :handle_event_function

    @impl true
    def init({scheme, host, port, opts}) do
      {retry, opts} = Keyword.pop(opts, :retry, 0)
      {notify_drain, opts} = Keyword.pop(opts, :notify_drain, false)
      {metadata, opts} = Keyword.pop(opts, :grpc_transport_metadata, %{})
      metadata = Map.put(metadata, :transport_ref, self())
      Telemetry.execute(:started, %{generation: 0, active_streams: 0}, metadata)
      {keepalive_opts, opts} = Keyword.split(opts, [:keepalive, :keepalive_tolerance])

      case connect(scheme, host, port, opts) do
        {:ok, conn} ->
          state_opts = [
            parent: opts[:parent],
            scheme: scheme,
            host: host,
            port: port,
            connect_opts: opts,
            retry: retry,
            notify_drain: notify_drain,
            telemetry_metadata: metadata
          ]

          Telemetry.execute(:connected, %{generation: 1}, Map.put(metadata, :reconnect, false))

          state = conn |> State.new(state_opts ++ keepalive_opts) |> observe_settings()
          {:ok, :open, state, keepalive_actions(state)}

        {:error, reason} ->
          Logger.error(
            "unable to establish a connection to #{scheme}://#{host}:#{port}. reason: #{inspect(reason)}"
          )

          connect_failed(metadata, reason)
          {:stop, reason}
      end
    catch
      :exit, reason ->
        Logger.error(
          "unable to establish a connection to #{scheme}://#{host}:#{port}. reason: #{inspect(reason)}"
        )

        metadata = Map.put(opts[:grpc_transport_metadata] || %{}, :transport_ref, self())
        connect_failed(metadata, reason)
        {:stop, reason}
    end

    @impl true
    def handle_event({:call, from}, :disconnect, _phase, state) do
      # :ssl.close/1 can wait up to 5 seconds for the peer, so reply before the close.
      :gen_statem.reply(from, :ok)
      {:ok, conn} = Mint.HTTP.close(state.conn)
      {:stop, :normal, State.update_conn(state, conn)}
    end

    def handle_event({:call, from}, _request, :backoff, state) do
      {:keep_state, state, [{:reply, from, {:error, @connection_closed_error}}]}
    end

    def handle_event(
          {:call, from},
          {:request, method, path, headers, body, {stream_response_pid, codec}},
          _phase,
          state
        ) do
      case Mint.HTTP.request(state.conn, method, path, headers, :stream) do
        {:ok, conn, request_ref} ->
          monitor_ref = if is_pid(stream_response_pid), do: Process.monitor(stream_response_pid)

          new_state =
            state
            |> State.update_conn(conn)
            |> State.put_empty_ref_state(
              request_ref,
              stream_response_pid,
              monitor_ref,
              codec
            )

          emit_streams(new_state)
          reply = {:reply, from, {:ok, %{request_ref: request_ref}}}

          case body do
            :stream ->
              {:keep_state, new_state, [reply]}

            payload ->
              queue = :queue.in({request_ref, payload, nil}, new_state.request_stream_queue)
              {:keep_state, State.update_request_stream_queue(new_state, queue), [reply, @flush]}
          end

        {:error, conn, reason} ->
          {:keep_state, State.update_conn(state, conn),
           [{:reply, from, {:error, reason}}, @check_status]}
      end
    end

    def handle_event({:call, from}, {:stream_body, request_ref, :eof}, _phase, state) do
      if State.has_request_ref(state, request_ref) do
        case Mint.HTTP.stream_request_body(state.conn, request_ref, :eof) do
          {:ok, conn} ->
            {:keep_state, State.update_conn(state, conn), [{:reply, from, :ok}]}

          {:error, conn, %Mint.HTTPError{reason: :unknown_request_to_stream}} ->
            {:keep_state, State.update_conn(state, conn), [{:reply, from, :ok}]}

          {:error, conn, %Mint.HTTPError{reason: :closed_for_writing}} ->
            state = state |> State.update_conn(conn) |> drop_unsendable_stream(request_ref)
            {:keep_state, state, [{:reply, from, {:error, @goaway_error}}, @check_status]}

          {:error, conn, error} ->
            {:keep_state, State.update_conn(state, conn),
             [{:reply, from, {:error, error}}, @check_status]}
        end
      else
        {:keep_state, state, [{:reply, from, :ok}]}
      end
    end

    def handle_event({:call, from}, {:stream_body, request_ref, _body}, _phase, state)
        when not State.has_request_ref(state, request_ref) do
      {:keep_state, state, [{:reply, from, {:error, @request_cancelled_error}}]}
    end

    def handle_event({:call, from}, {:stream_body, request_ref, body}, _phase, state) do
      queue = :queue.in({request_ref, body, from}, state.request_stream_queue)

      {:keep_state, State.update_request_stream_queue(state, queue), [@flush]}
    end

    def handle_event({:call, from}, {:cancel_request, request_ref}, phase, state)
        when State.has_request_ref(state, request_ref) do
      state
      |> State.stream_response_pid(request_ref)
      |> StreamResponseProcess.cancel()

      state = drop_request(state, request_ref)

      case Mint.HTTP2.cancel_request(state.conn, request_ref) do
        {:ok, conn} ->
          actions =
            if phase == :draining do
              [{:reply, from, :ok}, @check_status]
            else
              [{:reply, from, :ok}]
            end

          {:keep_state, State.update_conn(state, conn), actions}

        {:error, conn, error} ->
          {:keep_state, retire_connection(state, conn),
           [{:reply, from, {:error, error}}, @check_status]}
      end
    end

    def handle_event({:call, from}, {:cancel_request, _request_ref}, _phase, state) do
      {:keep_state, state, [{:reply, from, :ok}]}
    end

    def handle_event(:state_timeout, :reconnect, :backoff, state) do
      maybe_attempt_reconnect(state)
    end

    def handle_event(:state_timeout, :keepalive, phase, state) when phase in [:open, :draining] do
      handle_keepalive(phase, state)
    end

    # Late socket messages from the retired connection cannot start a second retry chain.
    def handle_event(:info, _message, :backoff, state), do: {:keep_state, state}

    def handle_event(:info, {:DOWN, monitor_ref, :process, pid, reason}, _phase, state) do
      case State.find_request_ref_by_monitor_ref(state, monitor_ref) do
        nil ->
          {:keep_state, state}

        request_ref ->
          new_state = cancel_dead_stream(state, request_ref, pid, reason)
          {:keep_state, new_state, [@check_status]}
      end
    end

    def handle_event(:info, message, phase, state) do
      case Mint.HTTP.stream(state.conn, message) do
        :unknown ->
          Logger.debug(fn -> "Received unknown message: " <> inspect(message) end)
          {:keep_state, state}

        {:ok, conn, responses} ->
          state =
            state
            |> State.update_conn(conn)
            |> acknowledge_pongs(responses)

          state =
            case state.requests do
              requests when map_size(requests) == 0 ->
                state

              _ ->
                Enum.reduce(responses, state, &process_response/2)
            end

          state = observe_settings(state)
          check_connection_status(phase, state, nil)

        {:error, conn, error, _responses} ->
          state = State.update_conn(state, conn)
          check_connection_status(phase, state, error)
      end
    end

    def handle_event(:internal, :check_connection_status, phase, state) do
      check_connection_status(phase, state, nil)
    end

    def handle_event(:internal, :process_request_stream_queue, _phase, state) do
      {{:value, request}, queue} = :queue.out(state.request_stream_queue)
      {ref, body, _from} = request
      window_size = get_window_size(state.conn, ref)
      dequeued_state = State.update_request_stream_queue(state, queue)

      cond do
        # Do nothing, wait for server (on stream/2) to give us more window size
        window_size == 0 ->
          {:keep_state, state}

        IO.iodata_length(body) > window_size ->
          chunk_body_and_enqueue_rest(request, dequeued_state)

        true ->
          stream_body_and_reply(request, dequeued_state)
      end
    end

    @impl true
    def terminate(reason, _phase, state) do
      Telemetry.execute(
        :stopped,
        %{streams_terminated: map_size(state.requests)},
        Map.put(state.telemetry_metadata, :reason, reason)
      )

      :normal
    end

    defp keepalive_actions(%{keepalive: interval}) when is_integer(interval) do
      [{:state_timeout, interval, :keepalive}]
    end

    defp keepalive_actions(_state), do: []

    defp handle_keepalive(
           phase,
           %{pings_unacked: unacked, keepalive_tolerance: tolerance} = state
         )
         when is_integer(tolerance) and unacked >= tolerance do
      Logger.warning(
        "Closing connection to #{state.scheme}://#{state.host}:#{state.port} after #{unacked} unacknowledged keepalive pings"
      )

      close_connection(state, phase, :keepalive_timeout)
    end

    defp handle_keepalive(phase, state) do
      case Mint.HTTP2.ping(state.conn) do
        {:ok, conn, _ref} ->
          {:keep_state,
           %{State.update_conn(state, conn) | pings_unacked: state.pings_unacked + 1},
           keepalive_actions(state)}

        {:error, conn, reason} ->
          Logger.warning(
            "Closing connection to #{state.scheme}://#{state.host}:#{state.port} after failing to send keepalive ping: #{inspect(reason)}"
          )

          state
          |> State.update_conn(conn)
          |> close_connection(phase, reason)
      end
    end

    defp close_connection(state, phase, reason) do
      {:ok, conn} = Mint.HTTP.close(state.conn)

      state
      |> State.update_conn(conn)
      |> finish_all_pending_requests(phase, reason)
    end

    defp acknowledge_pongs(state, responses) do
      pongs = Enum.count(responses, &match?({:pong, _ref}, &1))
      %{state | pings_unacked: state.pings_unacked - pongs}
    end

    # Frames may still arrive for a stream whose state was already dropped
    # (e.g. cancelled after its response process died mid-batch). Ignore them
    # instead of crashing the whole connection.
    defp process_response(response, state)
         when not State.has_request_ref(state, elem(response, 1)) do
      state
    end

    # An informational status fails the call, so the request ends here. A server could
    # otherwise repeat it, each one an error item that restarts the receive timeout.
    defp process_response({:status, request_ref, status}, state) when status < 200 do
      pid = State.stream_response_pid(state, request_ref)
      StreamResponseProcess.response_started(pid)
      StreamResponseProcess.consume(pid, :error, status_error(status))
      StreamResponseProcess.done(pid)
      cancel_refused_stream(state, request_ref)
    end

    defp process_response({:status, request_ref, status}, state) do
      State.update_response_status(state, request_ref, status)
    end

    defp process_response({:headers, request_ref, headers}, state) do
      if State.empty_headers?(state, request_ref) do
        status = state.requests[request_ref].response.status

        case GRPC.Client.HTTPStatus.check(status, headers, state.requests[request_ref].codec) do
          :ok ->
            new_state = State.update_response_headers(state, request_ref, headers)
            consume_or_cancel_stream(new_state, request_ref, :headers, headers)

          {:error, error} ->
            pid = State.stream_response_pid(state, request_ref)
            StreamResponseProcess.response_started(pid)
            end_stream_response(pid, error)
            cancel_refused_stream(state, request_ref)
        end
      else
        consume_or_cancel_stream(state, request_ref, :trailers, headers)
      end
    end

    defp process_response({:data, request_ref, new_data}, state) do
      consume_or_cancel_stream(state, request_ref, :data, new_data)
    end

    defp process_response({:error, request_ref, reason}, state) do
      state
      |> State.stream_response_pid(request_ref)
      |> end_stream_response(reason)

      drop_request(state, request_ref)
    end

    defp process_response({:done, request_ref}, state) do
      state
      |> State.stream_response_pid(request_ref)
      |> StreamResponseProcess.done()

      drop_request(state, request_ref)
    end

    defp status_error(status) do
      GRPC.RPCError.exception(GRPC.Status.internal(), "status got is #{status} instead of 200")
    end

    defp consume_or_cancel_stream(state, request_ref, type, data) do
      pid = State.stream_response_pid(state, request_ref)

      case StreamResponseProcess.consume(pid, type, data) do
        :ok -> state
        :cancel -> cancel_refused_stream(state, request_ref)
        {:error, reason} -> cancel_dead_stream(state, request_ref, pid, reason)
      end
    end

    # The response process refused the response and has queued the error. Reset the request so the
    # server stops sending, and ignore what is already in flight.
    defp cancel_refused_stream(state, request_ref) do
      state = drop_request(state, request_ref)

      case Mint.HTTP2.cancel_request(state.conn, request_ref) do
        {:ok, conn} -> State.update_conn(state, conn)
        {:error, conn, _error} -> retire_connection(state, conn)
      end
    end

    # A failed reset can leave a stream registered in an otherwise open Mint
    # connection. Let the normal connection status check fail outstanding RPCs.
    defp retire_connection(state, conn) do
      {:ok, closed} = Mint.HTTP.close(conn)
      State.update_conn(state, closed)
    end

    defp cancel_dead_stream(state, request_ref, pid, reason) do
      Logger.warning(
        "stream response process #{inspect(pid)} is not alive (#{inspect(reason)}), cancelling request #{inspect(request_ref)}"
      )

      :telemetry.execute(@stream_response_dead_event, %{}, %{
        request_ref: request_ref,
        stream_response_pid: pid,
        reason: reason
      })

      cancel_refused_stream(state, request_ref)
    end

    defp drop_request(state, request_ref) do
      {_ref, state} = State.pop_ref(state, request_ref)
      emit_streams(state)
      drop_queued_request_chunks(state, request_ref)
    end

    defp drop_queued_request_chunks(state, request_ref) do
      {dropped, kept} =
        state.request_stream_queue
        |> :queue.to_list()
        |> Enum.split_with(&match?({^request_ref, _body, _from}, &1))

      for {_ref, _body, from} <- dropped, not is_nil(from) do
        :gen_statem.reply(from, {:error, @request_cancelled_error})
      end

      State.update_request_stream_queue(state, :queue.from_list(kept))
    end

    defp chunk_body_and_enqueue_rest({request_ref, body, from}, state) do
      {head, tail} = chunk_body(body, get_window_size(state.conn, request_ref))

      case Mint.HTTP.stream_request_body(state.conn, request_ref, head) do
        {:ok, conn} ->
          queue = :queue.in_r({request_ref, tail, from}, state.request_stream_queue)

          new_state =
            state
            |> State.update_conn(conn)
            |> State.update_request_stream_queue(queue)

          {:keep_state, new_state}

        {:error, conn, %Mint.HTTPError{reason: :closed_for_writing}} ->
          fail_unsendable_stream(state, conn, request_ref, from)

        {:error, conn, error} ->
          state = State.update_conn(state, conn)

          state =
            if from != nil do
              :gen_statem.reply(from, {:error, error})

              state
            else
              fail_unsent_request(state, request_ref, error)
            end

          {:keep_state, state, [@check_status]}
      end
    end

    defp stream_body_and_reply({request_ref, body, from}, state) do
      send_eof? = is_nil(from)

      case stream_body(state.conn, request_ref, body, send_eof?) do
        {:ok, conn} ->
          if not send_eof? do
            :gen_statem.reply(from, :ok)
          end

          {:keep_state, State.update_conn(state, conn), queue_actions(state)}

        {:error, conn, %Mint.HTTPError{reason: :closed_for_writing}} ->
          fail_unsendable_stream(state, conn, request_ref, from)

        {:error, conn, error} ->
          state = State.update_conn(state, conn)

          state =
            if not send_eof? do
              :gen_statem.reply(from, {:error, error})

              state
            else
              fail_unsent_request(state, request_ref, error)
            end

          {:keep_state, state, [@check_status]}
      end
    end

    # Nobody waits for this send, so the error ends the reply and the request is
    # reset here. The connection itself may still be usable.
    defp fail_unsent_request(state, request_ref, error) do
      state
      |> State.stream_response_pid(request_ref)
      |> StreamResponseProcess.consume(:error, error)

      cancel_refused_stream(state, request_ref)
    end

    # After GOAWAY, Mint takes no more request body for any stream, not even `:eof`,
    # and it sends no RST_STREAM. The server waits for the body, so the call and the
    # drain would not end. Drop the stream and fail it. The server sees the connection
    # close when the drain ends.
    defp fail_unsendable_stream(state, conn, request_ref, from) do
      state = state |> State.update_conn(conn) |> drop_unsendable_stream(request_ref)

      if from do
        :gen_statem.reply(from, {:error, @goaway_error})
      end

      {:keep_state, state, [@check_status]}
    end

    defp drop_unsendable_stream(state, request_ref) do
      if State.has_request_ref(state, request_ref) do
        state
        |> State.stream_response_pid(request_ref)
        |> end_stream_response(@goaway_error)
      end

      state = drop_request(state, request_ref)

      case Mint.HTTP2.cancel_request(state.conn, request_ref) do
        {:ok, conn} -> State.update_conn(state, conn)
        {:error, conn, _error} -> State.update_conn(state, conn)
      end
    end

    defp stream_body(conn, request_ref, body, true = _stream_eof?) do
      case Mint.HTTP.stream_request_body(conn, request_ref, body) do
        {:ok, conn} -> Mint.HTTP.stream_request_body(conn, request_ref, :eof)
        error -> error
      end
    end

    defp stream_body(conn, request_ref, body, false = _stream_eof?) do
      Mint.HTTP.stream_request_body(conn, request_ref, body)
    end

    defp queue_actions(state) do
      if :queue.is_empty(state.request_stream_queue) do
        []
      else
        [@flush]
      end
    end

    defp chunk_body(body, bytes_length) do
      case body do
        <<head::binary-size(^bytes_length), tail::binary>> -> {head, tail}
        _other -> {body, <<>>}
      end
    end

    def get_window_size(conn, ref) do
      min(
        Mint.HTTP2.get_window_size(conn, {:request, ref}),
        Mint.HTTP2.get_window_size(conn, :connection)
      )
    end

    defp finish_all_pending_requests(state, phase, reason) do
      count = map_size(state.requests)
      metadata = Map.put(state.telemetry_metadata, :reason, reason)
      Telemetry.execute(:down, %{streams_terminated: count}, metadata)

      # Several sends can be waiting on one stream. Reply to every sender,
      # then finish each request and remove its monitor exactly once.
      for {_, _, from} <- :queue.to_list(state.request_stream_queue), not is_nil(from) do
        :gen_statem.reply(from, {:error, @connection_closed_error})
      end

      clean_state =
        Enum.reduce(state.requests, State.update_request_stream_queue(state, :queue.new()), fn
          {ref, request}, acc ->
            end_stream_response(request.stream_response_pid, @connection_closed_error)
            {_, acc} = State.pop_ref(acc, ref)
            acc
        end)

      if count > 0, do: emit_streams(clean_state)

      # The pool already opened a replacement for a draining connection.
      if phase == :draining and state.notify_drain do
        connection_down(clean_state)
      else
        maybe_attempt_reconnect(clean_state)
      end
    end

    defp end_stream_response(pid, error) do
      StreamResponseProcess.consume(pid, :error, error)
      StreamResponseProcess.done(pid)
    end

    defp connection_down(state) do
      send(state.parent, {:elixir_grpc, :connection_down, self()})
      {:stop, :normal, state}
    end

    # The parent takes a reconnecting transport out of its picks.
    defp notify_transport(state, status) do
      send(state.parent, {:elixir_grpc, :transport, self(), status})
    end

    defp maybe_attempt_reconnect(%{retry: 0} = state), do: connection_down(state)

    defp maybe_attempt_reconnect(%{retry_attempt: attempt} = state)
         when State.retries_exhausted?(state) do
      Logger.warning(
        "Connection retry exhausted (#{attempt}/#{state.retry}) for #{state.scheme}://#{state.host}:#{state.port}"
      )

      :telemetry.execute(
        @reconnect_exhausted_event,
        %{},
        reconnect_metadata(state, attempt)
      )

      connection_down(state)
    end

    defp maybe_attempt_reconnect(state) do
      # A GOAWAY leaves the socket open for reading, and nothing else closes it.
      {:ok, closed_conn} = Mint.HTTP.close(state.conn)
      state = State.update_conn(state, closed_conn)
      next_attempt = state.retry_attempt + 1

      Logger.info(
        "Attempting reconnection #{next_attempt}/#{state.retry} to #{state.scheme}://#{state.host}:#{state.port}"
      )

      start = System.monotonic_time()

      case connect(state.scheme, state.host, state.port, state.connect_opts) do
        {:ok, conn} ->
          Logger.info("Reconnected successfully to #{state.scheme}://#{state.host}:#{state.port}")

          :telemetry.execute(
            @reconnect_stop_event,
            %{duration: System.monotonic_time() - start},
            reconnect_metadata(state, next_attempt)
          )

          generation = state.generation + 1

          Telemetry.execute(
            :connected,
            %{generation: generation},
            Map.put(state.telemetry_metadata, :reconnect, true)
          )

          new_state = %{
            state
            | conn: conn,
              retry_attempt: 0,
              generation: generation,
              max_concurrent_streams: :unknown,
              settings_known?: false,
              pings_unacked: 0
          }

          notify_transport(new_state, :up)
          {:next_state, :open, observe_settings(new_state), keepalive_actions(new_state)}

        {:error, reason} ->
          Logger.warning(
            "Reconnection attempt #{next_attempt}/#{state.retry} failed: #{inspect(reason)}"
          )

          :telemetry.execute(
            @reconnect_error_event,
            %{duration: System.monotonic_time() - start},
            Map.put(reconnect_metadata(state, next_attempt), :reason, reason)
          )

          maybe_connect_error(state.telemetry_metadata, reason)
          notify_transport(state, :down)
          timeout = state.retry_timeout_ms || retry_timeout(next_attempt)

          {:next_state, :backoff, %{state | retry_attempt: next_attempt},
           [{:state_timeout, timeout, :reconnect}]}
      end
    end

    defp reconnect_metadata(state, attempt) do
      %{
        scheme: state.scheme,
        host: state.host,
        port: state.port,
        attempt: attempt,
        max: state.retry
      }
    end

    @doc false
    def retry_timeout(attempt) do
      timeout =
        if attempt < 11 do
          :math.pow(1.6, attempt - 1) * 1000
        else
          120_000
        end

      jitter = (:rand.uniform_real() - 0.5) / 2.5
      round(timeout + jitter * timeout)
    end

    # Also needed after a failed send. Mint 1.12 and later close the socket then, which
    # discards a `:tcp_closed` that was not read yet, so no message reports the closed
    # connection.
    defp check_connection_status(phase, state, reason) do
      cond do
        Mint.HTTP.open?(state.conn) ->
          {:keep_state, state, queue_actions(state)}

        # After a GOAWAY with NO_ERROR the server still answers the streams it accepted.
        # The last one to finish takes this to the clause below.
        is_nil(reason) and map_size(state.requests) > 0 and Mint.HTTP.open?(state.conn, :read) ->
          drain(phase, state)

        true ->
          finish_all_pending_requests(state, phase, reason || @connection_closed_error)
      end
    end

    defp drain(:open, state) do
      if state.notify_drain do
        send(state.parent, {:elixir_grpc, :draining, self()})
      end

      # Changing phase cancels the open connection's keepalive timeout.
      {:next_state, :draining, state, keepalive_actions(state) ++ queue_actions(state)}
    end

    defp drain(:draining, state), do: {:keep_state, state, queue_actions(state)}

    defp observe_settings(state) do
      max =
        normalize_max_streams(Mint.HTTP2.get_server_setting(state.conn, :max_concurrent_streams))

      if not state.settings_known? or max != state.max_concurrent_streams do
        Telemetry.execute(
          :settings,
          %{},
          Map.put(state.telemetry_metadata, :max_concurrent_streams, max)
        )
      end

      %{state | settings_known?: true, max_concurrent_streams: max}
    end

    defp emit_streams(state) do
      Telemetry.execute(:streams, %{active: map_size(state.requests)}, state.telemetry_metadata)
    end

    # Mint 1.x reports 100 both before an explicit peer value and when the peer
    # explicitly advertises 100. Treat it as unknown rather than inventing
    # finite capacity; an upstream SETTINGS-presence hook would remove this gap.
    defp normalize_max_streams(100), do: :unknown
    defp normalize_max_streams(:infinity), do: :infinity
    defp normalize_max_streams(value) when is_integer(value) and value > 0, do: value
    defp normalize_max_streams(_value), do: :unknown

    defp connect(scheme, host, port, opts) do
      timeout = get_in(opts, [:transport_opts, :timeout]) || @mint_default_connect_timeout
      deadline = connect_deadline(timeout)

      with {:ok, conn} <-
             Mint.HTTP.connect(
               scheme,
               host,
               port,
               Keyword.merge(opts, mode: :passive, protocols: [:http2])
             ),
           {:ok, conn} <- await_server_preface(conn, deadline) do
        Mint.HTTP.set_mode(conn, :active)
      end
    end

    defp await_server_preface(%Mint.HTTP2{state: :handshaking} = conn, deadline) do
      case Mint.HTTP.recv(conn, 0, remaining_time(deadline)) do
        {:ok, conn, []} ->
          await_server_preface(conn, deadline)

        {:error, _conn, reason, _responses} ->
          {:ok, _conn} = Mint.HTTP.close(conn)
          {:error, reason}
      end
    end

    defp await_server_preface(conn, _deadline) do
      if Mint.HTTP.open?(conn),
        do: {:ok, conn},
        else: {:error, %Mint.TransportError{reason: :closed}}
    end

    defp connect_deadline(:infinity), do: :infinity
    defp connect_deadline(timeout), do: System.monotonic_time(:millisecond) + timeout

    defp remaining_time(:infinity), do: :infinity
    defp remaining_time(deadline), do: max(deadline - System.monotonic_time(:millisecond), 0)

    defp connect_failed(metadata, reason) do
      maybe_connect_error(metadata, reason)
      Telemetry.execute(:stopped, %{streams_terminated: 0}, Map.put(metadata, :reason, reason))
    end

    defp maybe_connect_error(metadata, reason) do
      if stage = connect_stage(reason) do
        Telemetry.execute(
          :connect_error,
          %{},
          Map.merge(metadata, %{stage: stage, reason: reason})
        )
      end
    end

    defp connect_stage(%Mint.TransportError{reason: reason}), do: connect_stage(reason)
    defp connect_stage(%Mint.HTTPError{}), do: :http2
    defp connect_stage(reason) when reason in [:nxdomain, :host_not_found], do: :resolve

    defp connect_stage(reason) when reason in [:econnrefused, :enetunreach, :ehostunreach],
      do: :tcp

    defp connect_stage({:tls_alert, _detail}), do: :tls
    defp connect_stage({_tag, reason}), do: connect_stage(reason)
    defp connect_stage(_reason), do: nil
  end
end
