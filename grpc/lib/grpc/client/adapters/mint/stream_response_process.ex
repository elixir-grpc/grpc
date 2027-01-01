defmodule GRPC.Client.Adapters.Mint.StreamResponseProcess do
  @moduledoc false
  # One process per request. It turns the connection process's events into
  # responses and pairs them, in order, with the reads of the caller.
  #
  # States:
  #   :awaiting_headers - nothing received
  #   :initial_status   - headers carried a grpc-status, which is final only if
  #                       :done is the next event (trailers-only reply)
  #   :awaiting_status  - reply in progress
  #   :succeeded, :failed, :refused - the result is frozen; only reads change it
  #
  # A terminal state ends the reply without waiting for :done. The process stops
  # once a read has taken the end of the stream, so an unread result is kept.
  #
  # A response goes only to a read that can still take it: the process expires
  # waiting reads itself and skips those of dead callers. The caller keeps its own
  # timer on the same deadline, for a process that is stalled.
  #
  # One end of stream stops the process while other enumerators may still be
  # between reads. The `drained` flag they got with their responses tells them
  # that this exit is the end of the stream.
  #
  # TODO: Refactor the call/3 occurrences on this module to produce
  # telemetry events in case of failures

  @accepted_types [:data, :trailers, :headers, :error]
  @terminal_states [:succeeded, :failed, :refused]
  @producer_timeout 5_000

  @behaviour :gen_statem
  require Logger

  alias GRPC.Client.Adapter
  alias GRPC.Client.ErrorMetadata
  alias GRPC.Client.Retry.Attempt

  defstruct [
    :grpc_stream,
    :send_headers_or_trailers,
    :deadline,
    :compressor,
    :frames,
    :responses,
    :readers,
    :drained,
    initial_block: nil,
    response_started?: false,
    headers: %{},
    buffer: <<>>
  ]

  def start_link(stream, send_headers_or_trailers?, deadline) do
    :gen_statem.start_link(__MODULE__, {stream, send_headers_or_trailers?, deadline}, [])
  end

  @doc """
  Given a pid from this process, build an Elixir.Stream that will consume the accumulated
  data inside this process.

  `timeout` bounds how long the stream waits for each response. When it elapses
  the stream emits `{:error, :deadline_exceeded}` and halts, rather than waiting
  for a response that may never arrive — the connection process notifies this
  process, so anything that stops it from doing so (a connection that goes down
  without cleaning up, for instance) would otherwise block the caller forever.
  `{:deadline, at}` bounds the whole stream, where `at` is a
  `System.monotonic_time(:millisecond)` timestamp.
  Pass `:infinity` to wait indefinitely.

  A timeout ends the call.
  Delivery is at most once. If a caller stops waiting after dispatch, the
  response is not replayed to another reader.
  """
  def build_stream(pid, produce_trailers?, timeout),
    do: build_stream(pid, produce_trailers?, timeout, nil)

  def build_stream(pid, produce_trailers?, timeout, flag) do
    unfold({pid, flag, nil}, produce_trailers?, timeout)
  end

  # Keep the drain marker from the headers even for a reader that starts
  # after another reader has finished or halted the stream.
  def open_stream(pid, produce_trailers?, timeout, flag) do
    case get_response({pid, flag, nil}, timeout) do
      {{:headers, headers}, {_, _, drained} = source} ->
        {:ok, headers, unfold(source, produce_trailers?, timeout), drained}

      {:deadline_exceeded, _} ->
        {:error, :deadline_exceeded}

      {other, _} ->
        other
    end
  end

  # An enumerable can be built on one node and pulled on another. Translate
  # a whole-stream deadline only at that boundary, keeping local reads monotonic.
  defp unfold(source, produce_trailers?, {:deadline, at}) do
    owner = node()
    offset = System.time_offset(:millisecond)

    fn acc, reducer ->
      deadline = if owner == node(), do: at, else: at + offset - System.time_offset(:millisecond)
      Enumerable.reduce(responses(source, produce_trailers?, {:deadline, deadline}), acc, reducer)
    end
  end

  defp unfold(source, produce_trailers?, timeout),
    do: responses(source, produce_trailers?, timeout)

  defp responses(source, produce_trailers?, timeout) do
    Stream.unfold(source, fn
      :halt ->
        nil

      source ->
        next_response(source, produce_trailers?, timeout)
    end)
  end

  defp next_response(source, produce_trailers?, timeout) do
    {response, source} = get_response(source, timeout)
    process_response(response, produce_trailers?, source, timeout)
  end

  defp get_response(source, {:deadline, at}), do: read(source, at)
  defp get_response(source, :infinity), do: read(source, :infinity)

  defp get_response(source, timeout),
    do: read(source, System.monotonic_time(:millisecond) + timeout)

  defp read({pid, _, _} = source, expires_at) do
    timeout = guard_timeout(expires_at)

    # Only durations can be compared on a different node. Keep the original
    # caller timeout even when the response process is stalled.
    if node(pid) == node() do
      call_reader(source, expires_at, timeout)
    else
      call_reader(source, {:remote, timeout}, timeout)
    end
  end

  defp call_reader({pid, flag, drained} = source, expiry, timeout) do
    case :gen_statem.call(pid, {:get_response, expiry}, timeout) do
      {:response, drained, response} -> {response, {pid, flag, drained}}
      response -> {response, source}
    end
  catch
    :exit, {:timeout, {:gen_statem, :call, _args}} ->
      # Signals from this caller stay ordered, including a subsequent read.
      if node(pid) != node() do
        :gen_statem.cast(pid, {:abandon, self()})
      end

      {:deadline_exceeded, source}

    :exit, {reason, {:gen_statem, :call, _args}} = exit_reason
    when reason in [:normal, :noproc] ->
      # An explicit cancellation stops the response process even when nobody
      # is currently reading. The stub reports cancellation to the reader.
      if GRPC.Client.Stream.flag_set?(flag) or GRPC.Client.Stream.flag_set?(drained) do
        {nil, source}
      else
        :erlang.raise(:exit, exit_reason, __STACKTRACE__)
      end
  end

  defp guard_timeout(:infinity), do: :infinity

  defp guard_timeout(expires_at),
    do: max(expires_at - System.monotonic_time(:millisecond), 0)

  defp process_response(nil = _response, _produce_trailers, _source, _timeout), do: nil

  defp process_response(:deadline_exceeded, _produce_trailers, _source, _timeout) do
    {{:error, :deadline_exceeded}, :halt}
  end

  defp process_response({:trailers, _trailers}, false = produce_trailers?, source, timeout) do
    next_response(source, produce_trailers?, timeout)
  end

  defp process_response(response, _produce_trailers, source, _timeout) do
    {response, source}
  end

  @doc false
  def response_started(pid), do: produce(pid, :response_started)

  @doc """
  Inform that the stream has finished. The process stops once all
  responses are read.

  Returns `:ok`, or `{:error, reason}` when the stream response process
  is no longer alive (e.g. the caller gave up on the request).
  """
  def done(pid), do: produce(pid, :done)

  @doc """
  Cancel an open request, including one still waiting for its first headers.
  """
  def cancel(pid), do: produce(pid, :cancel)

  @doc """
  Consume an incoming data or trailers/headers.

  Returns `:ok`, `:cancel` when the response is malformed or exceeds the
  message size limit, or `{:error, reason}` when the stream
  response process is no longer alive (e.g. the caller gave up on the request).
  """
  def consume(pid, type, data) when type in @accepted_types, do: produce(pid, {type, data})

  defp produce(pid, event) do
    :gen_statem.call(pid, {:consume_response, event}, @producer_timeout)
  catch
    :exit, {reason, {:gen_statem, :call, _args}} -> {:error, reason}
  end

  # Callbacks

  @impl true
  def callback_mode, do: :handle_event_function

  @impl true
  def init({stream, send_headers_or_trailers?, deadline}) do
    data = %__MODULE__{
      grpc_stream: stream,
      deadline: deadline,
      send_headers_or_trailers: send_headers_or_trailers?,
      frames: unary_frames(stream),
      responses: :queue.new(),
      readers: :queue.new(),
      drained: :atomics.new(1, [])
    }

    {:ok, :awaiting_headers, data}
  end

  @impl true
  def handle_event(:info, {:DOWN, ref, :process, _, _}, state, data) do
    abandon_readers(state, data, fn reader -> reader.monitor == ref end)
  end

  def handle_event(:info, _message, _state, _data) do
    Logger.warning("Ignoring unexpected message in Mint response process")
    :keep_state_and_data
  end

  def handle_event(:cast, {:abandon, pid}, state, data) do
    abandon_readers(state, data, fn reader -> elem(reader.from, 0) == pid end)
  end

  def handle_event({:call, {pid, _} = from}, {:get_response, expiry}, state, data) do
    # Process.alive?/1 only accepts local PIDs. Monitoring a remote reader
    # also covers the case where its node disconnects during an infinite read.
    monitor =
      if node(pid) != node() do
        Process.monitor(pid)
      end

    reader = %{from: from, expires_at: local_expiry(expiry, data.deadline), monitor: monitor}
    data = %{data | readers: :queue.in(reader, data.readers)}
    deliver(state, data, expiry_timer(reader))
  end

  def handle_event({:timeout, {:read, from}}, _content, state, data) do
    {expired, readers} = Enum.split_with(:queue.to_list(data.readers), &(&1.from == from))
    actions = Enum.flat_map(expired, &answer(&1, :deadline_exceeded))
    {:next_state, state, %{data | readers: :queue.from_list(readers)}, actions}
  end

  # A refused reply asks for the reset again for as long as the body keeps coming.
  # The peer answered with an HTTP status the client refuses. The error that
  # follows is not a failure in place of a response.
  def handle_event({:call, from}, {:consume_response, :response_started}, state, data) do
    {:next_state, state, %{data | response_started?: true}, [{:reply, from, :ok}]}
  end

  def handle_event({:call, from}, {:consume_response, {:data, _}}, :refused, data) do
    deliver(:refused, data, [{:reply, from, :cancel}])
  end

  def handle_event({:call, from}, {:consume_response, _event}, state, data)
      when state in @terminal_states do
    deliver(state, data, [{:reply, from, :ok}])
  end

  # The held status was not the last word: publish the block as initial
  # metadata and handle this event again.
  def handle_event({:call, _from}, {:consume_response, {type, _}}, :initial_status, data)
      when type in [:data, :trailers] do
    {:next_state, :awaiting_status, enqueue({:headers, data.headers}, data), :postpone}
  end

  def handle_event(
        {:call, from},
        {:consume_response, {:headers, raw_headers}},
        :awaiting_headers,
        data
      ) do
    headers = Adapter.decode_headers(raw_headers)
    accepted = data.grpc_stream.accepted_compressors

    data = %{
      data
      | headers: headers,
        initial_block: raw_headers,
        response_started?: true,
        compressor: get_compressor(headers["grpc-encoding"], accepted)
    }

    case headers do
      %{"grpc-status" => _} ->
        deliver(:initial_status, data, [{:reply, from, :ok}])

      _ ->
        deliver(:awaiting_status, enqueue({:headers, headers}, data), [{:reply, from, :ok}])
    end
  end

  # Another header block never restarts a reply.
  def handle_event({:call, from}, {:consume_response, {:headers, _}}, state, data) do
    deliver(state, data, [{:reply, from, :ok}])
  end

  def handle_event({:call, from}, {:consume_response, {:trailers, trailers}}, state, data) do
    case Adapter.decode_headers(trailers) do
      %{"grpc-status" => _} = trailers ->
        {state, data} = resolve(:trailers, trailers, data)
        deliver(state, data, [{:reply, from, :ok}])

      trailers ->
        deliver(state, enqueue({:trailers, trailers}, data), [{:reply, from, :ok}])
    end
  end

  def handle_event({:call, from}, {:consume_response, {:data, bytes}}, state, data) do
    case decode_data(bytes, data) do
      {:ok, data} ->
        deliver(state, data, [{:reply, from, :ok}])

      {:error, error, data} ->
        data = enqueue({:error, error}, %{data | buffer: <<>>})
        deliver(:refused, data, [{:reply, from, :cancel}])
    end
  end

  def handle_event({:call, from}, {:consume_response, {:error, error}}, state, data) do
    attempt =
      if state == :awaiting_headers and not data.response_started? do
        %Attempt{headers?: false, origin: error_origin(error)}
      else
        %Attempt{headers?: true}
      end

    data = put_attempt(data, attempt)
    data = enqueue({:error, map_reset_error(error, data.deadline)}, data)
    deliver(:failed, data, [{:reply, from, :ok}])
  end

  def handle_event({:call, from}, {:consume_response, :done}, :awaiting_headers, data) do
    deliver(:succeeded, data, [{:reply, from, :ok}])
  end

  # One block that ends the stream: a trailers-only response.
  def handle_event({:call, from}, {:consume_response, :done}, :initial_status, data) do
    attempt = %Attempt{headers?: false, origin: :remote, trailers: data.initial_block}
    data = put_attempt(data, attempt)
    {state, data} = resolve(:headers, data.headers, %{data | headers: %{}})
    deliver(state, data, [{:reply, from, :ok}])
  end

  def handle_event({:call, from}, {:consume_response, :done}, :awaiting_status, data) do
    error = GRPC.RPCError.exception(:unknown, "Response ended without grpc-status")
    deliver(:failed, enqueue({:error, error}, data), [{:reply, from, :ok}])
  end

  def handle_event({:call, from}, {:consume_response, :cancel}, _state, data) do
    error = GRPC.RPCError.exception(:cancelled, "The operation was cancelled")
    deliver(:failed, enqueue({:error, error}, data), [{:reply, from, :ok}])
  end

  # Only a unary call that can be retried asks for the evidence.
  defp put_attempt(%{grpc_stream: %{payload: %{track_attempt?: true}}} = data, attempt),
    do: %{data | responses: :queue.in({:attempt, attempt}, data.responses)}

  defp put_attempt(data, _attempt), do: data

  defp error_origin(%{__struct__: Mint.HTTPError, reason: {:server_closed_request, _}}),
    do: :remote

  defp error_origin(%{__struct__: Mint.HTTPError, reason: {:server_closed_connection, _, _}}),
    do: :transport

  defp error_origin(%{__struct__: Mint.HTTPError, reason: reason})
       when reason in [:closed, :closed_for_writing, :unprocessed],
       do: :transport

  defp error_origin(%{__struct__: Mint.TransportError}), do: :transport

  # The connection process reports a lost connection and GOAWAY this way.
  defp error_origin(%GRPC.RPCError{status: status}) do
    if status == GRPC.Status.unavailable() do
      :transport
    else
      :unknown
    end
  end

  defp error_origin(_), do: :unknown

  # The connection's own deadline remains authoritative even with clock skew.
  defp local_expiry({:remote, :infinity}, deadline), do: deadline || :infinity

  defp local_expiry({:remote, timeout}, deadline) do
    expires_at = System.monotonic_time(:millisecond) + timeout
    min(expires_at, deadline || expires_at)
  end

  defp local_expiry(expiry, _deadline), do: expiry

  defp abandon_readers(state, data, abandoned?) do
    {abandoned, waiting} = Enum.split_with(:queue.to_list(data.readers), abandoned?)
    actions = Enum.map(abandoned, &cancel_reader/1)
    {:next_state, state, %{data | readers: :queue.from_list(waiting)}, actions}
  end

  defp expiry_timer(%{expires_at: :infinity}), do: []

  defp expiry_timer(%{from: from, expires_at: expires_at}),
    do: [{{:timeout, {:read, from}}, expires_at, nil, [abs: true]}]

  # Pairs queued responses with waiting reads, oldest first.
  defp deliver(state, data, actions) do
    {data, actions} = drop_abandoned(data, actions)

    with {{:value, reader}, readers} <- :queue.out(data.readers),
         {{:value, response}, responses} <- :queue.out(data.responses) do
      data = %{data | readers: readers, responses: responses}
      deliver(state, data, actions ++ answer(reader, {:response, data.drained, response}))
    else
      _ -> finish_delivery(state, data, actions)
    end
  end

  defp drop_abandoned(data, actions) do
    now = System.monotonic_time(:millisecond)

    {waiting, abandoned} =
      data.readers
      |> :queue.to_list()
      |> Enum.split_with(&waiting?(&1, now))

    actions = actions ++ Enum.flat_map(abandoned, &answer(&1, :deadline_exceeded))
    {%{data | readers: :queue.from_list(waiting)}, actions}
  end

  # A reply to a dead caller is dropped, so only its timer matters there.
  defp waiting?(%{from: {pid, _}, expires_at: expires_at}, now) do
    (node(pid) != node() or Process.alive?(pid)) and (expires_at == :infinity or now < expires_at)
  end

  defp cancel_reader(reader) do
    if reader.monitor do
      Process.demonitor(reader.monitor, [:flush])
    end

    {{:timeout, {:read, reader.from}}, :cancel}
  end

  defp answer(reader, reply), do: [{:reply, reader.from, reply}, cancel_reader(reader)]

  defp finish_delivery(state, data, actions) do
    if state in @terminal_states and :queue.is_empty(data.responses) and
         not :queue.is_empty(data.readers) do
      :atomics.put(data.drained, 1, 1)
      ends = data.readers |> :queue.to_list() |> Enum.flat_map(&answer(&1, nil))
      {:stop_and_reply, :normal, replies(actions ++ ends), %{data | readers: :queue.new()}}
    else
      {:next_state, state, data, actions}
    end
  end

  # :stop_and_reply takes replies only; a stopping process needs no timers.
  defp replies(actions), do: Enum.filter(actions, &match?({:reply, _, _}, &1))

  defp map_reset_error(
         %{__struct__: Mint.HTTPError, reason: {:server_closed_request, :refused_stream}},
         _deadline
       ) do
    GRPC.RPCError.exception(GRPC.Status.unavailable(), "stream reset by server (REFUSED_STREAM)")
  end

  defp map_reset_error(
         %{__struct__: Mint.HTTPError, reason: {:server_closed_request, :cancel}} = error,
         deadline
       )
       when is_integer(deadline) do
    if System.monotonic_time(:millisecond) >= deadline do
      :deadline_exceeded
    else
      error
    end
  end

  defp map_reset_error(error, _deadline), do: error

  defp unary_frames(%{grpc_type: type}) when type in [:unary, :client_stream],
    do: GRPC.Client.UnaryBody.new()

  defp unary_frames(_stream), do: nil

  defp scan_frames(nil = _streaming, _data), do: {:ok, nil}
  defp scan_frames(frames, data), do: GRPC.Client.UnaryBody.scan(frames, data)

  defp decode_data(bytes, data) do
    case scan_frames(data.frames, bytes) do
      {:ok, frames} -> drain_data(bytes, %{data | frames: frames})
      {:error, error} -> {:error, error, data}
    end
  end

  defp drain_data(bytes, data) do
    %{grpc_stream: %{response_mod: res_mod, codec: codec}} = data

    # Concatenate once and fully drain all complete gRPC messages from the
    # combined buffer in a single pass, avoiding repeated allocation and
    # preventing consumers from blocking when multiple messages arrive in
    # the same HTTP/2 data frame.
    combined = data.buffer <> bytes

    case drain_buffer(combined, data.compressor, codec, res_mod, data.responses) do
      {buffer, responses} ->
        {:ok, %{data | buffer: buffer, responses: responses}}

      {:error, error, responses} ->
        {:error, error, %{data | responses: responses}}
    end
  end

  # Recursively decodes all complete gRPC messages from `buffer`, accumulating
  # each decoded response into `responses_queue`. Recursion terminates when
  # `GRPC.Message.get_message/2` can no longer extract a full message from the
  # remaining bytes, at which point the leftover buffer and the populated queue
  # are returned as `{remaining_buffer, updated_queue}`. A refused message
  # ends the pass with `{:error, error, updated_queue}`.
  defp drain_buffer(buffer, compressor, codec, res_mod, responses_queue) do
    case get_message(buffer, compressor) do
      {:error, error} ->
        {:error, error, responses_queue}

      {{1, _message}, _rest} when is_nil(compressor) ->
        error =
          GRPC.RPCError.exception(:internal, "Compressed reply without a matching grpc-encoding")

        {:error, error, responses_queue}

      {{_, message}, rest} ->
        case Adapter.decode_reply(codec, message, res_mod) do
          {:ok, response} ->
            drain_buffer(
              rest,
              compressor,
              codec,
              res_mod,
              :queue.in({:ok, response}, responses_queue)
            )

          {:error, error} ->
            {:error, error, responses_queue}
        end

      _ ->
        {buffer, responses_queue}
    end
  end

  # The prefix is checked here, as newer `GRPC.Message.get_message/2` does, and
  # that function raises for a message over `:max_message_length` or a gzip bomb.
  defp get_message(buffer, compressor) do
    with :ok <- GRPC.Client.MessageLimit.check_prefix(buffer) do
      GRPC.Message.get_message(buffer, compressor)
    end
  rescue
    error in GRPC.RPCError ->
      {:error, error}

    _ ->
      {:error,
       GRPC.RPCError.exception(GRPC.Status.internal(), "Message could not be decompressed.")}
  end

  defp resolve(type, headers, data) do
    status = String.to_integer(headers["grpc-status"])

    response =
      if status == GRPC.Status.ok() and data.buffer != <<>> do
        {:error, GRPC.RPCError.exception(:internal, "Incomplete gRPC response message")}
      else
        headers
        |> get_headers_response(type, status)
        |> put_metadata(data.headers, headers, data.send_headers_or_trailers)
      end

    state =
      case response do
        {:error, _} -> :failed
        _ -> :succeeded
      end

    {state, enqueue(response, data)}
  end

  defp enqueue({type, _}, %{send_headers_or_trailers: false} = data)
       when type in [:headers, :trailers],
       do: data

  defp enqueue(response, data), do: %{data | responses: :queue.in(response, data.responses)}

  defp get_headers_response(decoded_trailers, type, status) do
    if status == GRPC.Status.ok() do
      {type, decoded_trailers}
    else
      rpc_error =
        GRPC.RPCError.from_grpc_status_details_bin(%{
          status: status,
          message: decoded_trailers["grpc-message"],
          encoded_details_bin: decoded_trailers["grpc-status-details-bin"]
        })

      {:error, rpc_error}
    end
  end

  # The item keeps two elements, because consumers read the responses as a
  # keyword list.
  defp put_metadata({:error, error}, headers, trailers, true = _keep?),
    do: {:error, {error, %ErrorMetadata{headers: headers, trailers: trailers}}}

  defp put_metadata(response, _headers, _trailers, _keep?), do: response

  defp get_compressor(nil = _encoding_name, _accepted_compressors), do: nil

  defp get_compressor(encoding_name, accepted_compressors) do
    Enum.find(accepted_compressors, nil, fn c -> c.name() == encoding_name end)
  end
end
