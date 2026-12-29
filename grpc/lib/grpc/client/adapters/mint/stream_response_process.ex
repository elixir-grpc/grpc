defmodule GRPC.Client.Adapters.Mint.StreamResponseProcess do
  @moduledoc false
  # This module represents the process responsible for consuming the
  # incoming messages from a connection. For each request, there will be
  # a process responsible for consuming its messages. At the end of a stream
  # this process will automatically be killed.
  #
  # ## Buffer draining
  #
  # A single HTTP/2 data frame may carry more than one complete gRPC message.
  # Whenever a `:data` chunk arrives, the process concatenates it with any
  # previously buffered bytes and then calls `drain_buffer/5` to decode *all*
  # complete messages in one pass before returning control. Only the incomplete
  # tail (if any) is kept in the buffer for the next chunk. This prevents
  # consumers from blocking on `:get_response` when the data is already
  # available inside the process.
  #
  # TODO: Refactor the GenServer.call/3 occurrences on this module to produce
  # telemetry events in case of failures

  @accepted_types [:data, :trailers, :headers, :error]
  @header_types [:headers, :trailers]

  use GenServer

  alias GRPC.Client.Adapter
  alias GRPC.Client.ErrorMetadata

  def start_link(stream, send_headers_or_trailers?, deadline) do
    GenServer.start_link(__MODULE__, {stream, send_headers_or_trailers?, deadline})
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
  """
  def build_stream(pid, produce_trailers?, timeout),
    do: build_stream(pid, produce_trailers?, timeout, nil)

  def build_stream(pid, produce_trailers?, timeout, flag) do
    Stream.unfold({pid, flag}, fn
      :halt ->
        nil

      source ->
        source
        |> get_response(timeout)
        |> process_response(produce_trailers?, source, timeout)
    end)
  end

  defp get_response(source, {:deadline, at}) do
    get_response(source, max(at - System.monotonic_time(:millisecond), 0))
  end

  defp get_response({pid, flag}, timeout) do
    GenServer.call(pid, :get_response, timeout)
  catch
    :exit, {:timeout, {GenServer, :call, _args}} ->
      :deadline_exceeded

    :exit, {reason, {GenServer, :call, _args}} = exit_reason when reason in [:normal, :noproc] ->
      # An explicit cancellation stops the response process even when nobody
      # is currently reading. The stub reports cancellation to the reader.
      if flag != nil and :atomics.get(flag, 1) == 1 do
        nil
      else
        :erlang.raise(:exit, exit_reason, __STACKTRACE__)
      end
  end

  defp process_response(nil = _response, _produce_trailers, _source, _timeout), do: nil

  defp process_response(:deadline_exceeded, _produce_trailers, _source, _timeout) do
    {{:error, :deadline_exceeded}, :halt}
  end

  defp process_response({:trailers, _trailers}, false = produce_trailers?, source, timeout) do
    source
    |> get_response(timeout)
    |> process_response(produce_trailers?, source, timeout)
  end

  defp process_response(response, _produce_trailers, source, _timeout) do
    {response, source}
  end

  @doc """
  Cast a message to process to inform that the stream has finished
    once all messages are produced. This process will automatically
    be killed.

  Returns `:ok`, or `{:error, reason}` when the stream response process
  is no longer alive (e.g. the caller gave up on the request).
  """
  def done(pid) do
    GenServer.call(pid, {:consume_response, :done})
  catch
    :exit, {reason, {GenServer, :call, _args}} -> {:error, reason}
  end

  @doc """
  Consume an incoming data or trailers/headers.

  Returns `:ok`, `:cancel` when the response is malformed or exceeds the
  message size limit, or `{:error, reason}` when the stream
  response process is no longer alive (e.g. the caller gave up on the request).
  """
  def consume(pid, type, data) when type in @accepted_types do
    GenServer.call(pid, {:consume_response, {type, data}})
  catch
    :exit, {reason, {GenServer, :call, _args}} -> {:error, reason}
  end

  # Callbacks

  @impl true
  def init({stream, send_headers_or_trailers?, deadline}) do
    state = %{
      grpc_stream: stream,
      deadline: deadline,
      send_headers_or_trailers: send_headers_or_trailers?,
      buffer: <<>>,
      responses: :queue.new(),
      done: false,
      grpc_status: :awaiting_headers,
      from: nil,
      compressor: nil,
      headers: %{},
      failed: false,
      frames: unary_frames(stream)
    }

    {:ok, state}
  end

  @impl true
  def handle_call(:get_response, from, state) do
    {:noreply, put_in(state[:from], from), {:continue, :produce_response}}
  end

  # Mint reports trailers-only responses as headers. A status in that block
  # is final only if the next event is :done. Otherwise deliver the block as
  # initial metadata and let the actual trailers decide the outcome.
  def handle_call(
        {:consume_response, {type, _}} = event,
        from,
        %{grpc_status: :initial_status} = state
      )
      when type in [:data, :trailers] do
    state = enqueue({:headers, state.headers}, %{state | grpc_status: :pending})
    handle_call(event, from, state)
  end

  # After a refused reply the rest of the body can't be framed
  # any more, so it is dropped, and the connection process is told to cancel again.
  def handle_call({:consume_response, {:data, _data}}, _from, %{failed: true} = state) do
    {:reply, :cancel, state, {:continue, :produce_response}}
  end

  def handle_call({:consume_response, {:data, data}}, _from, state) do
    case scan_frames(state.frames, data) do
      {:ok, frames} -> consume_data(data, %{state | frames: frames})
      {:error, error} -> refuse_reply(error, state.responses, state)
    end
  end

  def handle_call({:consume_response, {type, headers}}, _from, state)
      when type in @header_types do
    headers = Adapter.decode_headers(headers)
    state = update_compressor({type, headers}, state)
    state = consume_headers(type, headers, state)
    {:reply, :ok, state, {:continue, :produce_response}}
  end

  # A late error does not replace a response that has ended.
  def handle_call({:consume_response, {:error, _error}}, _from, %{done: true} = state) do
    {:reply, :ok, state, {:continue, :produce_response}}
  end

  def handle_call(
        {:consume_response, {:error, error}},
        _from,
        %{responses: responses} = state
      ) do
    error = {:error, map_reset_error(error, state.deadline)}
    state = Map.put(state, :grpc_status, :failed)

    {:reply, :ok, %{state | responses: :queue.in(error, responses)},
     {:continue, :produce_response}}
  end

  def handle_call({:consume_response, :done}, _from, %{grpc_status: :initial_status} = state) do
    state = finish_response(:headers, state.headers, %{state | headers: %{}, done: true})
    {:reply, :ok, state, {:continue, :produce_response}}
  end

  def handle_call(
        {:consume_response, :done},
        _from,
        %{grpc_status: :pending, done: false} = state
      ) do
    error = GRPC.RPCError.exception(:unknown, "Response ended without grpc-status")
    responses = :queue.in({:error, error}, state.responses)
    {:reply, :ok, %{state | responses: responses, done: true}, {:continue, :produce_response}}
  end

  def handle_call({:consume_response, :done}, _from, state) do
    {:reply, :ok, %{state | done: true}, {:continue, :produce_response}}
  end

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

  defp consume_data(data, state) do
    %{
      buffer: buffer,
      grpc_stream: %{response_mod: res_mod, codec: codec},
      responses: responses
    } = state

    # Concatenate once and fully drain all complete gRPC messages from the
    # combined buffer in a single pass, avoiding repeated allocation and
    # preventing consumers from blocking when multiple messages arrive in
    # the same HTTP/2 data frame.
    combined = buffer <> data

    case drain_buffer(combined, state.compressor, codec, res_mod, responses) do
      {new_buffer, new_responses} ->
        new_state = %{state | buffer: new_buffer, responses: new_responses}
        {:reply, :ok, new_state, {:continue, :produce_response}}

      {:error, error, new_responses} ->
        refuse_reply(error, new_responses, state)
    end
  end

  # The error ends the stream, and the reply `:cancel` asks the connection
  # process to reset the request, so no more of the reply is sent. It then
  # sends nothing else for this request, so `done` is set here.
  defp refuse_reply(error, responses, state) do
    new_state = %{
      state
      | buffer: <<>>,
        responses: :queue.in({:error, error}, responses),
        failed: true,
        done: true
    }

    {:reply, :cancel, new_state, {:continue, :produce_response}}
  end

  @impl true
  def handle_continue(:produce_response, state) do
    no_responses? = :queue.is_empty(state.responses)
    without_from? = is_nil(state.from)

    cond do
      without_from? ->
        {:noreply, state}

      no_responses? and state.done ->
        GenServer.reply(state.from, nil)
        {:stop, :normal, state}

      no_responses? ->
        {:noreply, state}

      true ->
        {{:value, response}, rest} = :queue.out(state.responses)
        GenServer.reply(state.from, response)
        {:noreply, %{state | responses: rest, from: nil}}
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

  defp consume_headers(:headers, %{"grpc-status" => _} = headers, state) do
    %{state | grpc_status: :initial_status, headers: headers}
  end

  defp consume_headers(:headers, headers, state) do
    enqueue({:headers, headers}, %{state | grpc_status: :pending, headers: headers})
  end

  defp consume_headers(:trailers, %{"grpc-status" => _} = trailers, state) do
    finish_response(:trailers, trailers, state)
  end

  defp consume_headers(:trailers, trailers, state), do: enqueue({:trailers, trailers}, state)

  defp finish_response(type, headers, state) do
    status = String.to_integer(headers["grpc-status"])

    response =
      if status == GRPC.Status.ok() and state.buffer != <<>> do
        {:error, GRPC.RPCError.exception(:internal, "Incomplete gRPC response message")}
      else
        headers
        |> get_headers_response(type, status)
        |> put_metadata(state.headers, headers, state.send_headers_or_trailers)
      end

    enqueue(response, %{state | grpc_status: :received})
  end

  defp enqueue({type, _}, %{send_headers_or_trailers: false} = state) when type in @header_types,
    do: state

  defp enqueue(response, state), do: %{state | responses: :queue.in(response, state.responses)}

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

  defp update_compressor({:headers, headers}, state) do
    compressor = get_compressor(headers["grpc-encoding"], state.grpc_stream.accepted_compressors)

    %{state | compressor: compressor}
  end

  defp update_compressor(_headers, state), do: state

  defp get_compressor(nil = _encoding_name, _accepted_compressors), do: nil

  defp get_compressor(encoding_name, accepted_compressors) do
    Enum.find(accepted_compressors, nil, fn c -> c.name() == encoding_name end)
  end

  @impl true
  def terminate(_reason, _state) do
    :normal
  end
end
