defmodule GRPC.Server.Invocation do
  @moduledoc false
  # One call of `GRPC.Server.invoke/4`.
  #
  # The caller of invoke runs the loop below: it is the only process that calls
  # the transport, and it holds the headers and trailers. The handler runs in a
  # worker, which can be killed on a deadline or a disconnect. The stream given
  # to the worker has this module as its adapter, so every `GRPC.Server` helper
  # becomes a request to the loop.

  alias GRPC.RPCError
  alias GRPC.Server.Context

  require Logger

  # `execute` runs the chain on the stream and returns what it returns.
  def run(%Context{} = context, stream, execute) do
    requests = :erlang.alias()
    stream = put_payload(stream, context, requests)

    call = %{
      transport: context.transport,
      state: context.state,
      deadline: context.deadline,
      requests: requests,
      stream: stream,
      headers: %{},
      headers_sent?: false,
      trailers: %{},
      compressor: nil,
      started_at: System.monotonic_time(),
      worker: nil,
      monitor: nil,
      result: nil,
      timer: nil
    }

    try do
      if expired?(call) do
        finish(call, {:error, deadline_error()})
      else
        call |> start_worker(execute) |> supervise()
      end
    after
      :erlang.unalias(requests)
      drop_requests(requests)
    end
  end

  # For a call that fails before there is a handler to run.
  def reject(%Context{} = context, %RPCError{} = error) do
    call = %{
      transport: context.transport,
      state: context.state,
      deadline: context.deadline,
      headers: %{},
      headers_sent?: false,
      trailers: %{}
    }

    finish(call, {:error, error})
  end

  defp put_payload(stream, context, requests) do
    %{
      stream
      | adapter: __MODULE__,
        payload: %{
          requests: requests,
          worker: nil,
          metadata: context.metadata,
          peer: context.peer,
          cert: context.cert
        },
        codec: GRPC.Codec.Proto,
        http_request_headers: context.metadata,
        deadline: context.deadline,
        local: context.local,
        __interface__: %{send_reply: &__MODULE__.send_typed_reply/3}
    }
  end

  defp start_worker(%{stream: stream, requests: requests} = call, execute) do
    owner = self()
    result = make_ref()
    callers = [owner | Process.get(:"$callers", [])]
    logger_metadata = Logger.metadata()

    {worker, monitor} =
      spawn_monitor(fn ->
        watch_owner(owner, self(), result)

        receive do
          {^result, :go} -> :ok
        end

        Process.put(:"$callers", callers)
        Logger.metadata(logger_metadata)
        stream = %{stream | payload: %{stream.payload | worker: self()}}
        send(requests, {requests, :result, result, execute.(stream)})
      end)

    timer =
      if call.deadline do
        Process.send_after(owner, {requests, :deadline}, call.deadline, abs: true)
      end

    %{call | worker: worker, monitor: monitor, result: result, timer: timer}
  end

  # The worker starts the watcher so it can still be stopped if the owner dies
  # immediately after spawning it. The handler waits until both monitors are set.
  defp watch_owner(owner, worker, result) do
    spawn(fn ->
      owner_monitor = Process.monitor(owner)
      worker_monitor = Process.monitor(worker)
      send(worker, {result, :go})

      receive do
        {:DOWN, ^owner_monitor, _, _, _} -> Process.exit(worker, :kill)
        {:DOWN, ^worker_monitor, _, _, _} -> :ok
      end
    end)
  end

  # Whatever goes wrong in the loop, the worker must not be left running: the
  # caller may rescue the exception and live on.
  defp supervise(%{worker: worker} = call) do
    loop(call)
  catch
    kind, reason ->
      Process.exit(worker, :kill)
      :erlang.raise(kind, reason, __STACKTRACE__)
  end

  defp loop(%{requests: requests, result: result, monitor: monitor} = call) do
    handles_info? = function_exported?(call.transport, :handle_info, 2)

    receive do
      {^requests, :result, ^result, outcome} ->
        complete(call, outcome)

      {^requests, :request, from, request} ->
        request(call, from, request)

      {^requests, :deadline} ->
        abort(call, deadline_error(), :timeout)

      {:DOWN, ^monitor, :process, _pid, reason} ->
        # Only something outside the call ends a worker without a result.
        Logger.error("The RPC process exited: #{Exception.format_exit(reason)}")
        end_call(call, {:error, unknown_error()})

      message when handles_info? ->
        handle_info(call, message)
    end
  end

  defp handle_info(call, message) do
    result =
      try do
        case call.transport.handle_info(message, call.state) do
          {:ok, state} -> {:ok, state}
          {:cancel, state} -> {:cancel, state}
        end
      catch
        kind, reason ->
          Logger.error(Exception.format(kind, reason, __STACKTRACE__))
          :failed
      end

    case result do
      {:ok, state} -> loop(%{call | state: state})
      {:cancel, state} -> abort(%{call | state: state}, cancelled_error(), :cancelled)
      :failed -> abort(call, unknown_error(), :handle_info)
    end
  end

  defp request(call, from, request) do
    case handle_request(call, request) do
      {:ok, call} ->
        reply(from, :ok)
        loop(call)

      {:raise, error, call} ->
        reply(from, {:raise, error})
        loop(call)

      {:abort, error, call} ->
        abort(call, error, :send_error)
    end
  end

  defp handle_request(call, {:set_headers, headers}) do
    if call.headers_sent? do
      {:ok, call}
    else
      {:ok, %{call | headers: Map.merge(call.headers, headers)}}
    end
  end

  defp handle_request(call, {:set_trailers, trailers}),
    do: {:ok, %{call | trailers: Map.merge(call.trailers, trailers)}}

  defp handle_request(call, {:set_compressor, compressor}),
    do: {:ok, %{call | compressor: compressor}}

  defp handle_request(%{headers_sent?: true} = call, {:send_headers, _headers}) do
    {:raise, RPCError.exception(:internal, "The response headers were already sent"), call}
  end

  defp handle_request(call, {:send_headers, headers}),
    do: send_headers(%{call | headers: Map.merge(call.headers, headers)})

  defp handle_request(call, {:send_message, message, opts}) do
    with {:ok, call} <- ensure_headers(call) do
      send_message(call, message, opts)
    end
  end

  defp ensure_headers(%{headers_sent?: true} = call), do: {:ok, call}
  defp ensure_headers(call), do: send_headers(call)

  defp send_headers(call) do
    transport_call(%{call | headers_sent?: true}, fn state ->
      call.transport.send_headers(state, call.headers)
    end)
  end

  defp send_message(call, message, opts) do
    opts =
      opts
      |> Keyword.put(:compressor, compressor(call.compressor, opts))
      |> Keyword.put(:timeout, time_left(call))

    transport_call(call, fn state -> call.transport.send_message(state, message, opts) end)
  end

  defp compressor(chosen, opts) do
    if opts[:compress] == false do
      nil
    else
      chosen
    end
  end

  defp transport_call(call, fun) do
    case fun.(call.state) do
      {:ok, state} ->
        call = %{call | state: state}

        # A write can outlast the deadline while its timer waits in the mailbox.
        if expired?(call) do
          {:abort, deadline_error(), call}
        else
          {:ok, call}
        end

      {:error, reason, state} ->
        {:abort, write_error(reason), %{call | state: state}}
    end
  catch
    kind, reason ->
      Logger.error(Exception.format(kind, reason, __STACKTRACE__))
      {:abort, unknown_error(), call}
  end

  defp write_error(%RPCError{} = error), do: error
  defp write_error(:timeout), do: deadline_error()
  defp write_error(_reason), do: cancelled_error()

  defp complete(call, {:ok, _stream, :noreply}), do: end_call(call, :ok)
  defp complete(call, {:ok, _stream}), do: end_call(call, :ok)

  defp complete(call, {:ok, _stream, reply}) do
    with {:ok, call} <- ensure_headers(call),
         {:ok, call} <- send_message(call, reply, []) do
      end_call(call, :ok)
    else
      {:abort, error, call} ->
        publish(call, :send_error, %{kind: :error, reason: error, stacktrace: []})
        end_call(call, {:error, error})
    end
  end

  defp complete(call, {:error, %RPCError{} = error}), do: end_call(call, {:error, error})
  # Already logged where it was caught.
  defp complete(call, {:error, %{kind: _}}), do: end_call(call, {:error, unknown_error()})

  defp complete(call, other) do
    Logger.error("Unexpected return from the RPC: #{inspect(other)}")
    end_call(call, {:error, unknown_error()})
  end

  defp abort(%{worker: worker, monitor: monitor} = call, error, reason) do
    publish(call, :abort, %{pid: worker, reason: reason})
    Process.exit(worker, :kill)

    receive do
      {:DOWN, ^monitor, :process, _pid, _reason} -> :ok
    end

    end_call(call, {:error, error})
  end

  defp end_call(call, status) do
    if call.timer, do: Process.cancel_timer(call.timer)
    Process.demonitor(call.monitor, [:flush])
    finish(call, status)
  end

  defp finish(call, status) do
    # Headers go out here for a call with no reply, and can fail like any write.
    {call, status} =
      case ensure_headers(call) do
        {:ok, call} -> {call, status}
        {:abort, error, call} -> {call, failed(call, status, error)}
      end

    state = call.transport.finish(call.state, status, call.trailers)

    case status do
      :ok -> {:ok, state}
      {:error, error} -> {:error, error, state}
    end
  end

  # The first error is the status of the call.
  defp failed(call, :ok, error) do
    publish(call, :send_error, %{kind: :error, reason: error, stacktrace: []})
    {:error, error}
  end

  defp failed(_call, status, _error), do: status

  defp publish(call, event, metadata) do
    stream = call.stream

    :telemetry.execute(
      GRPC.Telemetry.server_rpc_prefix() ++ [event],
      %{duration: System.monotonic_time() - call.started_at},
      Map.merge(metadata, %{
        stream: stream,
        server: stream.server,
        endpoint: stream.endpoint,
        path: "/#{stream.service_name}/#{stream.method_name}"
      })
    )
  end

  defp drop_requests(requests) do
    receive do
      {^requests, _} -> drop_requests(requests)
      {^requests, _, _, _} -> drop_requests(requests)
    after
      0 -> :ok
    end
  end

  defp expired?(%{deadline: nil}), do: false
  defp expired?(%{deadline: deadline}), do: System.monotonic_time(:millisecond) >= deadline

  defp time_left(%{deadline: nil}), do: :infinity

  defp time_left(%{deadline: deadline}),
    do: max(deadline - System.monotonic_time(:millisecond), 0)

  defp deadline_error, do: RPCError.exception(:deadline_exceeded, "Deadline expired")
  defp cancelled_error, do: RPCError.exception(:cancelled, "The call was cancelled")
  defp unknown_error, do: RPCError.exception(:unknown, "Internal Server Error")

  # The adapter functions of the stream, called in the worker or in a process it
  # started.

  def send_typed_reply(stream, reply, opts) do
    call(stream.payload, {:send_message, reply, opts})
    stream
  end

  def send_headers(%{requests: _} = payload, headers),
    do: call(payload, {:send_headers, Map.new(headers)})

  def set_headers(payload, headers), do: call(payload, {:set_headers, Map.new(headers)})
  def set_resp_trailers(payload, trailers), do: call(payload, {:set_trailers, Map.new(trailers)})
  def set_compressor(payload, compressor), do: call(payload, {:set_compressor, compressor})
  def get_headers(%{metadata: metadata}), do: metadata
  def get_peer(%{peer: peer}), do: peer
  def get_cert(%{cert: cert}), do: cert

  # Monitoring the worker makes a process that outlives the call exit, not hang.
  # The caller is often the worker itself, and a monitor of oneself is not one, so
  # the reply goes to a separate alias.
  defp call(%{requests: requests, worker: worker}, request) do
    monitor = Process.monitor(worker)
    from = :erlang.alias()
    send(requests, {requests, :request, from, request})

    receive do
      {^from, response} ->
        :erlang.unalias(from)
        Process.demonitor(monitor, [:flush])

        case response do
          :ok -> :ok
          {:raise, error} -> raise error
        end

      {:DOWN, ^monitor, :process, _pid, _reason} ->
        :erlang.unalias(from)
        exit(:shutdown)
    end
  end

  defp reply(from, response), do: send(from, {from, response})
end
