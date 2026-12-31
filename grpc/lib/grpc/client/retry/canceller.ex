defmodule GRPC.Client.Retry.Canceller do
  @moduledoc false
  # Backs the function given to `:on_request` for a call that can retry. That function
  # may run in any process while the caller is blocked on an attempt, so this process
  # holds the current attempt's stream and wakes a caller that is backing off.

  @spec start() :: %{pid: pid(), ref: reference(), flag: :atomics.atomics_ref()}
  def start do
    owner = self()
    ref = make_ref()
    flag = :atomics.new(1, [])
    pid = spawn(fn -> loop(nil, owner, Process.monitor(owner), ref) end)
    %{pid: pid, ref: ref, flag: flag}
  end

  @doc "The zero-arity function for `:on_request`."
  def cancel_fun(%{pid: pid, flag: flag}) do
    fn ->
      if :atomics.compare_exchange(flag, 1, 0, 1) == :ok do
        send(pid, :cancel)
      end

      :ok
    end
  end

  @doc "Makes `stream` the attempt a cancel reaches. Cancels it if one came already."
  def track(%{pid: pid, flag: flag}, stream) do
    send(pid, {:track, stream})

    if :atomics.get(flag, 1) == 1 do
      stream.channel.adapter.cancel(stream)
    end

    :ok
  end

  def cancelled?(%{flag: flag}), do: :atomics.get(flag, 1) == 1

  @doc "Waits `timeout` milliseconds. Returns `:cancelled` as soon as a cancel comes."
  def wait(%{ref: ref} = canceller, timeout) do
    if cancelled?(canceller) do
      :cancelled
    else
      receive do
        {^ref, :cancelled} -> :cancelled
      after
        timeout -> :ok
      end
    end
  end

  def stop(%{pid: pid, ref: ref}) do
    monitor = Process.monitor(pid)
    send(pid, :stop)

    receive do
      {:DOWN, ^monitor, :process, ^pid, _} -> :ok
    end

    receive do
      {^ref, :cancelled} -> :ok
    after
      0 -> :ok
    end
  end

  defp loop(stream, owner, monitor, ref) do
    receive do
      {:track, stream} ->
        loop(stream, owner, monitor, ref)

      :cancel ->
        send(owner, {ref, :cancelled})

        if stream do
          stream.channel.adapter.cancel(stream)
        end

        loop(stream, owner, monitor, ref)

      :stop ->
        :ok

      {:DOWN, ^monitor, :process, ^owner, _} ->
        :ok
    end
  end
end
