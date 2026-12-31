defmodule GRPC.Client.Pool do
  @moduledoc false

  alias GRPC.Channel
  alias GRPC.Client.Pool.Config

  @call_timeout 7_000

  @spec start_for_address(Channel.t(), term(), non_neg_integer(), keyword()) ::
          {:ok, Channel.t(), :up | :down} | {:error, any()}
  def start_for_address(%Channel{} = vc, host, port, norm_opts) do
    # With other addresses to fail over to, one is usable only once a connection
    # opened. A lone address has no alternative, so the caller does not wait for it.
    wait? = Keyword.fetch!(norm_opts, :wait_for_pool)
    pool_opts = norm_opts[:pool]
    address_pool_ref = make_ref()

    config = %Config{
      pool_ref: address_pool_ref,
      channel: %Channel{vc | host: host, port: port},
      pool_size: Map.get(pool_opts, :size, 1),
      max_pool_overflow: Map.get(pool_opts, :max_overflow, 0),
      max_client_streams_per_connection: Map.get(pool_opts, :max_streams),
      adapter_opts: norm_opts[:adapter_opts] || [],
      health_check_enabled: Map.get(pool_opts, :health_check_enabled, false),
      watcher: self()
    }

    case DynamicSupervisor.start_child(
           GRPC.Client.Supervisor,
           {GRPC.Client.Pool.Supervisor, config}
         ) do
      {:ok, _} ->
        status =
          if wait? do
            health(address_pool_ref)
          else
            :up
          end

        case status do
          {:error, reason} ->
            stop_for_address(address_pool_ref)
            {:error, reason}

          status ->
            {:ok, %Channel{vc | host: host, port: port, pool: address_pool_ref}, status}
        end

      {:error, reason} ->
        {:error, reason}
    end
  end

  # Waits for the first dials. Each one is bounded by the adapter's connect timeout.
  @doc false
  def health(pool_ref) do
    case Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref}) do
      [{pool_pid, _}] -> GenServer.call(pool_pid, :health, :infinity)
      [] -> {:error, :no_connection}
    end
  catch
    :exit, reason -> {:error, reason}
  end

  @spec stop_for_address(reference()) :: :ok
  def stop_for_address(pool_ref) do
    case Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Supervisor, pool_ref}) do
      [{sup_pid, _}] -> Supervisor.stop(sup_pid, :normal)
      [] -> :ok
    end
  rescue
    _ -> :ok
  catch
    # Supervisor.stop/2 exits when the supervisor is already gone, or is
    # stopping with another reason, such as :shutdown when the node stops.
    :exit, _ -> :ok
  end

  @spec checkout(reference()) ::
          {GRPC.Client.Pool.Server.State.Channel.t(), Channel.t(), reference()}
          | {:error, :no_connection}
          | nil
  def checkout(pool_ref) do
    case Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref}) do
      [{pool_pid, _}] ->
        case GenServer.call(pool_pid, :take_channel, @call_timeout) do
          nil ->
            nil

          {:error, :no_connection} = error ->
            error

          {%GRPC.Client.Pool.Server.State.Channel{channel: channel} = wrapped, monitor_ref} ->
            {wrapped, channel, monitor_ref}

          %GRPC.Client.Pool.Server.State.Channel{channel: channel} = wrapped ->
            {wrapped, channel, nil}
        end

      [] ->
        {:error, :no_connection}
    end
  catch
    # A failed address can leave the rotation between the pick and checkout.
    :exit, {reason, {GenServer, :call, _}} when reason in [:noproc, :normal, :shutdown] ->
      {:error, :no_connection}
  end

  @spec checkin(reference(), GRPC.Client.Pool.Server.State.Channel.t(), reference() | nil) :: :ok
  def checkin(pool_ref, wrapped_channel, monitor_ref \\ nil) do
    case Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref}) do
      [{pool_pid, _}] ->
        if is_reference(monitor_ref) do
          GenServer.cast(pool_pid, {:return_channel, wrapped_channel, monitor_ref})
        else
          GenServer.cast(pool_pid, {:return_channel, wrapped_channel, self()})
        end

      [] ->
        :ok
    end
  end
end
