defmodule GRPC.Client.Connection do
  @moduledoc """
  Connection manager for gRPC client channels, with optional load balancing
  and name resolution support.

  A `Conn` process manages one or more underlying gRPC connections
  (`GRPC.Channel` structs) and exposes a virtual channel to be used by
  client stubs. The orchestration process runs as a `GenServer` registered
  in a node-local `Registry`, so named channels are scoped to the current
  BEAM node.

  ## Overview

  * `connect/2` – establishes a client connection (single or multi-channel).
  * `pick/2` – chooses a channel according to the active load-balancing policy.
  * `disconnect/1` – gracefully closes a connection and frees resources.

  Under the hood:

  * The target string is resolved using a [Resolver](GRPC.Client.Resolver).
  * Depending on the target and service config, a load-balancing module is chosen
    (e.g. `PickFirst`, `RoundRobin`).
  * Each call to `pick/2` dispatches to the LB module, which selects a channel
    per request. DNS re-resolution reconciles the LB's channel list in place.

  ## Supervised connections

  For long-running clients, declare the connection in your own supervision
  tree instead of calling `connect/2` at runtime. In that mode, establishment
  happens asynchronously after process start: if the backend is unreachable,
  the process stays alive and retries with exponential backoff instead of
  failing supervisor startup. Use `await_ready/2` to block until the channel
  is usable.

      children = [
        {GRPC.Client.Connection,
         name: MyApp.PaymentsConnection,
         target: "dns://payments.internal:50051",
         lb_policy: :round_robin}
      ]

      :ok = GRPC.Client.Connection.await_ready(MyApp.PaymentsConnection, 10_000)
      # use get_channel/1 for the non-raising variant
      channel = GRPC.Client.Connection.get_channel!(MyApp.PaymentsConnection)
      Payments.Stub.charge(channel, request)

  The channel handle returned by `get_channel/1` is valid as soon as the
  process is running, even while the connection is still being established;
  RPCs fail with an `UNAVAILABLE` `GRPC.RPCError` until then.

  If an established underlying connection later goes down, its channel is
  removed from the load-balancing rotation. A Gun connection that reconnects by
  itself returns to the rotation once it is back. When the connection process
  exits and no other channel is healthy or reconnecting, the process re-enters
  the establishment loop and retries with the same exponential backoff as at
  boot. RPCs fail with `UNAVAILABLE` while no channel is healthy.

  The load balancer gets the healthy channels in resolver order.

  `connect/2` keeps its historical fail-fast contract: it blocks until the
  first establishment attempt finishes and returns `{:error, reason}` (tearing
  the process down) if that attempt fails.

  ## Supervisor memory

  Connection start arguments (for example large default headers) can linger in
  the `GRPC.Client.Supervisor` process heap after children exit. That supervisor
  therefore hibernates when idle and runs fullsweep GCs more often. Tune via
  config:

      config :grpc, GRPC.Client.Application,
        hibernate_after: 15_000,
        fullsweep_after: 20

  * `:hibernate_after` – idle ms before the supervisor hibernates (default: `15_000`)
  * `:fullsweep_after` – minor GCs between fullsweeps on the supervisor (default: `20`)

  ## Target syntax

  The `target` argument to `connect/2` accepts URI-like strings that are resolved
  via the configured `Resolver` (default `GRPC.Client.Resolver`).

  Examples of supported formats:

    * `"dns://example.com:50051"`
    * `"ipv4:10.0.0.5:50051"`
    * `"unix:/tmp/my.sock"`
    * `"xds:///my-service"`
    * `"127.0.0.1:50051"` (implicit DNS / fallback to IPv4)

  See [`GRPC.Client.Resolver`](GRPC.Client.Resolver) for the full specification.

  ## Telemetry

  Connection processes emit the following events:

    * `[:grpc, :client, :connection, :connected]` – establishment succeeded,
      including re-establishment after retries or a supervisor restart.
      * Measurements: `:retry_attempt` – failed attempts before this success
      * Metadata: `:name`, `:target`, `:pid`
    * `[:grpc, :client, :connection, :connect_error]` – an establishment
      attempt failed and a retry was scheduled.
      * Measurements: `:retry_delay` – milliseconds until the next attempt
      * Metadata: `:name`, `:target`, `:pid`, `:reason`, `:retry_attempt`
    * `[:grpc, :client, :connection, :disconnected]` – the connection process
      shut down, after its resources were released.
      * Measurements: none
      * Metadata: `:name`, `:target`, `:pid`, `:reason`
    * `[:grpc, :client, :connection, :await_ready, :start]` – a caller started
      waiting in `await_ready/2`.
      * Measurements: `:system_time`
      * Metadata: `:name`, `:target`, `:pid`, `:caller`
    * `[:grpc, :client, :connection, :await_ready, :stop]` – the wait ended.
      * Measurements: `:duration` – as measured through `System.monotonic_time()`
      * Metadata: `:name`, `:target`, `:pid`, `:caller`, `:result` – `:ok`
        when the connection became ready, `:disconnected` when it shut down
        while the caller was waiting, `:abandoned` when the caller died or
        timed out and re-entered the wait

  The `:pid` metadata is the connection process, useful for correlating
  events with process logs and crash reports.

  ## Examples

  ### Basic connect and RPC

      iex> opts = [adapter: GRPC.Client.Adapters.Gun]
      iex> {:ok, ch} = GRPC.Client.Connection.connect("127.0.0.1:50051", opts)
      iex> req = %Grpc.Testing.SimpleRequest{response_size: 42}
      iex> {:ok, resp} = Grpc.Testing.TestService.Stub.unary_call(ch, req)
      iex> resp.response_size
      42

  ### Using interceptors and custom adapter

      iex> opts = [interceptors: [GRPC.Client.Interceptors.Logger],
      ...>         adapter: GRPC.Client.Adapters.Mint]
      iex> {:ok, ch} = GRPC.Client.Connection.connect("dns://my-service.local:50051", opts)
      iex> {:ok, channel} = GRPC.Client.Connection.pick(ch)
      iex> channel.host
      "127.0.0.1"

  ### Unix socket target

      iex> {:ok, ch} = GRPC.Client.Connection.connect("unix:/tmp/service.sock")
      iex> Grpc.Testing.TestService.Stub.empty_call(ch, %{})

  ### Disconnect

      iex> {:ok, ch} = GRPC.Client.Connection.connect("127.0.0.1:50051")
      iex> GRPC.Client.Connection.disconnect(ch)
      {:ok, %GRPC.Channel{...}}

  """
  use GenServer
  alias GRPC.Channel
  alias GRPC.Client.Connection.EndpointResolver
  alias GRPC.Client.Pool

  require Logger

  @insecure_scheme "http"
  @secure_scheme "https"
  @default_resolve_interval 30_000
  @default_max_resolve_interval 300_000
  @default_min_resolve_interval 5_000
  @default_connect_timeout 15_000
  @default_flap_window 10_000
  @backoff_initial 100
  @backoff_multiplier 1.6
  @backoff_max 120_000
  @backoff_jitter 0.2

  @connected_event [:grpc, :client, :connection, :connected]
  @connect_error_event [:grpc, :client, :connection, :connect_error]
  @disconnected_event [:grpc, :client, :connection, :disconnected]
  @await_ready_start_event [:grpc, :client, :connection, :await_ready, :start]
  @await_ready_stop_event [:grpc, :client, :connection, :await_ready, :stop]

  defstruct virtual_channel: nil,
            real_channels: %{},
            lb_mod: nil,
            lb_state: nil,
            resolver: nil,
            adapter: GRPC.Client.Adapters.Gun,
            resolver_target: nil,
            connect_opts: [],
            resolver_state: nil,
            established?: false,
            established_at: nil,
            last_error: nil,
            retry_attempt: 0,
            flaps: 0,
            desired_addresses: [],
            repair_attempt: 0,
            repair_scheduled?: false,
            retry_timer: nil,
            waiters: [],
            retry_settings: nil

  @doc """
  Returns a child spec for running a connection under a supervisor.

  Accepts the same options as `connect/2` plus the required `:target` and
  `:name` keys. The spec only captures the target and options, so a restarted
  process re-resolves and re-dials from scratch instead of reusing stale
  state.
  """
  def child_spec({target, opts}) do
    opts = Keyword.put_new_lazy(opts, :name, &make_ref/0)

    %{
      id: {__MODULE__, opts[:name]},
      start: {__MODULE__, :start_link, [target, opts]},
      restart: :transient,
      type: :worker,
      shutdown: 5000
    }
  end

  def child_spec(opts) when is_list(opts) do
    child_spec(pop_target!(opts))
  end

  @doc """
  Starts a connection process linked to the caller.

  Accepts the same options as `child_spec/1`. Establishment (resolution and
  dialing) happens asynchronously after the process starts; use
  `await_ready/2` to block until the channel is usable.
  """
  def start_link(opts) when is_list(opts) do
    {target, opts} = pop_target!(opts)
    start_link(target, opts)
  end

  def start_link(target, opts) do
    opts = Keyword.put_new_lazy(opts, :name, &make_ref/0)
    GenServer.start_link(__MODULE__, {target, opts}, name: via(opts[:name]))
  end

  @impl GenServer
  def init({target, opts}) do
    Process.flag(:trap_exit, true)

    state = build_initial_state(target, opts)

    :persistent_term.put(channel_key(state.virtual_channel.ref), state.virtual_channel)

    {:ok, state, {:continue, :establish}}
  end

  @doc """
  Establishes a new client connection to a gRPC server or set of servers.

  The `target` string determines how the endpoints are resolved
  (see [Resolver](GRPC.Client.Resolver)).

  Options:

    * `:adapter` – transport adapter module (default: `GRPC.Client.Adapters.Gun`)
    * `:adapter_opts` – options passed to the adapter
    * `:resolver` – resolver module (default: `GRPC.Client.Resolver`)
    * `:lb_policy` – load-balancing policy (`:pick_first`, `:round_robin`)
    * `:interceptors` – list of client interceptors
    * `:codec` – request/response codec (default: `GRPC.Codec.Proto`)
    * `:compressor` / `:accepted_compressors` – message compression
    * `:headers` – default metadata headers
    * `:connect_timeout` – how long `connect/2` waits for the first
      establishment attempt in ms (default: 15000)
    * `:flap_window` – a connection that dies within this many ms of
      establishing counts as a flap, and consecutive flaps back the redial
      off exponentially instead of redialing immediately (default: 10000)
    * `:default_service_config` – the service config that the client uses if the
      resolver supplies none. The value is a map with string keys, or a JSON string.
      See "Retries" in `GRPC.Stub`.
    * `:max_retry_attempts` – the maximum `maxAttempts` value of a retry policy
      that the client uses (default: 5). The value `1` stops all retries.
    * `:retry_buffer_size` – if a request is larger than this number of bytes, the
      client sends it but does not retry it (default: 262144).
    * `:pool` – connection pool options (map):
      * `:size` – number of persistent connections (default: `1`)
      * `:max_overflow` – max extra connections when pool is saturated; `nil` for no limit (default: `0`)
      * `:max_streams` – max concurrent streams per connection; `nil` for no client-side limit (default: `nil`)
      * `:health_check_enabled` – send periodic gRPC health-check pings (default: `false`)

      The pool can be disabled entirely by setting `config :grpc, pool_enabled: false` in your
      application config, which restores the pre-pool behaviour (single direct connection per `connect/2` call).
    * `:resolve_interval` – DNS re-resolution interval in ms (default: 30000)
    * `:max_resolve_interval` – backoff cap in ms (default: 300000)
    * `:min_resolve_interval` – rate-limit floor in ms (default: 5000)

  Returns:

    * `{:ok, channel}` – a `GRPC.Channel` usable with stubs
    * `{:error, {:already_started_with_different_target, target}}` – the name
      is already registered to a connection with a different target
    * `{:error, reason}` – if connection fails

  ## Examples

      iex> {:ok, ch} = GRPC.Client.Connection.connect("127.0.0.1:50051")
      iex> Grpc.Testing.TestService.Stub.empty_call(ch, %{})
  """
  def connect(target, opts \\ []) do
    opts = Keyword.put_new_lazy(opts, :name, &make_ref/0)

    # Validate the target and options in the caller so configuration errors
    # raise here instead of crashing the spawned process. Interceptor init is
    # skipped here so it only runs once, in the connection process.
    validated = build_initial_state(target, opts, _init_interceptors? = false)

    timeout = Keyword.get(opts, :connect_timeout, @default_connect_timeout)
    name = opts[:name]

    case DynamicSupervisor.start_child(GRPC.Client.Supervisor, child_spec({target, opts})) do
      {:ok, pid} ->
        case ready_status(name, validated.resolver_target, timeout) do
          :ok ->
            case finalize_connection(name) do
              {:ok, %Channel{}} = result ->
                result

              {:error, _reason} = error ->
                # A connection that reported ready but cannot hand out a
                # channel is unusable. Keeping it in the supervisor could leak memory.
                :ok = DynamicSupervisor.terminate_child(GRPC.Client.Supervisor, pid)
                error
            end

          {:error, reason} ->
            _ = DynamicSupervisor.terminate_child(GRPC.Client.Supervisor, pid)
            {:error, reason}
        end

      {:error, {:already_started, _pid}} ->
        case ready_status(name, validated.resolver_target, timeout) do
          :ok -> finalize_connection(name)
          {:error, reason} -> {:error, reason}
        end

      {:error, reason} ->
        {:error, reason}
    end
  end

  @doc """
  Blocks until the connection has at least one established channel.

  Returns `:ok` once established, or `{:error, :timeout}` if the connection
  is still retrying when `timeout` elapses. Unlike `connect/2`, a failed
  establishment attempt does not resolve the wait: the process keeps
  retrying with backoff and this call returns as soon as an attempt succeeds.

  Returns `{:error, :not_started}` if the connection is not running, or if it
  is disconnected or shut down while waiting.

  ## Examples

  Waiting for a supervised connection before issuing the first RPC, for
  example inside a release readiness check or a worker's `init/1`:

      case GRPC.Client.Connection.await_ready(MyApp.PaymentsConnection, 10_000) do
        :ok ->
          channel = GRPC.Client.Connection.get_channel!(MyApp.PaymentsConnection)
          Payments.Stub.charge(channel, request)

        {:error, :timeout} ->
          # Still unreachable after 10s; the process keeps retrying in the
          # background, so a later await_ready/2 or RPC may succeed.
          {:error, :payments_unavailable}
      end

  It also accepts the channel handle returned by `get_channel/1`:

      {:ok, channel} = GRPC.Client.Connection.get_channel(MyApp.PaymentsConnection)
      :ok = GRPC.Client.Connection.await_ready(channel, 10_000)
  """
  def await_ready(ref_or_channel, timeout \\ 5_000)

  def await_ready(%Channel{ref: ref}, timeout), do: await_ready(ref, timeout)

  def await_ready(ref, timeout) do
    GenServer.call(via(ref), :await_ready, timeout)
  catch
    :exit, {:timeout, _} -> {:error, :timeout}
    :exit, {:noproc, _} -> {:error, :not_started}
    :exit, {:normal, _} -> {:error, :not_started}
    :exit, {:shutdown, _} -> {:error, :not_started}
    :exit, {{:shutdown, _}, _} -> {:error, :not_started}
    :exit, {reason, _} -> {:error, reason}
  end

  @doc """
  Returns the `GRPC.Channel` handle for a running named connection.

  The handle is a lightweight identity struct: stubs resolve it to a healthy
  underlying connection on every RPC, so it stays valid across reconnects and
  endpoint changes and can be fetched once and cached. It is readable as soon
  as the process is running, even while establishment is still in progress.

  Returns `{:error, :not_started}` if no connection with that name is running.
  """
  def get_channel(name) do
    case :persistent_term.get(channel_key(name), nil) do
      %Channel{} = channel -> {:ok, channel}
      nil -> {:error, :not_started}
    end
  end

  @doc """
  Same as `get_channel/1`, but raises if the connection is not running.
  """
  def get_channel!(name) do
    case get_channel(name) do
      {:ok, channel} ->
        channel

      {:error, :not_started} ->
        raise ArgumentError,
              "no gRPC connection named #{inspect(name)} is running, " <>
                "add `{GRPC.Client.Connection, name: #{inspect(name)}, target: ...}` " <>
                "to your supervision tree"
    end
  end

  @doc """
  Disconnects a channel previously returned by `connect/2`.

  This will close all underlying real connections for the orchestrator
  and stop its process.

  Returns `{:ok, channel}` on success.

  ## Example

      iex> {:ok, ch} = GRPC.Client.Connection.connect("127.0.0.1:50051")
      iex> GRPC.Client.Connection.disconnect(ch)
      {:ok, %GRPC.Channel{}}
  """
  def disconnect(%Channel{ref: ref} = channel) do
    GenServer.call(via(ref), {:disconnect, channel})
  end

  def disconnect(name) do
    with {:ok, channel} <- get_channel(name) do
      disconnect(channel)
    end
  end

  @doc """
  Picks a channel from the orchestrator according to the active
  load-balancing policy.

  Normally, you don’t need to call `pick/2` directly – client stubs do this
  automatically – but it can be useful when debugging or testing.

  Returns:

    * `{:ok, channel}` – the chosen `GRPC.Channel`
    * `{:error, :no_connection}` – if the orchestrator is not available

  ## Example

      iex> {:ok, ch} = GRPC.Client.Connection.connect("dns://my-service.local:50051")
      iex> GRPC.Client.Connection.pick(ch)
      {:ok, %GRPC.Channel{host: "192.168.1.1", port: 50051}}
  """
  def pick_channel(%Channel{ref: ref} = _channel, _opts \\ []) do
    case :persistent_term.get(lb_key(ref), nil) do
      {lb_mod, lb_state} when not is_nil(lb_mod) ->
        case lb_mod.pick(lb_state) do
          {:ok, %Channel{} = channel, _new_state} -> {:ok, channel}
          {:error, _} -> {:error, :no_connection}
        end

      _ ->
        {:error, :no_connection}
    end
  end

  @doc false
  def retry_settings(ref) do
    case Registry.lookup(GRPC.Client.Registry, {__MODULE__, ref}) do
      [{_pid, settings}] -> settings
      [] -> nil
    end
  end

  @doc """
  Triggers an immediate DNS re-resolution, subject to rate limiting.

  Intended for use by health checks or heartbeat mechanisms that detect
  a backend has gone away and want to force a fresh DNS lookup.
  """
  def resolve_now(%Channel{ref: ref}) do
    GenServer.cast(via(ref), :resolve_now)
  end

  @impl GenServer
  def handle_continue(:establish, state), do: attempt_establish(state)

  def handle_continue(:stop, state) do
    Logger.debug("#{inspect(__MODULE__)} stopping as requested")
    {:stop, :normal, state}
  end

  @impl GenServer
  def handle_cast(:resolve_now, state), do: {:noreply, request_reresolve(state)}

  @impl GenServer
  def handle_call({:ready_status, expected_target}, _from, state) do
    cond do
      expected_target != state.resolver_target ->
        {:reply, {:error, {:already_started_with_different_target, state.resolver_target}}, state}

      state.established? ->
        {:reply, :ok, state}

      true ->
        {:reply, {:error, state.last_error || :connecting}, state}
    end
  end

  def handle_call(:await_ready, {caller_pid, _tag}, %__MODULE__{established?: true} = state) do
    emit_await_ready_start(state, caller_pid)
    emit_await_ready_stop(state, caller_pid, System.monotonic_time(), :ok)
    {:reply, :ok, state}
  end

  def handle_call(:await_ready, {caller_pid, _tag} = from, state) do
    state = %{state | waiters: add_waiter(state, caller_pid, from)}
    emit_await_ready_start(state, caller_pid)
    {:noreply, state}
  end

  def handle_call({:disconnect, %Channel{adapter: adapter} = channel}, _from, state) do
    if state.resolver_state && function_exported?(state.resolver, :shutdown, 1) do
      state.resolver.shutdown(state.resolver_state)
    end

    :persistent_term.erase(lb_key(channel.ref))
    :persistent_term.erase(channel_key(channel.ref))
    disconnect_real_channels(state.real_channels, adapter)

    reply_waiters(state, state.waiters, {:error, :not_started}, :disconnected)

    resp = {:ok, %Channel{channel | adapter_payload: %{conn_pid: nil}, pool: nil}}

    state = %{
      state
      | established?: false,
        real_channels: %{},
        resolver_state: nil,
        waiters: []
    }

    {:reply, resp, state, {:continue, :stop}}
  end

  @impl GenServer
  def handle_info(:retry_establish, %__MODULE__{established?: true} = state) do
    {:noreply, %{state | retry_timer: nil}}
  end

  def handle_info(:retry_establish, state) do
    state = %{state | retry_timer: nil}

    # A background resolver update may have reconnected channels while this
    # retry was pending; adopt them instead of dialing a duplicate set that
    # would orphan the live ones. Liveness is checked because a reconnected
    # channel may already be dead with its death signal still queued behind
    # this message.
    cond do
      Enum.any?(state.real_channels, fn {_key, entry} -> channel_alive?(entry) end) ->
        {:noreply, adopt_established(state)}

      # A transport that reconnects by itself must not get a second dial.
      any_down?(state.real_channels) ->
        {:noreply, schedule_repair(state)}

      true ->
        attempt_establish(state)
    end
  end

  def handle_info({:resolver_update, result}, state) do
    state = handle_resolve_result(result, state)
    {:noreply, state}
  end

  def handle_info(:repair_channels, state) do
    state = %{state | repair_scheduled?: false}

    if (state.established? or any_down?(state.real_channels)) and
         any_failed?(state.real_channels) do
      state =
        reconcile_channels(state.desired_addresses, state.adapter, state.connect_opts, state)

      if any_failed?(state.real_channels) do
        {:noreply, schedule_repair(%{state | repair_attempt: state.repair_attempt + 1})}
      else
        {:noreply, %{state | repair_attempt: 0}}
      end
    else
      {:noreply, %{state | repair_attempt: 0}}
    end
  end

  def handle_info({:EXIT, pid, reason}, state) do
    # Transport death is primarily detected via the monitor set in
    # connect_real_channel/6, but adapters that link their transport to this
    # process (e.g. Mint's start_link) deliver an :EXIT too — route it through
    # the same death handling. A tracked channel whose process exited — for
    # any reason, including :normal — is unusable and must leave the rotation;
    # deliberate disconnects remove the channel from state before the signal
    # is processed, so they never match.
    case down_channel_key(state.real_channels, pid) do
      nil -> handle_unrelated_exit(pid, reason, state)
      key -> handle_channel_down(key, pid, reason, state)
    end
  end

  def handle_info({:DOWN, mon, :process, pid, reason}, state) do
    case Enum.split_with(state.waiters, fn {_pid, _from, m, _started_at} -> m == mon end) do
      {[], _} ->
        case down_channel_key(state.real_channels, pid) do
          nil ->
            # Deliberately disconnected transports still deliver a monitor
            # :DOWN after their channel left the state; stay quiet for those.
            unless reason == :normal do
              Logger.warning(
                "#{inspect(__MODULE__)} received :DOWN from #{inspect(pid)} with reason: #{inspect(reason)}"
              )
            end

            {:noreply, state}

          key ->
            handle_channel_down(key, pid, reason, state)
        end

      {dropped, remaining} ->
        Enum.each(dropped, fn {caller_pid, _from, _mon, started_at} ->
          emit_await_ready_stop(state, caller_pid, started_at, :abandoned)
        end)

        {:noreply, %{state | waiters: remaining}}
    end
  end

  def handle_info({:elixir_grpc, :connection_down, pid}, state) do
    case down_channel_key(state.real_channels, pid) do
      nil ->
        {:noreply, state}

      key ->
        handle_channel_down(key, pid, :connection_down, state)
    end
  end

  def handle_info({:elixir_grpc, :transport, pid, status}, state) do
    case down_channel_key(state.real_channels, pid) do
      nil -> {:noreply, state}
      key -> {:noreply, set_channel_status(state, key, status)}
    end
  end

  def handle_info({:elixir_grpc, :pool_health, pool_ref, health}, state) do
    case pool_channel_key(state.real_channels, pool_ref) do
      nil ->
        {:noreply, state}

      # A lone address has nowhere to fail over to. It stays in the picks, and the
      # next checkout dials it again.
      key when health == :failed and length(state.desired_addresses) == 1 ->
        {:noreply, set_channel_status(state, key, :up)}

      key when health == :failed ->
        Pool.stop_for_address(pool_ref)
        handle_channel_lost(state, key, :no_connection)

      key ->
        {:noreply, set_channel_status(state, key, health)}
    end
  end

  def handle_info(msg, state) do
    Logger.warning("#{inspect(__MODULE__)} received unexpected message: #{inspect(msg)}")

    {:noreply, state}
  end

  defp handle_unrelated_exit(_pid, :normal, state), do: {:noreply, state}

  defp handle_unrelated_exit(pid, reason, %{resolver: resolver, resolver_state: rs} = state)
       when not is_nil(rs) do
    # Re-init must be gated on the resolver worker's own pid: re-initializing
    # on any linked exit would spawn a duplicate worker and orphan the live one.
    if pid == resolver_worker_pid(rs) do
      Logger.warning("Resolver worker exited: #{inspect(reason)}, re-initializing")

      state =
        if function_exported?(resolver, :init, 2) do
          case resolver.init(state.resolver_target,
                 connection_pid: self(),
                 connect_opts: state.connect_opts
               ) do
            {:ok, new_rs} -> %{state | resolver_state: new_rs}
            {:error, _} -> %{state | resolver_state: nil}
          end
        else
          %{state | resolver_state: nil}
        end

      {:noreply, state}
    else
      Logger.warning(
        "#{inspect(__MODULE__)} received :EXIT from #{inspect(pid)} reason: #{inspect(reason)}"
      )

      {:noreply, state}
    end
  end

  defp handle_unrelated_exit(pid, reason, state) do
    Logger.warning(
      "#{inspect(__MODULE__)} received :EXIT from #{inspect(pid)} reason: #{inspect(reason)}"
    )

    {:noreply, state}
  end

  defp handle_channel_down(key, pid, reason, state) do
    # Adapters that link their transport (Mint) deliver both an :EXIT and a
    # monitor :DOWN for the same death; both are enqueued at exit time, so
    # drop the sibling now — once the channel is marked {:failed, _} the
    # second signal would be logged as an unrelated message.
    flush_sibling_death_signal(pid)
    handle_channel_lost(state, key, reason)
  end

  defp handle_channel_lost(state, key, reason) do
    Logger.warning(
      "gRPC connection #{key} for #{state.resolver_target} went down: #{inspect(reason)}"
    )

    real_channels = Map.put(state.real_channels, key, {:failed, reason})
    state = rebalance_after_reconcile(real_channels, state)

    if connected_channels(real_channels, state.desired_addresses) == [] and
         not any_down?(real_channels) do
      # Last healthy channel gone: flip back to establishing and schedule the
      # boot retry loop instead of dialing here, so this handler stays
      # non-blocking. A stable connection redials immediately; a flapping one
      # backs off.
      # A connection that dies within this window of establishing counts as a
      # flap, and each consecutive flap backs the redial off further.
      flap_window = Keyword.get(state.connect_opts, :flap_window, @default_flap_window)
      flaps = if uptime_ms(state) < flap_window, do: state.flaps + 1, else: 0
      delay = if flaps == 0, do: 0, else: backoff_delay(flaps)
      state = schedule_retry(state, delay)

      # Seed the dial-failure ladder from the flap count so an establish
      # failure after a flap continues the backoff instead of restarting it
      # from the shortest delay (adopt_established reset retry_attempt to 0).
      {:noreply,
       %{state | established?: false, last_error: reason, flaps: flaps, retry_attempt: flaps}}
    else
      # Other channels keep serving or reconnect by themselves; ask the resolver for
      # an early re-resolution and start the repair loop so the dead endpoint is
      # redialed even without a background resolver.
      {:noreply, state |> note_outage(reason) |> request_reresolve() |> schedule_repair()}
    end
  end

  # A down transport stays in the state and keeps retrying, out of the rotation.
  defp set_channel_status(state, key, health) do
    status = entry_status(health)

    case Map.fetch!(state.real_channels, key) do
      {^status, _ch} ->
        state

      {_previous, ch} ->
        Logger.warning("gRPC connection #{key} for #{state.resolver_target} is #{health}")
        real_channels = Map.put(state.real_channels, key, {status, ch})
        state = rebalance_after_reconcile(real_channels, state)

        if status == :down do
          state |> note_outage(:connection_down) |> request_reresolve() |> schedule_repair()
        else
          state
        end
    end
  end

  defp note_outage(state, reason) do
    if connected_channels(state.real_channels, state.desired_addresses) == [] do
      %{state | established?: false, last_error: reason}
    else
      state
    end
  end

  defp pool_channel_key(real_channels, pool_ref) do
    Enum.find_value(real_channels, fn
      {key, {status, %{pool: ^pool_ref}}} when status in [:connected, :down] -> key
      _ -> nil
    end)
  end

  defp flush_sibling_death_signal(pid) do
    receive do
      {:DOWN, _mon, :process, ^pid, _} -> :ok
    after
      0 ->
        receive do
          {:EXIT, ^pid, _} -> :ok
        after
          0 -> :ok
        end
    end
  end

  defp down_channel_key(real_channels, pid) do
    Enum.find_value(real_channels, fn
      {key, {status, %{adapter_payload: %{conn_pid: ^pid}}}}
      when status in [:connected, :down] ->
        key

      _ ->
        nil
    end)
  end

  defp uptime_ms(%__MODULE__{established_at: nil}), do: 0

  defp uptime_ms(%__MODULE__{established_at: at}),
    do: System.monotonic_time(:millisecond) - at

  defp request_reresolve(%__MODULE__{resolver: resolver, resolver_state: rs} = state)
       when not is_nil(rs) do
    if function_exported?(resolver, :update, 2) do
      case resolver.update(rs, :resolve_now) do
        {:ok, new_rs} ->
          %{state | resolver_state: new_rs}

        other ->
          Logger.warning(
            "Resolver update failed for #{state.resolver_target}, " <>
              "keeping previous resolver state: #{inspect(other)}"
          )

          state
      end
    else
      state
    end
  end

  defp request_reresolve(state), do: state

  defp schedule_repair(%__MODULE__{repair_scheduled?: true} = state), do: state

  # A background resolver already redials failed endpoints on its resolve
  # ticks; the repair loop exists for connections without one.
  defp schedule_repair(%__MODULE__{resolver_state: rs} = state) when not is_nil(rs), do: state

  defp schedule_repair(state) do
    Process.send_after(self(), :repair_channels, backoff_delay(state.repair_attempt))
    %{state | repair_scheduled?: true}
  end

  # Cancel-and-reschedule instead of first-timer-wins: a pending retry may
  # carry a stale delay (e.g. a long boot backoff scheduled before a resolver
  # update recovered the connection), and a later death that computes a short
  # flap delay must not wait it out.
  defp schedule_retry(state, delay) do
    state = cancel_retry_timer(state)
    %{state | retry_timer: Process.send_after(self(), :retry_establish, delay)}
  end

  defp cancel_retry_timer(%__MODULE__{retry_timer: nil} = state), do: state

  defp cancel_retry_timer(%__MODULE__{retry_timer: ref} = state) do
    unless Process.cancel_timer(ref) do
      receive do
        :retry_establish -> :ok
      after
        0 -> :ok
      end
    end

    %{state | retry_timer: nil}
  end

  defp any_failed?(real_channels) do
    Enum.any?(real_channels, &match?({_key, {:failed, _}}, &1))
  end

  defp adopt_established(state) do
    :telemetry.execute(
      @connected_event,
      %{retry_attempt: state.retry_attempt},
      lifecycle_metadata(state)
    )

    reply_waiters(state, state.waiters, :ok, :ok)

    # A retry scheduled before this recovery is now stale; cancel it so a
    # later death schedules its own delay instead of deduping against it.
    state = cancel_retry_timer(state)

    state = %{
      state
      | established?: true,
        established_at: System.monotonic_time(:millisecond),
        waiters: [],
        retry_attempt: 0,
        last_error: nil
    }

    # A partially successful establish (some addresses failed to dial) still
    # needs the repair loop; without a background resolver nothing else would
    # ever redial the failed endpoints.
    if any_failed?(state.real_channels) do
      schedule_repair(state)
    else
      state
    end
  end

  @impl GenServer
  def terminate(reason, %__MODULE__{virtual_channel: %{ref: ref}} = state) do
    if state.resolver_state && function_exported?(state.resolver, :shutdown, 1) do
      state.resolver.shutdown(state.resolver_state)
    end

    disconnect_real_channels(state.real_channels, state.adapter)
    :persistent_term.erase(lb_key(ref))

    # On a crash the supervisor restarts the process and init/1 re-registers
    # the handle; erasing it here would make get_channel!/1 raise during the
    # restart window.
    if normal_shutdown?(reason) do
      :persistent_term.erase(channel_key(ref))
    end

    :telemetry.execute(
      @disconnected_event,
      %{},
      state |> lifecycle_metadata() |> Map.put(:reason, reason)
    )

    :ok
  rescue
    _ -> :ok
  end

  def terminate(_reason, _state), do: :ok

  defp pop_target!(opts) do
    {target, opts} = Keyword.pop(opts, :target)

    unless is_binary(target) do
      raise ArgumentError,
            "the :target option is required and must be a string, got: #{inspect(target)}"
    end

    unless Keyword.has_key?(opts, :name) do
      raise ArgumentError,
            "the :name option is required for supervised connections, " <>
              "e.g. `{GRPC.Client.Connection, name: MyApp.Connection, target: #{inspect(target)}}`"
    end

    {target, opts}
  end

  defp ready_status(ref, expected_target, timeout) do
    GenServer.call(via(ref), {:ready_status, expected_target}, timeout)
  catch
    :exit, {:timeout, _} -> {:error, :timeout}
    :exit, {:noproc, _} -> {:error, :not_started}
    :exit, {:normal, _} -> {:error, :not_started}
    :exit, {:shutdown, _} -> {:error, :not_started}
    :exit, {{:shutdown, _}, _} -> {:error, :not_started}
    :exit, {reason, _} -> {:error, reason}
  end

  defp attempt_establish(state) do
    case establish(state) do
      {:ok, established_state} ->
        {:noreply, adopt_established(established_state)}

      {:error, reason} ->
        delay = backoff_delay(state.retry_attempt)

        :telemetry.execute(
          @connect_error_event,
          %{retry_delay: delay},
          state
          |> lifecycle_metadata()
          |> Map.merge(%{reason: reason, retry_attempt: state.retry_attempt})
        )

        Logger.warning(
          "Failed to establish gRPC connection to #{state.resolver_target}: " <>
            "#{inspect(reason)}, retrying in #{delay}ms"
        )

        state = schedule_retry(state, delay)
        {:noreply, %{state | last_error: reason, retry_attempt: state.retry_attempt + 1}}
    end
  end

  defp establish(%__MODULE__{} = state) do
    norm_opts = state.connect_opts
    adapter = state.adapter

    {addresses, lb_mod, state} =
      case state.resolver.resolve(state.resolver_target) do
        {:ok, %{addresses: addresses, service_config: config}} ->
          {addresses, choose_lb_mod(config, norm_opts[:lb_policy]),
           update_retry_settings(state, config)}

        {:error, _reason} ->
          case state do
            %__MODULE__{desired_addresses: [_ | _] = addresses, lb_mod: lb_mod}
            when not is_nil(lb_mod) ->
              # A transient resolve failure during re-establishment must not
              # downgrade the policy: redial the last known address set under
              # the existing LB instead of collapsing to a single endpoint.
              {addresses, lb_mod, state}

            _ ->
              # Fall back to treating the target as a single direct endpoint.
              # Any LB policy would only have one address to choose from, so
              # PickFirst is the only meaningful choice.
              {host, port} = EndpointResolver.split_host_port(state.resolver_target)
              {[%{address: host, port: port}], GRPC.Client.LoadBalancing.PickFirst, state}
          end
      end

    real_channels = build_real_channels(addresses, state.virtual_channel, norm_opts, adapter)

    state_with_order = %{state | desired_addresses: addresses}

    case init_or_update_lb(lb_mod, real_channels, adapter, state_with_order) do
      {:ok, lb_state} ->
        resolver_state = maybe_init_resolver(state)
        publish_retry_settings(state)
        :persistent_term.put(lb_key(state.virtual_channel.ref), {lb_mod, lb_state})

        {:ok,
         %__MODULE__{
           state
           | real_channels: real_channels,
             desired_addresses: addresses,
             lb_mod: lb_mod,
             lb_state: lb_state,
             resolver_state: resolver_state
         }}

      {:error, reason} ->
        {:error, reason}
    end
  end

  # Re-establishment after a connection loss reuses the existing LB state
  # (its ETS table is what pickers read through :persistent_term), both so
  # in-flight pickers see the swap immediately and so repeated reconnects
  # don't leak one table per cycle.
  defp init_or_update_lb(
         lb_mod,
         real_channels,
         adapter,
         %__MODULE__{lb_mod: lb_mod, lb_state: lb_state} = state
       )
       when not is_nil(lb_state) do
    run_lb(real_channels, state.desired_addresses, adapter, &lb_mod.update(lb_state, &1))
  end

  defp init_or_update_lb(lb_mod, real_channels, adapter, state) do
    case run_lb(real_channels, state.desired_addresses, adapter, &lb_mod.init(channels: &1)) do
      {:ok, lb_state} ->
        # A policy flip discards the previous LB; drop its ETS-backed state so
        # repeated re-establishments can't leak one table per flip. Terminate
        # only after the new LB is up: on failure state.lb_state must stay
        # usable for later update calls.
        maybe_terminate_lb(state.lb_mod, state.lb_state)
        {:ok, lb_state}

      {:error, reason} ->
        {:error, reason}
    end
  end

  defp maybe_terminate_lb(lb_mod, lb_state)
       when is_nil(lb_mod)
       when is_nil(lb_state),
       do: :ok

  defp maybe_terminate_lb(lb_mod, lb_state) do
    if function_exported?(lb_mod, :terminate, 1), do: lb_mod.terminate(lb_state)
    :ok
  end

  defp run_lb(real_channels, addresses, adapter, lb_call) do
    case connected_channels(real_channels, addresses) do
      [] ->
        disconnect_real_channels(real_channels, adapter)
        {:error, first_failure(real_channels) || :no_addresses}

      connected ->
        case lb_call.(connected) do
          {:ok, lb_state} ->
            {:ok, lb_state}

          {:error, reason} ->
            disconnect_real_channels(real_channels, adapter)
            {:error, reason}
        end
    end
  end

  defp first_failure(real_channels) do
    Enum.find_value(real_channels, fn
      {_key, {:failed, reason}} -> reason
      _ -> nil
    end)
  end

  defp maybe_init_resolver(%__MODULE__{resolver_state: rs}) when not is_nil(rs), do: rs

  defp maybe_init_resolver(%__MODULE__{} = state) do
    if Code.ensure_loaded?(state.resolver) and function_exported?(state.resolver, :init, 2) do
      case state.resolver.init(state.resolver_target,
             connection_pid: self(),
             connect_opts: state.connect_opts
           ) do
        {:ok, resolver_state} ->
          resolver_state

        {:error, reason} ->
          Logger.warning(
            "Failed to initialize resolver for #{state.resolver_target}: " <>
              "#{inspect(reason)}, background re-resolution disabled"
          )

          nil
      end
    else
      nil
    end
  end

  # A caller whose await_ready call already timed out leaves a stale entry
  # behind; replacing entries per caller pid and monitoring the caller keeps
  # the waiter list bounded during long outages.
  defp add_waiter(%__MODULE__{waiters: waiters} = state, caller_pid, from) do
    {stale, rest} =
      Enum.split_with(waiters, fn {pid, _from, _mon, _started_at} -> pid == caller_pid end)

    Enum.each(stale, fn {pid, _from, mon, started_at} ->
      Process.demonitor(mon, [:flush])
      emit_await_ready_stop(state, pid, started_at, :abandoned)
    end)

    [{caller_pid, from, Process.monitor(caller_pid), System.monotonic_time()} | rest]
  end

  defp reply_waiters(state, waiters, reply, result) do
    Enum.each(waiters, fn {pid, from, mon, started_at} ->
      Process.demonitor(mon, [:flush])
      emit_await_ready_stop(state, pid, started_at, result)
      GenServer.reply(from, reply)
    end)
  end

  defp emit_await_ready_start(state, caller) do
    :telemetry.execute(
      @await_ready_start_event,
      %{system_time: System.system_time()},
      state |> lifecycle_metadata() |> Map.put(:caller, caller)
    )
  end

  defp emit_await_ready_stop(state, caller, started_at, result) do
    :telemetry.execute(
      @await_ready_stop_event,
      %{duration: System.monotonic_time() - started_at},
      state |> lifecycle_metadata() |> Map.merge(%{caller: caller, result: result})
    )
  end

  defp lifecycle_metadata(%__MODULE__{} = state) do
    %{name: state.virtual_channel.ref, target: state.resolver_target, pid: self()}
  end

  defp backoff_delay(attempt) do
    base = min(@backoff_initial * :math.pow(@backoff_multiplier, attempt), @backoff_max)
    jitter = (:rand.uniform() * 2 - 1) * @backoff_jitter * base
    trunc(base + jitter)
  end

  defp finalize_connection(ref) do
    case pick_channel(%Channel{ref: ref}) do
      {:ok, %Channel{} = channel} -> {:ok, channel}
      _ -> {:error, :no_connection}
    end
  end

  defp disconnect_real_channels(real_channels, adapter) when is_map(real_channels) do
    Enum.each(real_channels, fn
      {_key, {status, ch}} when status in [:connected, :down] -> do_disconnect(adapter, ch)
      _ -> :ok
    end)
  end

  defp disconnect_real_channels(_real_channels, _adapter), do: :ok

  defp update_retry_settings(%__MODULE__{} = state, config) do
    %{state | retry_settings: GRPC.Client.Retry.update_settings(state.retry_settings, config)}
  end

  # The connection owns this registration for its lifetime. Keep the fallback
  # config in the server and expose only the active settings to RPC callers.
  defp publish_retry_settings(%{virtual_channel: channel, retry_settings: settings}) do
    snapshot =
      unless map_size(settings.config.methods) == 0 and is_nil(settings.throttle) do
        Map.delete(settings, :default)
      end

    Registry.update_value(GRPC.Client.Registry, {__MODULE__, channel.ref}, fn _ -> snapshot end)
  end

  defp handle_resolve_result({:ok, %{addresses: []}}, state), do: state

  defp handle_resolve_result({:ok, %{addresses: new_addresses} = result}, state) do
    state =
      case result do
        %{service_config: config} ->
          updated = update_retry_settings(state, config)
          if updated.retry_settings != state.retry_settings, do: publish_retry_settings(updated)
          updated

        _ ->
          state
      end

    state = %{state | desired_addresses: new_addresses}
    reconcile_channels(new_addresses, state.adapter, state.connect_opts, state)
  end

  defp handle_resolve_result({:error, _reason}, state), do: state

  defp reconcile_channels(new_addresses, adapter, opts, state) do
    new_keys = MapSet.new(new_addresses, &build_address_key(&1.address, &1.port))
    old_keys = MapSet.new(Map.keys(state.real_channels))

    added = MapSet.difference(new_keys, old_keys)
    removed = MapSet.difference(old_keys, new_keys)

    real_channels = disconnect_removed_channels(removed, adapter, state.real_channels)

    real_channels =
      connect_new_channels(new_addresses, added, adapter, opts, state, real_channels)

    rebalance_after_reconcile(real_channels, state)
  end

  defp disconnect_removed_channels(removed, adapter, real_channels) do
    Enum.reduce(MapSet.to_list(removed), real_channels, fn key, channels ->
      case Map.get(channels, key) do
        {status, ch} when status in [:connected, :down] -> do_disconnect(adapter, ch)
        _ -> :ok
      end

      Map.delete(channels, key)
    end)
  end

  defp connect_new_channels(new_addresses, added, adapter, opts, state, real_channels) do
    wait_for_pool? = length(new_addresses) > 1
    opts = Keyword.put(opts, :wait_for_pool, wait_for_pool?)
    expanding? = wait_for_pool? and map_size(state.real_channels) == 1

    Enum.reduce(new_addresses, real_channels, fn %{address: host, port: port} = address,
                                                 channels ->
      key = build_address_key(host, port)
      existing = Map.get(channels, key)

      should_connect =
        MapSet.member?(added, key) or
          match?({:failed, _}, existing) or
          not transport_alive?(existing) or
          (expanding? and empty_pool?(existing))

      if should_connect do
        case existing do
          {status, ch} when status in [:connected, :down] -> do_disconnect(adapter, ch)
          _ -> :ok
        end

        Map.put(channels, key, dial(state.virtual_channel, address, opts, adapter))
      else
        channels
      end
    end)
  end

  # A single address can keep an empty pool and dial on checkout. Once there
  # are alternatives, check it before the first pick from the expanded list.
  defp empty_pool?({:connected, %Channel{pool: ref}}) when is_reference(ref) do
    case Pool.health(ref) do
      {:error, _} -> true
      _ -> false
    end
  end

  defp empty_pool?(_entry), do: false

  defp rebalance_after_reconcile(real_channels, state) do
    connected = connected_channels(real_channels, state.desired_addresses)

    new_lb_state =
      if state.lb_mod do
        case reconcile_lb(state.lb_mod, state.lb_state, connected) do
          {:ok, s} -> s
          {:error, _} -> state.lb_state
        end
      else
        state.lb_state
      end

    if connected == [] do
      Logger.warning("No healthy channels available for #{state.resolver_target}")
    end

    # Built-in balancers mutate their ETS table in place, but the behaviour
    # contract allows update/2 to return a fresh state; republish so pickers
    # never read a stale one.
    if state.lb_mod && new_lb_state != state.lb_state do
      :persistent_term.put(lb_key(state.virtual_channel.ref), {state.lb_mod, new_lb_state})
    end

    state = %{state | real_channels: real_channels, lb_state: new_lb_state}

    # A resolver update can reconnect channels while a delayed retry is still
    # pending; adopt immediately so await_ready and connect/2 track actual
    # recovery instead of the retry backoff. Liveness is checked (as in the
    # retry handler) because a just-connected transport may already be dead
    # with its death signal still queued.
    if not state.established? and
         Enum.any?(connected, &channel_alive?({:connected, &1})) do
      adopt_established(state)
    else
      state
    end
  end

  defp reconcile_lb(lb_mod, lb_state, new_channels) do
    lb_mod.update(lb_state, new_channels)
  end

  # In resolver order, which is what PickFirst's "first" means.
  defp connected_channels(real_channels, addresses) do
    addresses
    |> Enum.map(&build_address_key(&1.address, &1.port))
    |> Enum.uniq()
    |> Enum.flat_map(fn key ->
      case real_channels do
        %{^key => {:connected, ch}} -> [ch]
        _ -> []
      end
    end)
  end

  defp any_down?(real_channels) do
    Enum.any?(real_channels, fn
      {_key, {:down, _} = entry} -> transport_alive?(entry)
      _ -> false
    end)
  end

  defp channel_alive?({:connected, _} = entry), do: transport_alive?(entry)
  defp channel_alive?(_), do: false

  defp transport_alive?({status, %{adapter_payload: %{conn_pid: pid}}})
       when status in [:connected, :down] and is_pid(pid) do
    node(pid) == node() and Process.alive?(pid)
  end

  defp transport_alive?({status, _}), do: status in [:connected, :down]
  defp transport_alive?(_), do: false

  defp via(ref) do
    {:via, Registry, {GRPC.Client.Registry, {__MODULE__, ref}}}
  end

  defp lb_key(ref), do: {__MODULE__, :lb, ref}
  defp channel_key(ref), do: {__MODULE__, :channel, ref}

  defp normal_shutdown?(:normal), do: true
  defp normal_shutdown?(:shutdown), do: true
  defp normal_shutdown?({:shutdown, _}), do: true
  defp normal_shutdown?(_), do: false

  defp resolver_worker_pid({_mod, %{worker_pid: pid}}) when is_pid(pid), do: pid
  defp resolver_worker_pid(%{worker_pid: pid}) when is_pid(pid), do: pid
  defp resolver_worker_pid(_), do: nil

  defp do_disconnect(_adapter, %Channel{pool: pool_ref}) when is_reference(pool_ref) do
    Pool.stop_for_address(pool_ref)
  end

  defp do_disconnect(adapter, channel) do
    adapter.disconnect(channel)
  rescue
    _ ->
      :ok
  catch
    _type, _value ->
      :ok
  end

  defp build_initial_state(target, opts, init_interceptors? \\ true) do
    opts =
      Keyword.validate!(opts,
        cred: nil,
        name: make_ref(),
        adapter: GRPC.Client.Adapters.Gun,
        adapter_opts: [],
        interceptors: [],
        codec: GRPC.Codec.Proto,
        compressor: nil,
        accepted_compressors: [],
        headers: [],
        lb_policy: nil,
        connect_timeout: @default_connect_timeout,
        flap_window: @default_flap_window,
        resolver: GRPC.Client.Resolver,
        resolve_interval: @default_resolve_interval,
        max_resolve_interval: @default_max_resolve_interval,
        min_resolve_interval: @default_min_resolve_interval,
        pool: %{size: 1, max_overflow: 0, max_streams: nil, health_check_enabled: false},
        default_service_config: nil,
        max_retry_attempts: 5,
        retry_buffer_size: 256 * 1024
      )

    retry_settings =
      GRPC.Client.Retry.new_settings(
        opts[:default_service_config],
        opts[:max_retry_attempts],
        opts[:retry_buffer_size]
      )

    resolver = Keyword.get(opts, :resolver, GRPC.Client.Resolver)
    adapter = Keyword.get(opts, :adapter, GRPC.Client.Adapters.Gun)

    validate_adapter_opts!(adapter, opts[:adapter_opts])

    {norm_target, norm_opts, scheme} = normalize_target_and_opts(target, opts)
    cred = resolve_credential(norm_opts[:cred], scheme)

    interceptors =
      if init_interceptors?, do: init_interceptors(norm_opts[:interceptors]), else: []

    accepted_compressors =
      build_compressor_list(norm_opts[:compressor], norm_opts[:accepted_compressors])

    virtual_channel = %Channel{
      scheme: scheme,
      cred: cred,
      ref: opts[:name],
      adapter: adapter,
      interceptors: interceptors,
      codec: norm_opts[:codec],
      compressor: norm_opts[:compressor],
      accepted_compressors: accepted_compressors,
      headers: norm_opts[:headers]
    }

    %__MODULE__{
      virtual_channel: virtual_channel,
      resolver: resolver,
      adapter: adapter,
      resolver_target: norm_target,
      connect_opts: norm_opts,
      retry_settings: retry_settings
    }
  end

  defp resolve_credential(nil, @secure_scheme), do: default_ssl_option()
  defp resolve_credential(%GRPC.Credential{} = cred, _scheme), do: cred
  defp resolve_credential(nil, _scheme), do: nil
  defp resolve_credential(other, _scheme), do: other

  defp validate_adapter_opts!(adapter, opts) when is_list(opts) do
    if Code.ensure_loaded?(adapter) and function_exported?(adapter, :validate_opts, 1) do
      case adapter.validate_opts(opts) do
        :ok -> :ok
        {:error, message} -> raise ArgumentError, message
      end
    end

    :ok
  end

  defp validate_adapter_opts!(_adapter, _),
    do: raise(ArgumentError, ":adapter_opts must be a keyword list if present")

  defp build_compressor_list(compressor, accepted) when is_list(accepted) do
    [compressor | accepted]
    |> Enum.reject(&is_nil/1)
    |> Enum.uniq()
  end

  defp choose_lb_mod(config, lb_policy_opt) do
    lb_policy =
      cond do
        is_map(config) and Map.has_key?(config, :load_balancing_policy) ->
          config.load_balancing_policy

        lb_policy_opt ->
          lb_policy_opt

        true ->
          nil
      end

    choose_lb(lb_policy)
  end

  defp build_real_channels(addresses, %Channel{} = virtual_channel, norm_opts, adapter) do
    norm_opts = Keyword.put(norm_opts, :wait_for_pool, length(addresses) > 1)

    Map.new(addresses, fn %{port: port, address: host} = address ->
      {build_address_key(host, port), dial(virtual_channel, address, norm_opts, adapter)}
    end)
  end

  defp dial(virtual_channel, %{address: host, port: port} = address, opts, adapter) do
    connect_real_channel(virtual_channel, host, port, opts, adapter, address[:hostname])
  end

  defp build_address_key(host, port) do
    case host do
      {:local, _} ->
        "#{inspect(host)}:#{port}"

      _ ->
        "#{host}:#{port}"
    end
  end

  defp normalize_target_and_opts(target, opts) do
    uri = URI.parse(target)

    cond do
      uri.scheme == @secure_scheme and uri.host ->
        opts = Keyword.put_new_lazy(opts, :cred, &default_ssl_option/0)
        {EndpointResolver.build_target(uri.host, uri.port), opts, @secure_scheme}

      uri.scheme == @insecure_scheme and uri.host ->
        if opts[:cred],
          do: raise(ArgumentError, "invalid option for insecure (http) address: :cred")

        {EndpointResolver.build_target(uri.host, uri.port), opts, @insecure_scheme}

      # Compatibility mode: host:port or unix:path
      uri.scheme in [nil, ""] ->
        scheme = if opts[:cred], do: @secure_scheme, else: @insecure_scheme

        # Handles "host:port", "[ipv6]:port", bare IPv6 and unix socket paths.
        case EndpointResolver.normalize(target, nil) do
          {norm_target, "unix", _cred} -> {norm_target, opts, "unix"}
          {norm_target, _scheme, _cred} -> {norm_target, opts, scheme}
        end

      # URI.parse reads "hostname:port" as scheme "hostname" with no host.
      is_nil(uri.host) and uri.scheme not in ["ipv4", "ipv6", "dns", "unix", "xds"] ->
        scheme = if opts[:cred], do: @secure_scheme, else: @insecure_scheme
        {norm_target, _scheme, _cred} = EndpointResolver.normalize(target, nil)
        {norm_target, opts, scheme}

      # Anything else (dns://, unix://, etc.) handled by resolver
      true ->
        {target, opts, if(opts[:cred], do: @secure_scheme, else: @insecure_scheme)}
    end
  end

  defp choose_lb(:round_robin), do: GRPC.Client.LoadBalancing.RoundRobin
  defp choose_lb(_), do: GRPC.Client.LoadBalancing.PickFirst

  defp connect_real_channel(%Channel{scheme: "unix"} = vc, path, port, opts, adapter, hostname) do
    connect_channel(%Channel{vc | host: path, port: port, hostname: hostname}, opts, adapter)
  end

  defp connect_real_channel(%Channel{} = vc, host, port, opts, adapter, hostname) do
    hostname = hostname || bracketed_ipv6(host)
    connect_channel(%Channel{vc | host: host, port: port, hostname: hostname}, opts, adapter)
  end

  # Mint builds the `:authority` header as "host:port" from the name it is given.
  # An unbracketed IPv6 literal makes that header invalid and the server resets
  # the stream, so hand Mint the bracketed form.
  defp bracketed_ipv6(host) when is_binary(host) do
    if ipv6_literal?(host), do: "[#{host}]"
  end

  defp bracketed_ipv6(_host), do: nil

  # Returns the entry for `real_channels`.
  defp connect_channel(%Channel{host: host, port: port} = channel, opts, adapter) do
    opts = put_inet6_opt(channel, opts)

    if pool_enabled?() do
      case Pool.start_for_address(channel, host, port, opts) do
        {:ok, pooled, status} -> {entry_status(status), pooled}
        {:error, reason} -> {:failed, reason}
      end
    else
      case adapter.connect(channel, opts[:adapter_opts]) do
        {:ok, %Channel{adapter_payload: %{conn_pid: pid}} = connected} when is_pid(pid) ->
          Process.monitor(pid)
          {:connected, connected}

        {:ok, connected} ->
          {:connected, connected}

        {:error, reason} ->
          {:failed, reason}
      end
    end
  end

  defp entry_status(:up), do: :connected
  defp entry_status(:down), do: :down

  # Mint opens IPv4 sockets unless `inet6: true` is in its transport options
  # (it then tries IPv6 first and falls back to IPv4). Add it for IPv6 literals
  # so users don't have to. The user's own `:inet6` setting wins. Gun picks the
  # address family from the literal itself, and rejects an extra `inet6: true`.
  defp put_inet6_opt(
         %Channel{adapter: GRPC.Client.Adapters.Mint, scheme: scheme, host: host},
         opts
       )
       when scheme != "unix" and is_binary(host) do
    adapter_opts = Keyword.get(opts, :adapter_opts) || []
    transport_opts = Keyword.get(adapter_opts, :transport_opts) || []

    if ipv6_literal?(host) and not Keyword.has_key?(transport_opts, :inet6) do
      transport_opts = Keyword.put(transport_opts, :inet6, true)
      Keyword.put(opts, :adapter_opts, Keyword.put(adapter_opts, :transport_opts, transport_opts))
    else
      opts
    end
  end

  defp put_inet6_opt(_channel, opts), do: opts

  defp ipv6_literal?(host) do
    match?({:ok, {_, _, _, _, _, _, _, _}}, :inet.parse_address(String.to_charlist(host)))
  end

  defp pool_enabled?, do: Application.get_env(:grpc, :pool_enabled, false)

  defp init_interceptors(interceptors) do
    Enum.map(interceptors, fn
      {interceptor, opts} -> {interceptor, interceptor.init(opts)}
      interceptor -> {interceptor, interceptor.init([])}
    end)
  end

  if {:module, CAStore} == Code.ensure_loaded(CAStore) do
    defp default_ssl_option do
      %GRPC.Credential{
        ssl: [
          verify: :verify_peer,
          depth: 99,
          cacertfile: CAStore.file_path()
        ]
      }
    end
  else
    defp default_ssl_option do
      raise """
      no GRPC credentials provided. Please either:

      - Pass the `:cred` option to `GRPC.Stub.connect/2,3`
      - Add `:castore` to your list of dependencies in `mix.exs`
      """
    end
  end
end
