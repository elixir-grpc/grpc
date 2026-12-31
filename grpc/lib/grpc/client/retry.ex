defmodule GRPC.Client.Retry do
  @moduledoc false
  @behaviour :gen_statem

  alias GRPC.Client.Retry.Attempt
  alias GRPC.Client.Retry.Config
  alias GRPC.Client.Retry.Config.Policy
  alias GRPC.Client.Retry.Throttle
  alias GRPC.Client.ServiceConfig

  require Logger

  @jitter 0.2
  @pushback "grpc-retry-pushback-ms"

  @type settings :: %{
          default: Config.t(),
          config: Config.t(),
          throttle: Throttle.t() | nil,
          max_attempts: pos_integer(),
          buffer_size: non_neg_integer()
        }

  @doc """
  Makes the retry settings of a connection from its options. Raises an error if
  an option is incorrect.
  """
  def new_settings(default_service_config, max_attempts, buffer_size) do
    if not (is_integer(max_attempts) and max_attempts >= 1) do
      raise ArgumentError, ":max_retry_attempts must be a positive integer"
    end

    if not (is_integer(buffer_size) and buffer_size >= 0) do
      raise ArgumentError, ":retry_buffer_size must be a non-negative integer"
    end

    default = parse_default(default_service_config)

    %{
      default: default,
      config: default,
      throttle: Throttle.new(default.throttling),
      max_attempts: max_attempts,
      buffer_size: buffer_size
    }
  end

  @doc """
  Applies the result from the resolver. A service config from the resolver
  replaces the default config. If that config is incorrect, the client continues
  to use the config that it used before.
  """
  def update_settings(settings, resolved) do
    case resolved_config(resolved, settings.default) do
      {:ok, config} ->
        throttle =
          if config.throttling == settings.config.throttling do
            settings.throttle
          else
            Throttle.new(config.throttling)
          end

        %{settings | config: config, throttle: throttle}

      {:error, reason} ->
        Logger.warning("Ignoring invalid service config: #{inspect(reason)}")
        settings
    end
  end

  # `ServiceConfig.parse/1` wraps the struct only when there is no JSON. A bare
  # struct came from JSON, so even an empty object replaces the default.
  defp resolved_config(nil, default), do: {:ok, default}

  defp resolved_config({:ok, %ServiceConfig{raw: raw}}, default) when map_size(raw) == 0,
    do: {:ok, default}

  defp resolved_config({:ok, config}, default), do: resolved_config(config, default)
  defp resolved_config(%ServiceConfig{raw: raw}, _default), do: Config.parse(raw)
  defp resolved_config({:error, reason}, _default), do: {:error, reason}
  defp resolved_config(other, _default), do: {:error, {:unsupported, other}}

  defp parse_default(nil), do: %Config{}

  defp parse_default(json) when is_binary(json) do
    case Jason.decode(json) do
      {:ok, map} ->
        parse_default(map)

      {:error, error} ->
        raise ArgumentError, "invalid :default_service_config: " <> Exception.message(error)
    end
  end

  defp parse_default(map) do
    case Config.parse(map) do
      {:ok, config} -> config
      {:error, reason} -> raise ArgumentError, "invalid :default_service_config: #{reason}"
    end
  end

  @doc """
  Returns `{policy, throttle}` for one call. The client reads these values one
  time for each call. Thus, a config update does not change a call in progress. If
  `policy` is `nil`, the client must not retry the call.
  """
  def plan(nil = _settings, _path, _message_size), do: {nil, nil}

  def plan(%{config: config, throttle: throttle} = settings, path, message_size) do
    policy =
      case String.split(path, "/") do
        ["", service, method] -> Config.policy(config, service, method)
        _ -> nil
      end

    cond do
      policy == nil -> {nil, throttle}
      message_size > settings.buffer_size -> {nil, throttle}
      true -> {cap(policy, settings.max_attempts), throttle}
    end
  end

  defp cap(%Policy{} = policy, limit),
    do: %{policy | max_attempts: min(policy.max_attempts, limit)}

  @doc "Records a call without an error in the throttle."
  def record_result(throttle, {:ok, _}), do: Throttle.success(throttle)
  def record_result(throttle, {:ok, _, _}), do: Throttle.success(throttle)
  def record_result(_throttle, _result), do: :ok

  # Keep transport operations in the caller, which owns the pool lease, attempt
  # evidence and telemetry. Only report the outcome to the state machine, so a
  # decoded reply never needs to cross process boundaries.
  def run(%Policy{} = policy, throttle, opts, attempt) do
    deadline = deadline(opts[:timeout])
    {:ok, pid} = :gen_statem.start(__MODULE__, {self(), policy, throttle, deadline}, [])
    call = %{pid: pid, flag: :atomics.new(1, []), deadline: deadline}

    try do
      dispatch(call, opts, attempt, 0, nil)
    after
      Attempt.take()
      :gen_statem.stop(pid)
    end
  end

  defp dispatch(call, opts, attempt, previous, last_result) do
    # The caller itself can be descheduled after the machine releases a retry.
    with {:ok, _} <- admit(call, previous, opts) do
      case attempt.(previous, fn -> admit(call, previous, opts) end, call) do
        :unavailable ->
          last_result

        result ->
          event = {:result, outcome(result), Attempt.take()}

          case :gen_statem.call(call.pid, event, :infinity) do
            :finish -> result
            :cancelled -> cancelled()
            :deadline -> deadline_exceeded()
            {:attempt, number} -> dispatch(call, opts, attempt, number, result)
          end
      end
    end
  end

  # Also checked immediately before sending, after acquiring a new channel.
  defp admit(_call, 0, opts), do: {:ok, opts}

  defp admit(call, _previous, opts) do
    case {:atomics.get(call.flag, 1), remaining(call.deadline)} do
      {1, _} -> cancelled()
      {0, 0} -> deadline_exceeded()
      {0, :infinity} -> {:ok, opts}
      {0, remaining} -> {:ok, Keyword.put(opts, :timeout, remaining)}
    end
  end

  def track(%{pid: pid, flag: flag}, stream) do
    stream = %{stream | cancel_flag: flag}
    :gen_statem.cast(pid, {:track, stream})
    stream
  end

  def cancel_fun(%{pid: pid, flag: flag}) do
    fn ->
      if :atomics.compare_exchange(flag, 1, 0, 1) == :ok do
        :gen_statem.cast(pid, :cancel)
      end

      :ok
    end
  end

  @impl true
  def callback_mode, do: :handle_event_function

  @impl true
  def init({owner, policy, throttle, deadline}) do
    {:ok, :attempting,
     %{
       monitor: Process.monitor(owner),
       policy: policy,
       throttle: throttle,
       deadline: deadline,
       attempts: 1,
       backoffs: 0,
       stream: nil,
       waiter: nil
     }}
  end

  # An attempt reports its result synchronously. Keep its caller waiting during
  # backoff, while the machine remains free to handle cancellation and owner exit.
  @impl true
  def handle_event({:call, from}, {:result, status, evidence}, :attempting, data) do
    case decide(data, status, evidence) do
      :stop ->
        {:next_state, :finished, %{data | stream: nil}, [{:reply, from, :finish}]}

      {:retry, delay, backoffs} ->
        data = %{data | waiter: from, stream: nil, backoffs: backoffs}
        wake_at = min(now() + delay, data.deadline)
        {:next_state, :backoff, data, [wake_timer(wake_at)]}
    end
  end

  def handle_event(:state_timeout, {:wake, wake_at}, :backoff, data) do
    cond do
      remaining(data.deadline) == 0 ->
        {:next_state, :finished, %{data | waiter: nil}, [{:reply, data.waiter, :deadline}]}

      remaining(wake_at) > 0 ->
        {:keep_state_and_data, [wake_timer(wake_at)]}

      true ->
        next = %{data | waiter: nil, attempts: data.attempts + 1}
        {:next_state, :attempting, next, [{:reply, data.waiter, {:attempt, data.attempts}}]}
    end
  end

  # A late cancel must not touch a stream that has already completed.
  def handle_event(:cast, :cancel, :finished, _data), do: :keep_state_and_data

  def handle_event(:cast, {:track, stream}, :attempting, data) do
    {:keep_state, %{data | stream: stream}}
  end

  def handle_event(:cast, :cancel, :backoff, data) do
    {:next_state, :cancelled, %{data | waiter: nil}, [{:reply, data.waiter, :cancelled}]}
  end

  def handle_event(:cast, :cancel, :attempting, data) do
    if data.stream, do: data.stream.channel.adapter.cancel(data.stream)
    {:next_state, :cancelled, %{data | stream: nil}}
  end

  # Cancellation and the caller's stream registration can arrive in either order.
  def handle_event(:cast, {:track, stream}, :cancelled, _data) do
    stream.channel.adapter.cancel(stream)
    :keep_state_and_data
  end

  def handle_event({:call, from}, {:result, _, _}, :cancelled, _data) do
    {:keep_state_and_data, [{:reply, from, :cancelled}]}
  end

  def handle_event(:info, {:DOWN, ref, :process, _, _}, _, %{monitor: ref}) do
    {:stop, :normal}
  end

  # Split very long pushbacks at the runtime timer limit without retrying early.
  defp wake_timer(wake_at) do
    {:state_timeout, min(remaining(wake_at), 4_294_967_295), {:wake, wake_at}}
  end

  defp decide(data, {:ok, status}, %Attempt{headers?: false, origin: origin, trailers: trailers})
       when origin in [:remote, :transport] do
    case pushback(trailers) do
      :stop_pushback ->
        Throttle.failure(data.throttle)
        :stop

      {:ok, delay} ->
        cond do
          not MapSet.member?(data.policy.codes, status) -> :stop
          Throttle.failure(data.throttle) == :throttled -> :stop
          data.attempts >= data.policy.max_attempts -> :stop
          delay -> {:retry, delay, 0}
          true -> {:retry, backoff(data.policy, data.backoffs, jitter()), data.backoffs + 1}
        end
    end
  end

  defp decide(data, :success, _) do
    Throttle.success(data.throttle)
    :stop
  end

  defp decide(_, _, _), do: :stop

  defp outcome({:ok, _}), do: :success
  defp outcome({:ok, _, _}), do: :success
  defp outcome({:error, %GRPC.RPCError{status: status}}), do: {:ok, status}
  defp outcome({:error, %GRPC.RPCError{status: status}, _metadata}), do: {:ok, status}
  defp outcome(_result), do: :error

  # The server's delay replaces the backoff. A value that is not one non-negative
  # integer means "do not retry".
  defp pushback(trailers) do
    case for({@pushback, value} <- trailers, do: value) do
      [] ->
        {:ok, nil}

      [value] ->
        case Integer.parse(value) do
          {milliseconds, ""} when milliseconds >= 0 -> {:ok, milliseconds}
          _ -> :stop_pushback
        end

      _ ->
        :stop_pushback
    end
  end

  @doc """
  Returns the delay in milliseconds before a retry. The delay increases
  exponentially to a maximum value. Then the function multiplies it by `jitter`.
  """
  def backoff(%Policy{} = policy, retries, jitter) do
    base =
      try do
        min(policy.initial_backoff * :math.pow(policy.multiplier, retries), policy.max_backoff)
      rescue
        ArithmeticError -> policy.max_backoff
      end

    round(base * jitter)
  end

  defp jitter, do: 1 - @jitter + 2 * @jitter * :rand.uniform()

  defp deadline(timeout) when is_number(timeout), do: now() + max(round(timeout), 0)
  defp deadline(_), do: :infinity

  defp remaining(:infinity), do: :infinity
  defp remaining(deadline), do: max(deadline - now(), 0)

  defp now, do: System.monotonic_time(:millisecond)

  defp deadline_exceeded do
    GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :deadline)
    {:error, GRPC.RPCError.exception(GRPC.Status.deadline_exceeded(), "Deadline expired")}
  end

  defp cancelled do
    GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :cancelled)
    {:error, GRPC.RPCError.exception(GRPC.Status.cancelled(), "The operation was cancelled")}
  end
end
