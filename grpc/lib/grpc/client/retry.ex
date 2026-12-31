defmodule GRPC.Client.Retry do
  @moduledoc false
  # Unary retries under a service config policy, following A6 and grpc-go. The loop
  # sits below the interceptors, which therefore see one call.

  alias GRPC.Client.Retry.Attempt
  alias GRPC.Client.Retry.Canceller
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

  @doc "The settings of a connection, from its options. Raises on an invalid one."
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
  Applies what the resolver returned. Its service config replaces the default one;
  an invalid one leaves the config in use.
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
  What applies to one call: `{policy, throttle}`. It is read once for each call, so a
  config update does not change a call in progress. `policy` is `nil` when the call
  must not be retried.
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

  @doc "Counts a successful call towards the throttle."
  def record_result(throttle, {:ok, _}), do: Throttle.success(throttle)
  def record_result(throttle, {:ok, _, _}), do: Throttle.success(throttle)
  def record_result(_throttle, _result), do: :ok

  @doc """
  Runs `attempt.(previous_attempts, admit)` until its result is final.

  `attempt` calls `admit.()` right before it sends, since getting a channel takes
  time. It returns `{:ok, opts}` to send with, or the error that ends the call.
  `attempt` returns the result of the call, or `:unavailable` when there is no
  channel for one more attempt. `opts[:timeout]` bounds the whole call, waits
  included, and each attempt gets what is left of it.
  """
  def run(%Policy{} = policy, throttle, canceller, opts, attempt) do
    call = %{
      policy: policy,
      throttle: throttle,
      canceller: canceller,
      opts: opts,
      attempt: attempt,
      deadline: deadline(opts[:timeout])
    }

    try_attempt(call, 0, 0, nil)
  end

  # `previous` counts the attempts made, `backoffs` the retries since the last pushback.
  defp try_attempt(call, previous, backoffs, last_result) do
    case call.attempt.(previous, fn -> admit(call, previous) end) do
      :unavailable ->
        last_result

      result ->
        evidence = Attempt.take()

        case decide(call, result, evidence, previous + 1, backoffs) do
          :stop -> result
          {:retry, delay, backoffs} -> retry(call, previous + 1, backoffs, delay, result)
        end
    end
  end

  defp admit(call, 0 = _previous), do: {:ok, call.opts}

  # A cancel or the deadline may have come since the wait was scheduled.
  defp admit(call, _previous) do
    case {cancelled?(call.canceller), remaining(call.deadline)} do
      {true, _} -> cancelled()
      {false, 0} -> deadline_exceeded()
      {false, :infinity} -> {:ok, call.opts}
      {false, remaining} -> {:ok, Keyword.put(call.opts, :timeout, remaining)}
    end
  end

  defp cancelled?(nil), do: false
  defp cancelled?(canceller), do: Canceller.cancelled?(canceller)

  defp retry(call, previous, backoffs, delay, result) do
    remaining = remaining(call.deadline)

    cond do
      remaining != :infinity and delay >= remaining ->
        case wait(call.canceller, remaining) do
          :cancelled -> cancelled()
          :ok -> deadline_exceeded()
        end

      wait(call.canceller, delay) == :cancelled ->
        cancelled()

      true ->
        case admit(call, previous) do
          {:ok, _opts} -> try_attempt(call, previous, backoffs, result)
          error -> error
        end
    end
  end

  defp decide(call, result, evidence, attempts, backoffs) do
    with false <- cancelled?(call.canceller),
         {:ok, status} <- error_status(result),
         %Attempt{headers?: false, origin: origin} when origin != :unknown <- evidence,
         {:ok, pushback} <- pushback(evidence.trailers) do
      cond do
        not MapSet.member?(call.policy.codes, status) -> :stop
        Throttle.failure(call.throttle) == :throttled -> :stop
        attempts >= call.policy.max_attempts -> :stop
        pushback -> {:retry, pushback, 0}
        true -> {:retry, backoff(call.policy, backoffs, jitter()), backoffs + 1}
      end
    else
      :stop_pushback ->
        Throttle.failure(call.throttle)
        :stop

      _ ->
        record_result(call.throttle, result)
        :stop
    end
  end

  defp error_status({:error, %GRPC.RPCError{status: status}}), do: {:ok, status}
  defp error_status({:error, %GRPC.RPCError{status: status}, _metadata}), do: {:ok, status}
  defp error_status(_result), do: :error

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

  @doc "The delay in milliseconds before a retry: capped exponential, times `jitter`."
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

  # The longest wait the runtime accepts. A server's pushback can ask for more.
  @max_wait 4_294_967_295

  defp wait(nil, timeout), do: Process.sleep(min(timeout, @max_wait))
  defp wait(canceller, timeout), do: Canceller.wait(canceller, min(timeout, @max_wait))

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
