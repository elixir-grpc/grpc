defmodule GRPC.Server.ORCA do
  @moduledoc """
  Opt-in [ORCA backend metrics](https://grpc.io/docs/guides/custom-backend-metrics/).

  Define a provider that reads a fresh snapshot of application metrics. For
  out-of-band reporting, register it as a server. Each subscriber receives an
  immediate report followed by updates at its requested interval, subject to
  the configured minimum in milliseconds (default 30 seconds).

      defmodule MyMetrics do
        use GRPC.Server.ORCA, min_interval: 5_000

        @impl true
        def metrics, do: %{utilization: %{"pool" => MyPool.utilization()}}
      end

      defmodule MyEndpoint do
        use GRPC.Endpoint

        run MyMetrics
        run MyServer, interceptors: [{GRPC.Server.ORCA, provider: MyMetrics}]
      end

  The interceptor adds per-RPC trailing metadata. Omit its provider for
  per-request metrics alone. Omit the interceptor or the server registration
  to disable each mode independently. Restrict access to trusted clients and
  keep provider calls fast. They run in the RPC process. If a provider fails,
  per-call reporting still sends the handler's metrics. A subscription fails
  with `UNAVAILABLE` so the client can reconnect.

  In an RPC handler, call `set_metrics/2` to add or override metrics:

      GRPC.Server.ORCA.set_metrics(stream, request_cost: %{"db_queries" => 3})

  Supported scalar keys are `:cpu_utilization`, `:application_utilization`,
  `:mem_utilization`, `:rps_fractional` and `:eps`. All are non-negative.
  `:request_cost`, `:named_metrics` and `:utilization` are maps of strings to
  numbers. Memory and named resource utilization must be between 0 and 1.
  """

  @behaviour GRPC.Server.Interceptor
  alias GRPC.Server.ORCA.OrcaLoadReport

  @doc "Returns a fresh snapshot of server-wide metrics."
  @callback metrics() :: map() | keyword()

  defmacro __using__(opts) do
    quote do
      use GRPC.Server, service: GRPC.Server.ORCA.Service
      @behaviour GRPC.Server.ORCA
      @orca_min_interval Keyword.fetch!(
                           Keyword.validate!(unquote(opts), min_interval: 30_000),
                           :min_interval
                         )
      unless is_integer(@orca_min_interval) and @orca_min_interval in 1..4_294_967_295 do
        raise ArgumentError, "min_interval must be a positive timer interval in milliseconds"
      end

      def stream_core_metrics(request, stream) do
        GRPC.Server.ORCA.subscribe(request, stream, __MODULE__, @orca_min_interval)
      end
    end
  end

  @impl GRPC.Server.Interceptor
  def init(opts), do: Keyword.validate!(opts, provider: nil)[:provider]

  @impl GRPC.Server.Interceptor
  def call(request, stream, next, provider) do
    # Handlers return a reply, not the updated stream. Scope the accumulator
    # to this invocation and remove it even when the handler raises.
    ref = make_ref()

    try do
      next.(request, %{stream | orca: ref})
    after
      overrides = Process.delete(ref) || %{}
      metrics = merge(defaults(provider), overrides)

      if map_size(metrics) > 0 do
        report = struct!(OrcaLoadReport, metrics)

        GRPC.Server.set_trailers(stream, %{
          "endpoint-load-metrics-bin" => OrcaLoadReport.encode(report)
        })
      end
    end
  end

  @doc """
  Record metrics in the handler process. Later values replace earlier ones
  by name, including entries within maps. Returns the stream unchanged.
  Does nothing when the interceptor is disabled.
  """
  def set_metrics(%{orca: nil} = stream, _metrics), do: stream

  def set_metrics(%{orca: ref} = stream, metrics) do
    Process.put(ref, merge(Process.get(ref, %{}), validate!(metrics)))
    stream
  end

  defp merge(base, overrides) do
    Map.merge(base, overrides, fn
      _, a, b when is_map(a) -> Map.merge(a, b)
      _, _, b -> b
    end)
  end

  defp defaults(nil), do: %{}

  defp defaults(provider) do
    case snapshot(provider) do
      {:ok, metrics} -> metrics
      :error -> %{}
    end
  end

  defp snapshot(provider) do
    {:ok, validate!(provider.metrics())}
  catch
    # A provider may raise or exit (for example, a GenServer call timeout).
    _, _ -> :error
  end

  defp validate!(metrics) do
    Map.new(metrics, fn {key, value} ->
      unless valid?(key, value) do
        raise ArgumentError, "invalid ORCA metric #{inspect(key)}"
      end

      {key, value}
    end)
  end

  defp valid?(key, value)
       when key in [:cpu_utilization, :application_utilization, :rps_fractional, :eps],
       do: is_number(value) and value >= 0

  defp valid?(:mem_utilization, value), do: is_number(value) and value >= 0 and value <= 1

  defp valid?(key, values)
       when key in [:utilization, :request_cost, :named_metrics] and is_map(values) do
    Enum.all?(values, fn {name, value} ->
      is_binary(name) and String.valid?(name) and is_number(value) and
        (key != :utilization or valid?(:mem_utilization, value))
    end)
  end

  defp valid?(_, _), do: false

  @doc false
  def subscribe(request, stream, provider, minimum) do
    interval = interval_ms(request.report_interval, minimum)
    publish(stream, provider, interval, request.request_cost_names)
  end

  @doc false
  def interval_ms(nil, minimum), do: minimum

  def interval_ms(%{seconds: seconds, nanos: nanos}, minimum)
      when seconds in 0..315_576_000_000 and nanos in 0..999_999_999 do
    max(minimum, seconds * 1_000 + div(nanos + 999_999, 1_000_000))
  end

  def interval_ms(_, _) do
    raise GRPC.RPCError, status: :invalid_argument, message: "invalid ORCA report interval"
  end

  defp publish(stream, provider, interval, names) do
    report =
      case snapshot(provider) do
        {:ok, metrics} -> struct!(OrcaLoadReport, metrics)
        :error -> raise GRPC.RPCError, status: :unavailable, message: "ORCA metrics unavailable"
      end

    report =
      case names do
        [] -> report
        _ -> %{report | request_cost: Map.take(report.request_cost, names)}
      end

    stream = GRPC.Server.send_reply(stream, report)
    sleep(interval)
    publish(stream, provider, interval, names)
  end

  # A protobuf Duration can exceed the BEAM timer limit.
  defp sleep(ms) when ms > 4_294_967_295 do
    Process.sleep(4_294_967_295)
    sleep(ms - 4_294_967_295)
  end

  defp sleep(ms), do: Process.sleep(ms)
end
