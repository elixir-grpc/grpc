# Run grpc-go's unmodified interop client against the server under test.
defmodule Interop.Metrics do
  use GRPC.Server.ORCA, min_interval: 1_000

  @impl true
  def metrics, do: Agent.get(__MODULE__, & &1)
end

defmodule Interop.OrcaServer do
  use GRPC.Server, service: Grpc.Testing.TestService.Service

  def unary_call(request, stream) do
    if report = request.orca_per_query_report do
      GRPC.Server.ORCA.set_metrics(stream, metrics(report))
    end

    Interop.Server.unary_call(request, stream)
  end

  def full_duplex_call(requests, stream) do
    requests
    |> Stream.each(fn request ->
      if report = request.orca_oob_report do
        Agent.update(Interop.Metrics, fn _ -> metrics(report) end)
      end
    end)
    |> Interop.Server.full_duplex_call(stream)
  end

  defp metrics(report) do
    %{
      cpu_utilization: report.cpu_utilization,
      mem_utilization: report.memory_utilization,
      utilization: report.utilization,
      request_cost: report.request_cost
    }
  end
end

defmodule Interop.OrcaEndpoint do
  use GRPC.Endpoint

  # No provider for per-call metrics. Empty unary probes must rely on the
  # client's latest out-of-band report, never a copy in the trailers.
  run(Interop.OrcaServer, interceptors: [GRPC.Server.ORCA])
  run(Interop.Metrics)
end

[client] = System.argv()
{:ok, _} = Application.ensure_all_started(:grpc_server)
{:ok, _} = Agent.start_link(fn -> %{} end, name: Interop.Metrics)

{:ok, _pid, port} =
  GRPC.Server.start_endpoint(Interop.OrcaEndpoint, 0, adapter_opts: [ip: {127, 0, 0, 1}])

for test <- ~w(orca_per_rpc orca_oob) do
  IO.puts("Running grpc-go #{test}")

  args = [
    "--server_host=127.0.0.1",
    "--server_port=#{port}",
    "--test_case=#{test}",
    ~s(--service_config_json={"loadBalancingConfig":[{"test_backend_metrics_load_balancer":{}}]})
  ]

  {_, 0} = System.cmd(client, args, into: IO.stream())
end
