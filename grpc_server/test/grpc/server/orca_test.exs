defmodule GRPC.Server.ORCATest do
  use GRPC.Integration.TestCase, async: true

  alias GRPC.Server.{ORCA, Test}
  alias GRPC.Server.ORCA.{OrcaLoadReport, OrcaLoadReportRequest}
  alias Google.Protobuf.Duration

  defmodule Greeter do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(request, stream) do
      GRPC.Server.set_trailers(stream, [{"x-id", "old"}, {"x-tag", "a"}, {"x-tag", "b"}])
      GRPC.Server.set_trailers(stream, %{"x-id" => "123"})
      ORCA.set_metrics(stream, cpu_utilization: 1.2, request_cost: %{"a" => 3})
      ORCA.set_metrics(stream, request_cost: %{"b" => 2})

      if request.name == "fail" do
        raise GRPC.RPCError, status: :invalid_argument
      end

      %Helloworld.HelloReply{}
    end
  end

  defmodule Metrics do
    use GRPC.Server.ORCA

    @impl true
    def metrics do
      send(GRPC.Server.ORCATest, {:sampled, self()})
      %{cpu_utilization: 0.5, mem_utilization: 0.2, request_cost: %{"a" => 0, "c" => 1}}
    end
  end

  defmodule Endpoint do
    use GRPC.Endpoint
    run Greeter, interceptors: [{ORCA, provider: Metrics}]
    run Metrics
  end

  test "success and error trailers preserve application metadata and merge metrics by name" do
    with_connection(fn conn ->
      for {name, status} <- [{"ok", "0"}, {"fail", "3"}] do
        ref = post(conn, "/helloworld.Greeter/SayHello", %Helloworld.HelloRequest{name: name})
        trailers = trailers(conn, ref)
        assert trailers["grpc-status"] == status
        assert trailers["x-id"] == "123"
        assert trailers["x-tag"] == "a,b"

        report =
          trailers["endpoint-load-metrics-bin"] |> Base.decode64!() |> OrcaLoadReport.decode()

        assert report.cpu_utilization == 1.2
        assert report.mem_utilization == 0.2
        assert report.request_cost == %{"a" => 3.0, "b" => 2.0, "c" => 1.0}
      end
    end)
  end

  test "the first report is immediate, filters costs and stops on cancellation" do
    with_connection(fn conn ->
      request = %OrcaLoadReportRequest{request_cost_names: ["c", "missing"]}
      ref = post(conn, "/xds.service.orca.v3.OpenRcaService/StreamCoreMetrics", request)
      assert_receive {:sampled, pid}, 2_000
      monitor = Process.monitor(pid)
      assert {:response, :nofin, 200, _} = :gun.await(conn, ref)
      assert {:data, :nofin, <<0, size::32, body::binary-size(size)>>} = :gun.await(conn, ref)
      assert OrcaLoadReport.decode(body).request_cost == %{"c" => 1.0}
      :gun.cancel(conn, ref)
      assert_receive {:DOWN, ^monitor, :process, ^pid, _}, 2_000
    end)
  end

  defmodule Unavailable do
    def metrics, do: exit(:timeout)
  end

  test "an unavailable provider preserves per-call metrics and fails subscriptions" do
    stream = Test.build_stream(Greeter, :SayHello)

    Test.run_interceptors([{ORCA, provider: Unavailable}], nil, stream, fn _, s ->
      ORCA.set_metrics(s, eps: 1, application_utilization: 1.5, named_metrics: %{"queue" => 2})
    end)

    report = OrcaLoadReport.decode(Test.response_trailers(stream)["endpoint-load-metrics-bin"])
    assert report.eps == 1.0
    assert report.application_utilization == 1.5
    assert report.named_metrics == %{"queue" => 2.0}

    error =
      assert_raise GRPC.RPCError, fn ->
        ORCA.subscribe(%OrcaLoadReportRequest{}, stream, Unavailable, 500)
      end

    assert error.status == GRPC.Status.unavailable()
  end

  test "disabled and empty recorders send no report" do
    for interceptors <- [[], [ORCA]] do
      stream = Test.build_stream(Greeter, :SayHello)

      Test.run_interceptors(interceptors, nil, stream, fn _, s ->
        if interceptors == [] do
          ORCA.set_metrics(s, eps: 1)
        end
      end)

      assert Test.response_trailers(stream) == %{}
    end
  end

  test "rejects invalid metric names, rates and resource utilization" do
    stream = Test.build_stream(Greeter, :SayHello)

    for metrics <- [
          [unknown: 1],
          [eps: -1],
          [mem_utilization: 1.1],
          [utilization: %{"x" => -1}],
          [named_metrics: %{x: 1}]
        ] do
      assert_raise ArgumentError, fn ->
        Test.run_interceptors([ORCA], nil, stream, fn _, s -> ORCA.set_metrics(s, metrics) end)
      end
    end
  end

  test "intervals respect the minimum and round up to milliseconds" do
    assert ORCA.interval_ms(nil, 500) == 500
    assert ORCA.interval_ms(%Duration{}, 500) == 500
    assert ORCA.interval_ms(%Duration{nanos: 1}, 500) == 500
    assert ORCA.interval_ms(%Duration{seconds: 1, nanos: 1}, 500) == 1_001

    for invalid <- [%Duration{seconds: -1}, %Duration{nanos: 1_000_000_000}] do
      assert_raise GRPC.RPCError, fn -> ORCA.interval_ms(invalid, 500) end
    end
  end

  defp with_connection(fun) do
    Process.register(self(), __MODULE__)

    run_endpoint(Endpoint, fn port ->
      {:ok, conn} = :gun.open(~c"localhost", port, %{protocols: [:http2]})

      try do
        {:ok, :http2} = :gun.await_up(conn)
        fun.(conn)
      after
        :gun.close(conn)
      end
    end)
  end

  defp post(conn, path, request) do
    message = Protobuf.encode(request)
    headers = [{"content-type", "application/grpc"}, {"te", "trailers"}]
    :gun.post(conn, path, headers, <<0, byte_size(message)::32, message::binary>>)
  end

  defp trailers(conn, ref) do
    case :gun.await(conn, ref) do
      {:response, :fin, 200, headers} -> Map.new(headers)
      {:response, :nofin, 200, _} -> trailers(conn, ref)
      {:data, :nofin, _} -> trailers(conn, ref)
      {:trailers, headers} -> Map.new(headers)
    end
  end
end
