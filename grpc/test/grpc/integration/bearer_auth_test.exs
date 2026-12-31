defmodule GRPC.Integration.BearerAuthTest do
  use GRPC.Integration.TestCase

  alias GRPC.Client.Interceptors.BearerAuth
  alias Routeguide.RouteGuide.Stub
  alias Routeguide.{Feature, Point, Rectangle, RouteNote, RouteSummary}

  defmodule Server do
    use GRPC.Server, service: Routeguide.RouteGuide.Service

    def get_feature(_point, stream) do
      report(stream)
      %Feature{}
    end

    def list_features(_rectangle, stream) do
      report(stream)
      GRPC.Server.send_reply(stream, %Feature{})
    end

    def record_route(points, stream) do
      report(stream)
      %RouteSummary{point_count: Enum.count(points)}
    end

    def route_chat(notes, stream) do
      report(stream)
      Enum.each(notes, &GRPC.Server.send_reply(stream, &1))
    end

    defp report(stream) do
      send(GRPC.Integration.BearerAuthTest, {:request, GRPC.Stream.get_headers(stream)})
    end
  end

  defmodule Endpoint do
    use GRPC.Endpoint
    run(Server)
  end

  for adapter <- [GRPC.Client.Adapters.Gun, GRPC.Client.Adapters.Mint] do
    describe "with #{inspect(adapter)}" do
      @describetag adapter: adapter

      test "fetches once per RPC on the same channel", %{adapter: adapter} do
        counter = :counters.new(1, [])

        provider = fn ->
          :counters.add(counter, 1, 1)
          {:ok, "token-#{:counters.get(counter, 1)}"}
        end

        with_channel(adapter, provider, fn channel ->
          assert :counters.get(counter, 1) == 0
          opts = [metadata: %{"Authorization" => "old", "x-call" => "kept"}]
          assert {:ok, %Feature{}} = Stub.get_feature(channel, %Point{}, opts)

          assert_receive {:request,
                          %{
                            "authorization" => "Bearer token-1",
                            "x-channel" => "kept",
                            "x-call" => "kept"
                          }}

          assert {:ok, replies} = Stub.list_features(channel, %Rectangle{})
          assert [{:ok, %Feature{}}] = Enum.to_list(replies)
          assert_receive {:request, %{"authorization" => "Bearer token-2"}}

          route = Stub.record_route(channel, opts)
          refute Map.has_key?(route.headers, "authorization")
          assert :counters.get(counter, 1) == 3
          assert {:ok, %RouteSummary{point_count: 2}} = send_two(route, %Point{})
          assert_receive {:request, %{"authorization" => "Bearer token-3", "x-call" => "kept"}}

          chat = Stub.route_chat(channel)
          refute Map.has_key?(chat.headers, "authorization")
          assert :counters.get(counter, 1) == 4
          assert {:ok, replies} = send_two(chat, %RouteNote{})
          assert [{:ok, %RouteNote{}}, {:ok, %RouteNote{}}] = Enum.to_list(replies)
          assert_receive {:request, %{"authorization" => "Bearer token-4"}}
          assert :counters.get(counter, 1) == 4
        end)
      end

      test "provider failure sends no request and keeps the reason private", %{adapter: adapter} do
        with_channel(adapter, fn -> {:error, "private detail"} end, fn channel ->
          error = GRPC.RPCError.new(:unauthenticated)

          logs =
            ExUnit.CaptureLog.capture_log(fn ->
              assert {:error, ^error} = Stub.get_feature(channel, %Point{})
              assert {:error, ^error} = Stub.list_features(channel, %Rectangle{})
              assert assert_raise(GRPC.RPCError, fn -> Stub.record_route(channel) end) == error
              assert assert_raise(GRPC.RPCError, fn -> Stub.route_chat(channel) end) == error
            end)

          refute logs =~ "private detail"
          refute_receive {:request, _}
        end)
      end
    end
  end

  defp send_two(stream, message) do
    stream
    |> GRPC.Stub.send_request(message)
    |> GRPC.Stub.send_request(message, end_stream: true)
    |> GRPC.Stub.recv()
  end

  defp with_channel(adapter, provider, test) do
    Process.register(self(), __MODULE__)

    run_endpoint(Endpoint, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}",
          adapter: adapter,
          headers: [{"authorization", "stale"}, {"x-channel", "kept"}],
          interceptors: [{BearerAuth, token: provider}]
        )

      try do
        test.(channel)
      after
        GRPC.Stub.disconnect(channel)
      end
    end)
  end
end
