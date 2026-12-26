defmodule GRPC.Server.Adapters.Cowboy.EarlyErrorTest do
  use GRPC.Integration.TestCase, async: false

  test "an unsupported compression returns a gRPC trailers-only response" do
    headers = call("application/grpc+proto", [{"grpc-encoding", "unsupported"}])

    assert headers["grpc-status"] == "12"
    assert headers["content-type"] in ["application/grpc", "application/grpc+proto"]
  end

  test "an unsupported codec returns a gRPC error without echoing the unknown codec" do
    headers = call("application/grpc+unknown", [])

    assert headers["grpc-status"] == "12"
    assert headers["content-type"] == "application/grpc"
  end

  defp call(content_type, extra_headers) do
    run_server(FeatureServer, fn port ->
      {:ok, conn} = :gun.open(~c"localhost", port, %{protocols: [:http2]})
      on_exit(fn -> :gun.close(conn) end)
      {:ok, :http2} = :gun.await_up(conn, 5_000)

      headers = [{"content-type", content_type}, {"te", "trailers"} | extra_headers]
      ref = :gun.post(conn, "/routeguide.RouteGuide/GetFeature", headers, <<0, 0::32>>)
      assert {:response, :fin, 200, headers} = :gun.await(conn, ref, 5_000)
      Map.new(headers)
    end)
  end
end
