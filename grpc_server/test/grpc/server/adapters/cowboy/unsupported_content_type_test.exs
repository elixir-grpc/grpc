defmodule GRPC.Server.Adapters.Cowboy.UnsupportedContentTypeTest do
  use GRPC.Integration.TestCase, async: false

  test "an unsupported native gRPC content type returns HTTP 415" do
    run_server(FeatureServer, fn port ->
      assert {415, _headers, "", _trailers} = call(port, "image/jpeg")
    end)
  end

  test "a supported native gRPC content type serves the same request" do
    run_server(FeatureServer, fn port ->
      assert {200, _headers, body, trailers} = call(port, "application/grpc")
      assert <<0, size::32, message::binary-size(size)>> = body
      assert %Routeguide.Feature{name: "1,2"} = Protobuf.decode(message, Routeguide.Feature)
      assert {"grpc-status", "0"} in trailers
    end)
  end

  defp call(port, content_type) do
    {:ok, conn} = :gun.open(~c"localhost", port, %{protocols: [:http2]})
    on_exit(fn -> :gun.close(conn) end)
    {:ok, :http2} = :gun.await_up(conn, 5_000)

    request = Protobuf.encode(%Routeguide.Point{latitude: 1, longitude: 2})
    body = <<0, byte_size(request)::32, request::binary>>
    headers = [{"content-type", content_type}, {"te", "trailers"}]
    ref = :gun.post(conn, "/routeguide.RouteGuide/GetFeature", headers, body)

    case :gun.await(conn, ref, 5_000) do
      {:response, :fin, status, response_headers} ->
        {status, response_headers, "", []}

      {:response, :nofin, status, response_headers} ->
        {body, trailers} = await_body(conn, ref, "")
        {status, response_headers, body, trailers}
    end
  end

  defp await_body(conn, ref, body) do
    case :gun.await(conn, ref, 5_000) do
      {:data, :fin, data} -> {body <> data, []}
      {:data, :nofin, data} -> await_body(conn, ref, body <> data)
      {:trailers, trailers} -> {body, trailers}
    end
  end
end
