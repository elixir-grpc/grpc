defmodule GRPC.Server.Adapters.Cowboy.AcceptEncodingTest do
  # grpc-core clients (Python, C++, Ruby) put a space after each comma of
  # `grpc-accept-encoding`. The reply must still be compressed for them.
  use ExUnit.Case, async: false

  defmodule GzipServer do
    use GRPC.Server,
      service: Helloworld.Greeter.Service,
      compressors: [GRPC.Compressor.Gzip]

    def say_hello(_request, stream) do
      GRPC.Server.set_compressor(stream, GRPC.Compressor.Gzip)
      %Helloworld.HelloReply{message: "ok"}
    end
  end

  test "a list without spaces gets a gzip reply" do
    assert_proper_gzip_reply("identity,deflate,gzip")
  end

  test "a list with a space after each comma gets a gzip reply" do
    assert_proper_gzip_reply("identity, deflate, gzip")
  end

  defp assert_proper_gzip_reply(accept_encoding) do
    assert %{"grpc-encoding" => "gzip", "grpc-status" => "0"} = say_hello(accept_encoding)
  end

  defp say_hello(accept_encoding) do
    {:ok, _pid, port} =
      start_supervised(%{
        id: GzipServer,
        start: {GRPC.Server, :start, [GzipServer, 0, []]},
        type: :worker,
        shutdown: 500
      })

    try do
      request(port, accept_encoding)
    after
      GRPC.Server.stop(GzipServer)
    end
  end

  defp request(port, accept_encoding) do
    {:ok, conn} = :gun.open(~c"localhost", port, %{protocols: [:http2]})
    {:ok, :http2} = :gun.await_up(conn, 5_000)

    message = Protobuf.encode(%Helloworld.HelloRequest{name: "gzip"})
    body = <<0::8, byte_size(message)::32, message::binary>>

    headers = [
      {"content-type", "application/grpc+proto"},
      {"te", "trailers"},
      {"grpc-accept-encoding", accept_encoding}
    ]

    ref = :gun.post(conn, "/helloworld.Greeter/SayHello", headers, body)
    reply_headers = await_headers(conn, ref, %{})
    :gun.close(conn)
    reply_headers
  end

  defp await_headers(conn, ref, seen) do
    case :gun.await(conn, ref, 5_000) do
      {:response, :fin, _status, headers} ->
        Map.merge(seen, Map.new(headers))

      {:response, :nofin, _status, headers} ->
        await_headers(conn, ref, Map.merge(seen, Map.new(headers)))

      {:data, :fin, _data} ->
        seen

      {:data, :nofin, _data} ->
        await_headers(conn, ref, seen)

      {:trailers, trailers} ->
        Map.merge(seen, Map.new(trailers))
    end
  end
end
