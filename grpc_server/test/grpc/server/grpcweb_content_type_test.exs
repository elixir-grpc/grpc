defmodule GRPC.Server.GrpcWebContentTypeTest do
  use ExUnit.Case, async: false

  defmodule HelloServer do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(%{"name" => name}, stream), do: say_hello(%{name: name}, stream)

    def say_hello(%{name: "fail"}, _stream) do
      raise GRPC.RPCError, status: :invalid_argument, message: "bad name"
    end

    def say_hello(req, _stream), do: %Helloworld.HelloReply{message: "Hello, #{req.name}"}
  end

  setup do
    {:ok, _pid, port} = GRPC.Server.start(HelloServer, 0, [])
    on_exit(fn -> GRPC.Server.stop(HelloServer) end)
    %{port: port}
  end

  test "a binary gRPC-Web reply uses the gRPC-Web content type", %{port: port} do
    {headers, body} = post(port, :http, "application/grpc-web+proto", "web")
    assert body =~ "Hello, web"
    assert headers["content-type"] == "application/grpc-web+proto"
  end

  test "a gRPC-Web error keeps the web content type and carries the status in the body", %{
    port: port
  } do
    {headers, body} = post(port, :http, "application/grpc-web+proto", "fail")
    assert <<0x80, size::32, trailers::binary-size(size)>> = body
    assert trailers =~ "grpc-status: 3"
    refute Map.has_key?(headers, "grpc-status")
    assert headers["content-type"] == "application/grpc-web+proto"
  end

  test "native gRPC keeps the protobuf content type", %{port: port} do
    {headers, _body} = post(port, :http2, "application/grpc+proto", "native")
    assert headers["content-type"] == "application/grpc+proto"
  end

  test "native gRPC JSON replies keep the gRPC content type", %{port: port} do
    {headers, body} = post_frame(port, :http2, "application/grpc+json", ~s({"name":"native"}))
    assert <<0, size::32, json::binary-size(size)>> = body
    assert %{"message" => "Hello, native"} = Jason.decode!(json)
    assert headers["content-type"] == "application/grpc+json"
  end

  test "gRPC-Web JSON replies keep the gRPC-Web content type", %{port: port} do
    {headers, _body} = post_frame(port, :http, "application/grpc-web+json", ~s({"name":"web"}))
    assert headers["content-type"] == "application/grpc-web+json"
  end

  defp post(port, protocol, content_type, name) do
    proto = Protobuf.encode(%Helloworld.HelloRequest{name: name})
    post_frame(port, protocol, content_type, proto)
  end

  defp post_frame(port, protocol, content_type, payload) do
    body = <<0, byte_size(payload)::32, payload::binary>>

    {:ok, conn} = :gun.open(~c"localhost", port, %{protocols: [protocol]})
    on_exit(fn -> :gun.close(conn) end)
    {:ok, ^protocol} = :gun.await_up(conn, 5_000)

    ref = :gun.post(conn, "/helloworld.Greeter/SayHello", [{"content-type", content_type}], body)
    assert {:response, :nofin, 200, headers} = :gun.await(conn, ref, 3_000)
    assert {:ok, reply} = :gun.await_body(conn, ref, 3_000)
    {Map.new(headers), reply}
  end
end
