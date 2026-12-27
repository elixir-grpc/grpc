defmodule GRPC.Server.Http1ChunkDrainTest do
  use GRPC.Integration.TestCase, async: false

  @path "/helloworld.Greeter/SayHello"

  defmodule HelloServer do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(req, _stream), do: %Helloworld.HelloReply{message: "Hello, #{req.name}"}
  end

  test "a completed gRPC-Web request keeps the HTTP/1.1 connection usable" do
    run_server(HelloServer, fn port ->
      {:ok, socket} = open_socket(port)
      :ok = :gen_tcp.send(socket, request("first"))
      assert {:ok, response} = recv_until(socket, <<>>, &contains?(&1, "Hello, first"))

      :ok = :gen_tcp.send(socket, request("second"))
      assert {:ok, response} = recv_until(socket, response, &contains?(&1, "Hello, second"))
      assert length(:binary.matches(response, "HTTP/1.1 200")) == 2
      :gen_tcp.close(socket)
    end)
  end

  test "an early gRPC-Web error drains a chunked body before connection reuse" do
    run_server(HelloServer, fn port ->
      {:ok, socket} = open_socket(port)
      :ok = :gen_tcp.send(socket, unfinished_request(@path))

      assert {:ok, response} =
               recv_until(socket, <<>>, &contains?(&1, "grpc-status: 12"))

      :ok = :gen_tcp.send(socket, "0\r\n\r\n")
      :ok = :gen_tcp.send(socket, request("next"))

      assert {:ok, response} = recv_until(socket, response, &contains?(&1, "Hello, next"))
      assert length(:binary.matches(response, "HTTP/1.1 200")) == 2
      :gen_tcp.close(socket)
    end)
  end

  test "an unknown route drains a chunked body before connection reuse" do
    run_server(HelloServer, fn port ->
      {:ok, socket} = open_socket(port)
      :ok = :gen_tcp.send(socket, unfinished_request("/unknown.Service/Method"))

      assert {:ok, response} = recv_until(socket, <<>>, &contains?(&1, "HTTP/1.1 404"))

      :ok = :gen_tcp.send(socket, "0\r\n\r\n")
      :ok = :gen_tcp.send(socket, request("next"))

      assert {:ok, response} = recv_until(socket, response, &contains?(&1, "Hello, next"))
      assert length(:binary.matches(response, "HTTP/1.1 ")) == 2
      :gen_tcp.close(socket)
    end)
  end

  test "an early gRPC-Web error closes a connection whose request body stays open" do
    run_server(HelloServer, fn port ->
      {:ok, socket} = open_socket(port)
      :ok = :gen_tcp.send(socket, unfinished_request(@path))

      assert {:ok, _response} =
               recv_until(socket, <<>>, &contains?(&1, "grpc-status: 12"))

      assert :ok = await_closed(socket, System.monotonic_time(:millisecond) + 2_000)
      :gen_tcp.close(socket)
    end)
  end

  defp open_socket(port) do
    :gen_tcp.connect(~c"localhost", port, [:binary, active: false])
  end

  defp request(name) do
    proto = Protobuf.encode(%Helloworld.HelloRequest{name: name})
    body = <<0, byte_size(proto)::32, proto::binary>>

    "POST #{@path} HTTP/1.1\r\nhost: localhost\r\n" <>
      "content-type: application/grpc-web+proto\r\n" <>
      "content-length: #{byte_size(body)}\r\n\r\n" <> body
  end

  defp unfinished_request(path) do
    frame = <<0, 0, 0, 0, 0>>

    "POST #{path} HTTP/1.1\r\nhost: localhost\r\n" <>
      "content-type: application/grpc-web+proto\r\n" <>
      "grpc-encoding: unsupported\r\ntransfer-encoding: chunked\r\n\r\n" <>
      "#{Integer.to_string(byte_size(frame), 16)}\r\n" <> frame <> "\r\n"
  end

  defp recv_until(socket, response, done?) do
    if done?.(response) do
      {:ok, response}
    else
      case :gen_tcp.recv(socket, 0, 3_000) do
        {:ok, data} -> recv_until(socket, response <> data, done?)
        {:error, reason} -> {:error, reason}
      end
    end
  end

  defp await_closed(socket, deadline) do
    remaining = max(deadline - System.monotonic_time(:millisecond), 0)

    case :gen_tcp.recv(socket, 0, remaining) do
      {:ok, _data} -> await_closed(socket, deadline)
      {:error, :closed} -> :ok
      {:error, reason} -> {:error, reason}
    end
  end

  defp contains?(data, needle), do: :binary.match(data, needle) != :nomatch
end
