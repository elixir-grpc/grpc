# The service, interceptor and endpoint. Both servers run these unchanged.

defmodule CustomServer.Greeter do
  use GRPC.Server, service: Fixture.Greeter.Service

  alias Fixture.Reply

  def unary(%{text: "fail"}, stream) do
    GRPC.Server.set_trailers(stream, %{"x-reason" => "asked"})

    raise GRPC.RPCError,
      status: :invalid_argument,
      message: "asked to fail",
      details: [%Google.Protobuf.Any{type_url: "fixture/detail", value: "why"}]
  end

  def unary(%{text: "hang"}, _stream), do: hang()

  def unary(request, stream) do
    name = GRPC.Stream.get_headers(stream)["x-name"]
    GRPC.Server.set_headers(stream, %{"x-served-by" => "greeter"})
    GRPC.Server.set_trailers(stream, %{"x-count" => "1"})
    %Reply{text: "#{request.text} #{name}"}
  end

  def collect(requests, _stream) do
    %Reply{text: Enum.map_join(requests, ",", & &1.text)}
  end

  def expand(%{text: "fail"}, stream) do
    GRPC.Server.send_reply(stream, %Reply{text: "first"})
    raise GRPC.RPCError, status: :aborted, message: "failed after a reply"
  end

  # Large replies, so that the socket buffers fill while the client doesn't read.
  def expand(%{text: "flood"}, stream) do
    payload = String.duplicate("x", 64_000)

    Enum.each(1..500, fn n ->
      GRPC.Server.send_reply(stream, %Reply{text: payload})
      observe({:sent, n})
    end)
  end

  def expand(request, stream) do
    Enum.each(1..3, fn n ->
      GRPC.Server.send_reply(stream, %Reply{text: "#{request.text}#{n}"})
    end)
  end

  def chat(requests, stream) do
    Enum.each(requests, fn
      %{text: "hang"} -> hang()
      request -> GRPC.Server.send_reply(stream, %Reply{text: request.text})
    end)
  end

  defp hang do
    observe({:hanging, self()})
    Process.sleep(:infinity)
  end

  # The test registers itself to watch what the handler does.
  defp observe(event) do
    case Process.whereis(:custom_server_observer) do
      nil -> :ok
      observer -> send(observer, event)
    end
  end
end

defmodule CustomServer.Auth do
  @behaviour GRPC.Server.Interceptor

  @impl true
  def init(token), do: token

  @impl true
  def call(request, stream, next, token) do
    case GRPC.Stream.get_headers(stream)["authorization"] do
      ^token -> next.(request, stream)
      _ -> {:error, GRPC.RPCError.exception(:unauthenticated, "bad token")}
    end
  end
end

defmodule CustomServer.Endpoint do
  use GRPC.Endpoint

  intercept(CustomServer.Auth, "token")
  run(CustomServer.Greeter)
end
