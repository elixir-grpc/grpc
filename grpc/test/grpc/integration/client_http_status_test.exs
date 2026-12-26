defmodule GRPC.Integration.ClientHTTPStatusTest do
  use ExUnit.Case, async: true

  alias GRPC.Client.Adapters.{Gun, Mint}

  defmodule Proxy do
    def init(req, {status, headers, body} = response) do
      {:ok, _, req} = :cowboy_req.read_body(req)
      {:ok, :cowboy_req.reply(status, headers, body, req), response}
    end
  end

  for adapter <- [Gun, Mint] do
    describe "with the #{inspect(adapter)} adapter" do
      @describetag adapter: adapter

      for {http, expected} <- [
            {400, :internal},
            {401, :unauthenticated},
            {403, :permission_denied},
            {404, :unimplemented},
            {429, :unavailable},
            {502, :unavailable},
            {503, :unavailable},
            {504, :unavailable},
            {418, :unknown}
          ] do
        test "HTTP #{http} without grpc-status returns #{expected}", %{adapter: adapter} do
          channel = connect(adapter, unquote(http), %{}, "")
          status = GRPC.Status.unquote(expected)()

          assert {:error, %GRPC.RPCError{status: ^status}} =
                   Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{})
        end
      end

      test "a proxy error body is not a streamed gRPC message", %{adapter: adapter} do
        channel = connect(adapter, 503, %{"content-type" => "text/plain"}, "unavailable")

        assert {:error, %GRPC.RPCError{status: 14}} =
                 Routeguide.RouteGuide.Stub.list_features(channel, %Routeguide.Rectangle{})
      end

      test "an explicit gRPC error takes precedence over the HTTP status", %{adapter: adapter} do
        headers = %{
          "content-type" => "application/grpc",
          "grpc-status" => "7",
          "grpc-message" => "access%20denied"
        }

        channel = connect(adapter, 401, headers, "")

        assert {:error, %GRPC.RPCError{status: 7, message: "access denied"}} =
                 Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{})
      end
    end
  end

  defp connect(adapter, status, headers, body) do
    ref = make_ref()
    dispatch = :cowboy_router.compile([{:_, [{:_, Proxy, {status, headers, body}}]}])
    {:ok, _} = :cowboy.start_clear(ref, [port: 0], %{env: %{dispatch: dispatch}})
    on_exit(fn -> :cowboy.stop_listener(ref) end)

    {:ok, channel} = GRPC.Stub.connect("localhost:#{:ranch.get_port(ref)}", adapter: adapter)
    on_exit(fn -> GRPC.Stub.disconnect(channel) end)
    channel
  end
end
