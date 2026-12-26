defmodule GRPC.Integration.ClientContentTypeTest do
  use ExUnit.Case, async: true

  alias GRPC.Client.Adapters.{Gun, Mint}

  @unknown GRPC.Status.unknown()

  defmodule ReplyHandler do
    def init(req, {content_type, body}) do
      {:ok, _, req} = :cowboy_req.read_body(req)
      req = :cowboy_req.stream_reply(200, %{"content-type" => content_type}, req)
      :ok = :cowboy_req.stream_body(body, :nofin, req)
      :ok = :cowboy_req.stream_trailers(%{"grpc-status" => "0"}, req)
      {:ok, req, nil}
    end
  end

  for adapter <- [Gun, Mint] do
    test "#{inspect(adapter)} rejects a non-gRPC Content-Type despite valid gRPC frames" do
      channel = connect(unquote(adapter), "image/jpeg", GRPC.Codec.Proto)

      assert {:error, %GRPC.RPCError{status: @unknown}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{},
                 timeout: 1_000
               )
    end

    test "#{inspect(adapter)} accepts the same reply with a gRPC Content-Type" do
      channel = connect(unquote(adapter), "application/grpc", GRPC.Codec.Proto)

      assert {:ok, %Helloworld.HelloReply{message: "reply"}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{},
                 timeout: 1_000
               )
    end

    test "#{inspect(adapter)} accepts a JSON reply with a gRPC JSON Content-Type" do
      channel = connect(unquote(adapter), "application/grpc+json", GRPC.Codec.JSON)

      assert {:ok, %{"message" => "reply"}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{},
                 timeout: 1_000
               )
    end

    test "#{inspect(adapter)} accepts a legacy JSON reply with the JSON codec" do
      channel = connect(unquote(adapter), "application/json", GRPC.Codec.JSON)

      assert {:ok, %{"message" => "reply"}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{},
                 timeout: 1_000
               )
    end
  end

  test "Gun accepts a WebText reply with the WebText codec" do
    channel = connect(Gun, "application/grpc-web-text", GRPC.Codec.WebText)

    assert {:ok, %Helloworld.HelloReply{message: "reply"}} =
             Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{},
               timeout: 1_000
             )
  end

  defp connect(adapter, content_type, codec) do
    ref = {__MODULE__, make_ref()}
    reply = codec.encode(%Helloworld.HelloReply{message: "reply"}) |> IO.iodata_to_binary()
    frame = <<0, byte_size(reply)::32, reply::binary>>

    body =
      if function_exported?(codec, :pack_for_channel, 1),
        do: codec.pack_for_channel(frame),
        else: frame

    dispatch = :cowboy_router.compile([{:_, [{:_, ReplyHandler, {content_type, body}}]}])
    {:ok, _} = :cowboy.start_clear(ref, [port: 0], %{env: %{dispatch: dispatch}})
    on_exit(fn -> :cowboy.stop_listener(ref) end)

    {:ok, channel} =
      GRPC.Stub.connect("localhost:#{:ranch.get_port(ref)}", adapter: adapter, codec: codec)

    on_exit(fn -> GRPC.Stub.disconnect(channel) end)
    channel
  end
end
