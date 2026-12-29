defmodule CustomServerTest do
  # The tests register themselves to watch the handler.
  use ExUnit.Case, async: false

  alias CustomServer.ClientAdapter
  alias CustomServer.Endpoint
  alias CustomServer.Listener
  alias Fixture.Greeter.Stub
  alias Fixture.Request

  @metadata %{"authorization" => "token", "x-name" => "world"}

  setup_all do
    listener = start_supervised!({Listener, target: Endpoint})
    port = free_port()

    start_supervised!(
      {GRPC.Server.Supervisor, endpoint: Endpoint, port: port, start_server: true}
    )

    %{
      listener: listener,
      custom: {Listener.port(listener), ClientAdapter},
      cowboy: {port, GRPC.Client.Adapters.Gun}
    }
  end

  setup %{listener: listener} do
    Process.register(self(), :custom_server_observer)

    on_exit(fn -> wait_until(fn -> Listener.connections(listener) == [] end) end)
  end

  # The same service and interceptor, called with the same generated stub.
  for server <- [:cowboy, :custom] do
    describe "#{server}:" do
      setup context do
        {port, adapter} = Map.fetch!(context, unquote(server))
        {:ok, channel} = GRPC.Stub.connect("127.0.0.1:#{port}", adapter: adapter)
        on_exit(fn -> GRPC.Stub.disconnect(channel) end)
        %{channel: channel}
      end

      test "unary with metadata", %{channel: channel} do
        assert {:ok, %{text: "hello world"}, %{headers: headers, trailers: trailers}} =
                 Stub.unary(channel, %Request{text: "hello"},
                   metadata: @metadata,
                   return_headers: true
                 )

        assert headers["x-served-by"] == "greeter"
        assert trailers["x-count"] == "1"
      end

      test "client streaming", %{channel: channel} do
        stream = Stub.collect(channel, metadata: @metadata)
        GRPC.Stub.send_request(stream, %Request{text: "a"})
        GRPC.Stub.send_request(stream, %Request{text: "b"}, end_stream: true)

        assert {:ok, %{text: "a,b"}} = GRPC.Stub.recv(stream)
      end

      test "server streaming", %{channel: channel} do
        assert {:ok, replies} = Stub.expand(channel, %Request{text: "r"}, metadata: @metadata)
        assert Enum.map(replies, fn {:ok, reply} -> reply.text end) == ["r1", "r2", "r3"]
      end

      test "bidirectional streaming, one message at a time", %{channel: channel} do
        stream = Stub.chat(channel, metadata: @metadata)
        GRPC.Stub.send_request(stream, %Request{text: "a"})
        assert {:ok, replies} = GRPC.Stub.recv(stream)
        assert [{:ok, %{text: "a"}}] = Enum.take(replies, 1)

        GRPC.Stub.send_request(stream, %Request{text: "b"}, end_stream: true)
        assert [{:ok, %{text: "b"}}] = Enum.to_list(replies)
      end

      test "an error keeps its details and trailers", %{channel: channel} do
        assert {:error, %GRPC.RPCError{status: 3, message: "asked to fail"} = error, metadata} =
                 Stub.unary(channel, %Request{text: "fail"},
                   metadata: @metadata,
                   return_headers: true,
                   return_error_metadata: true
                 )

        assert [%{type_url: "fixture/detail"}] = error.details
        assert metadata.trailers["x-reason"] == "asked"
      end

      test "a failure after a reply", %{channel: channel} do
        assert {:ok, replies} = Stub.expand(channel, %Request{text: "fail"}, metadata: @metadata)

        assert [{:ok, %{text: "first"}}, {:error, %GRPC.RPCError{status: 10}}] =
                 Enum.to_list(replies)
      end

      test "the interceptor rejects a call", %{channel: channel} do
        assert {:error, %GRPC.RPCError{status: 16}} = Stub.unary(channel, %Request{text: "a"})
      end

      test "a deadline stops the handler", %{channel: channel} do
        assert {:error, %GRPC.RPCError{status: 4}} =
                 Stub.unary(channel, %Request{text: "hang"}, metadata: @metadata, timeout: 200)

        assert_receive {:hanging, handler}
        assert_down(handler)
      end

      test "cancelling stops the handler", %{channel: channel} do
        stream = Stub.chat(channel, metadata: @metadata)
        GRPC.Stub.send_request(stream, %Request{text: "hang"})
        assert_receive {:hanging, handler}

        GRPC.Stub.cancel(stream)
        assert_down(handler)
      end
    end
  end

  test "a client that doesn't read holds the handler back", %{custom: {port, adapter}} do
    {:ok, channel} = GRPC.Stub.connect("127.0.0.1:#{port}", adapter: adapter)
    assert {:ok, replies} = Stub.expand(channel, %Request{text: "flood"}, metadata: @metadata)

    sent = last_sent(0)
    assert sent < 100

    assert Enum.count(replies) == 500
    assert last_sent(sent) == 500
  end

  test "disconnecting stops a handler that is writing", %{custom: {port, adapter}} do
    {:ok, channel} = GRPC.Stub.connect("127.0.0.1:#{port}", adapter: adapter)
    stream = Stub.chat(channel, metadata: @metadata)
    GRPC.Stub.send_request(stream, %Request{text: "a"})
    GRPC.Stub.send_request(stream, %Request{text: "hang"})
    assert_receive {:hanging, handler}

    :gen_tcp.close(stream.payload.socket)
    assert_down(handler)
  end

  test "an unknown method is unimplemented", %{custom: {port, _}} do
    {:ok, socket} = :gen_tcp.connect(~c"127.0.0.1", port, CustomServer.Wire.options())
    :ok = CustomServer.Wire.write(socket, {:call, "/fixture.Greeter/Nope", %{}, :infinity})

    assert {:ok, {:headers, _}} = CustomServer.Wire.read(socket, 1_000)
    assert {:ok, {:status, 12, _, _, _}} = CustomServer.Wire.read(socket, 1_000)
    :gen_tcp.close(socket)
  end

  # The last reply the handler reports having sent, once it stops reporting.
  defp last_sent(last) do
    receive do
      {:sent, n} -> last_sent(n)
    after
      300 -> last
    end
  end

  defp assert_down(pid) do
    monitor = Process.monitor(pid)
    assert_receive {:DOWN, ^monitor, _, _, _}, 1_000
  end

  defp free_port do
    {:ok, socket} = :gen_tcp.listen(0, [])
    {:ok, port} = :inet.port(socket)
    :gen_tcp.close(socket)
    port
  end

  defp wait_until(check, attempts \\ 300) do
    cond do
      check.() ->
        :ok

      attempts == 0 ->
        raise "connections are still open"

      true ->
        Process.sleep(10)
        wait_until(check, attempts - 1)
    end
  end
end
