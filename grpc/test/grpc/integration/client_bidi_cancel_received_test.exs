defmodule GRPC.Integration.ClientBidiCancelReceivedTest do
  use GRPC.Integration.TestCase, async: false

  alias GRPC.Client.Adapters.{Gun, Mint}
  alias GRPC.RPCError

  defmodule ChatServer do
    use GRPC.Server, service: Routeguide.RouteGuide.Service

    def route_chat(requests, stream) do
      Enum.each(requests, fn note ->
        GRPC.Server.send_reply(stream, %{note | message: "Reply: #{note.message}"})
      end)

      send(Application.fetch_env!(:grpc, :cancel_queued_reply_test_pid), :sent)
    end
  end

  setup do
    Application.put_env(:grpc, :cancel_queued_reply_test_pid, self())
    on_exit(fn -> Application.delete_env(:grpc, :cancel_queued_reply_test_pid) end)
  end

  for adapter <- [Gun, Mint] do
    test "#{inspect(adapter)} reads queued replies when the call stays active" do
      run_server(ChatServer, fn port ->
        {:ok, channel} =
          GRPC.Stub.connect("localhost:#{port}", adapter: unquote(adapter))

        {_stream, replies} = start_chat(channel)

        assert [{:ok, %{message: "Reply: Message 2"}}, {:ok, %{message: "Reply: Message 3"}}] =
                 Enum.to_list(replies)
      end)
    end

    test "#{inspect(adapter)} returns CANCELLED after queued replies are cancelled" do
      run_server(ChatServer, fn port ->
        {:ok, channel} =
          GRPC.Stub.connect("localhost:#{port}", adapter: unquote(adapter))

        {stream, replies} = start_chat(channel)
        GRPC.Stub.cancel(stream)

        assert [{:error, %RPCError{status: status}}] = Enum.to_list(replies)
        assert status == GRPC.Status.cancelled()
      end)
    end
  end

  defp start_chat(channel) do
    stream = Routeguide.RouteGuide.Stub.route_chat(channel)

    for n <- 1..3 do
      GRPC.Stub.send_request(stream, %Routeguide.RouteNote{message: "Message #{n}"},
        end_stream: n == 3
      )
    end

    assert {:ok, replies} = GRPC.Stub.recv(stream)
    assert [{:ok, %{message: "Reply: Message 1"}}] = Enum.take(replies, 1)
    assert_receive :sent, 1_000
    Process.sleep(100)
    {stream, replies}
  end
end
