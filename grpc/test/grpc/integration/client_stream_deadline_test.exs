defmodule GRPC.Integration.ClientStreamDeadlineTest do
  use ExUnit.Case, async: true

  alias GRPC.Client.Adapters.{Gun, Mint}

  @deadline_exceeded GRPC.Status.deadline_exceeded()

  defmodule LateReplyHandler do
    def init(req, reply) do
      {:ok, _, req} = :cowboy_req.read_body(req)
      req = :cowboy_req.stream_reply(200, %{"content-type" => "application/grpc"}, req)

      Process.sleep(1_500)

      body = Protobuf.encode(reply)
      :cowboy_req.stream_body(<<0, byte_size(body)::32, body::binary>>, :nofin, req)
      :cowboy_req.stream_trailers(%{"grpc-status" => "0"}, req)
      {:ok, req, reply}
    end
  end

  for adapter <- [Gun, Mint],
      shape <- [:server_stream, :client_stream, :bidirectional_stream] do
    test "#{inspect(adapter)} #{shape} ends at its explicit timeout" do
      shape = unquote(shape)
      channel = connect(unquote(adapter), reply_for(shape))
      started = System.monotonic_time(:millisecond)

      assert_deadline(shape, call(shape, channel, timeout: 300))
      assert System.monotonic_time(:millisecond) - started < 1_200
    end

    test "#{inspect(adapter)} #{shape} accepts the late reply with no timeout" do
      shape = unquote(shape)
      channel = connect(unquote(adapter), reply_for(shape))
      assert_late_reply(shape, call(shape, channel, []))
    end
  end

  for adapter <- [Gun, Mint] do
    test "#{inspect(adapter)} client stream honors a receive-only timeout" do
      channel = connect(unquote(adapter), %Routeguide.RouteSummary{point_count: 1})
      stream = Routeguide.RouteGuide.Stub.record_route(channel)
      stream = GRPC.Stub.send_request(stream, %Routeguide.Point{}, end_stream: true)
      started = System.monotonic_time(:millisecond)

      assert {:error, %GRPC.RPCError{status: @deadline_exceeded}} =
               GRPC.Stub.recv(stream, timeout: 300)

      assert System.monotonic_time(:millisecond) - started < 1_200
    end
  end

  defp call(:server_stream, channel, opts) do
    Routeguide.RouteGuide.Stub.list_features(channel, %Routeguide.Rectangle{}, opts)
  end

  defp call(:client_stream, channel, opts) do
    stream = Routeguide.RouteGuide.Stub.record_route(channel, opts)
    stream = GRPC.Stub.send_request(stream, %Routeguide.Point{}, end_stream: true)
    GRPC.Stub.recv(stream)
  end

  defp call(:bidirectional_stream, channel, opts) do
    stream = Routeguide.RouteGuide.Stub.route_chat(channel, opts)
    stream = GRPC.Stub.send_request(stream, %Routeguide.RouteNote{}, end_stream: true)
    GRPC.Stub.recv(stream)
  end

  defp assert_deadline(:client_stream, result) do
    assert {:error, %GRPC.RPCError{status: @deadline_exceeded}} = result
  end

  defp assert_deadline(_streaming_reply, result) do
    assert {:ok, replies} = result
    assert [{:error, %GRPC.RPCError{status: @deadline_exceeded}}] = Enum.to_list(replies)
  end

  defp assert_late_reply(:server_stream, result) do
    assert {:ok, replies} = result
    assert [{:ok, %Routeguide.Feature{name: "late"}}] = Enum.to_list(replies)
  end

  defp assert_late_reply(:client_stream, result) do
    assert {:ok, %Routeguide.RouteSummary{point_count: 1}} = result
  end

  defp assert_late_reply(:bidirectional_stream, result) do
    assert {:ok, replies} = result
    assert [{:ok, %Routeguide.RouteNote{message: "late"}}] = Enum.to_list(replies)
  end

  defp reply_for(:server_stream), do: %Routeguide.Feature{name: "late"}
  defp reply_for(:client_stream), do: %Routeguide.RouteSummary{point_count: 1}
  defp reply_for(:bidirectional_stream), do: %Routeguide.RouteNote{message: "late"}

  defp connect(adapter, reply) do
    ref = {__MODULE__, make_ref()}
    dispatch = :cowboy_router.compile([{:_, [{:_, LateReplyHandler, reply}]}])
    {:ok, _} = :cowboy.start_clear(ref, [port: 0], %{env: %{dispatch: dispatch}})
    on_exit(fn -> :cowboy.stop_listener(ref) end)

    {:ok, channel} = GRPC.Stub.connect("localhost:#{:ranch.get_port(ref)}", adapter: adapter)
    on_exit(fn -> GRPC.Stub.disconnect(channel) end)
    channel
  end
end
