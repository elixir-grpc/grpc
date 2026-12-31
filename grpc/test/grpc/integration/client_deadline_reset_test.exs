defmodule GRPC.Integration.ClientDeadlineResetTest do
  use ExUnit.Case, async: true

  import Bitwise

  alias GRPC.Client.Adapters.{Gun, Mint}

  @preface "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"
  @deadline_exceeded GRPC.Status.deadline_exceeded()
  @response_headers <<0x88, 0, 12, "content-type", 16, "application/grpc">>
  @status_zero <<0, 11, "grpc-status", 1, "0">>

  for adapter <- [Gun, Mint] do
    test "#{inspect(adapter)} does not treat a CANCEL reset before the deadline as expiry" do
      channel = connect(unquote(adapter), 100)

      assert {:error, %GRPC.RPCError{status: status}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{},
                 timeout: 500
               )

      refute status == @deadline_exceeded
    end

    test "#{inspect(adapter)} reports a CANCEL reset after the deadline as deadline exceeded" do
      channel = connect(unquote(adapter), {:manual, self()})

      caller =
        Task.async(fn ->
          Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{}, timeout: 300)
        end)

      assert_receive {:request_ready, server}, 1_000
      true = :erlang.suspend_process(caller.pid)

      try do
        Process.sleep(350)
        send(server, {:reset, self()})
        assert_receive {:reset_sent, ^server}, 1_000
      after
        true = :erlang.resume_process(caller.pid)
      end

      assert {:error, %GRPC.RPCError{status: @deadline_exceeded}} =
               Task.await(caller, 2_000)
    end

    test "#{inspect(adapter)} maps a midstream REFUSED_STREAM reset to unavailable" do
      channel = connect(unquote(adapter), {:stream_reset, 7})

      {:ok, replies} =
        Routeguide.RouteGuide.Stub.list_features(channel, %Routeguide.Rectangle{})

      assert [{:error, %GRPC.RPCError{status: status}}] = Enum.to_list(replies)
      assert status == GRPC.Status.unavailable()
    end

    test "#{inspect(adapter)} completes an empty server stream" do
      channel = connect(unquote(adapter), :empty_stream)

      {:ok, replies} =
        Routeguide.RouteGuide.Stub.list_features(channel, %Routeguide.Rectangle{})

      assert Enum.to_list(replies) == []
    end
  end

  test "Mint keeps a predeadline CANCEL reset when the caller reads after the deadline" do
    channel = connect(Mint, {:manual, self()})
    started_at = System.monotonic_time(:millisecond)

    caller =
      Task.async(fn ->
        Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{}, timeout: 2_000)
      end)

    assert_receive {:request_ready, server}, 1_000
    conn_pid = connection_pid(channel)
    {:open, state} = :sys.get_state(conn_pid)
    assert map_size(state.requests) == 1
    true = :erlang.suspend_process(caller.pid)

    try do
      send(server, {:reset, self()})
      assert_receive {:reset_sent, ^server}, 1_000
      await_request_removed(conn_pid, started_at + 1_000)
      Process.sleep(2_200)
    after
      true = :erlang.resume_process(caller.pid)
    end

    assert {:error, %GRPC.RPCError{status: status}} = Task.await(caller, 2_000)
    refute status == @deadline_exceeded
  end

  defp connect(adapter, reset_mode) do
    {:ok, listen} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
    {:ok, port} = :inet.port(listen)
    server = spawn_link(fn -> serve(listen, reset_mode) end)
    {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", adapter: adapter)

    on_exit(fn ->
      try do
        GRPC.Stub.disconnect(channel)
      after
        Process.unlink(server)
        Process.exit(server, :kill)
        :gen_tcp.close(listen)
      end
    end)

    channel
  end

  defp serve(listen, reset_mode) do
    {:ok, socket} = :gen_tcp.accept(listen)
    {:ok, @preface} = :gen_tcp.recv(socket, byte_size(@preface), 5_000)
    :ok = :gen_tcp.send(socket, frame(4, 0, 0, <<>>))
    stream = request_stream(socket)

    case reset_mode do
      {:stream_reset, code} ->
        :ok = :gen_tcp.send(socket, frame(1, 4, stream, @response_headers))
        :ok = :gen_tcp.send(socket, frame(3, 0, stream, <<code::32>>))

      :empty_stream ->
        :ok = :gen_tcp.send(socket, frame(1, 4, stream, @response_headers))
        :ok = :gen_tcp.send(socket, frame(1, 5, stream, @status_zero))

      mode ->
        reset_notice = wait_for_reset(mode)
        :ok = :gen_tcp.send(socket, frame(3, 0, stream, <<8::32>>))

        if reset_notice do
          send(reset_notice, {:reset_sent, self()})
        end
    end

    Process.sleep(3_000)
    :gen_tcp.close(socket)
  end

  defp await_request_removed(conn_pid, deadline) do
    {:open, state} = :sys.get_state(conn_pid)

    if map_size(state.requests) == 0 do
      assert System.monotonic_time(:millisecond) < deadline
    else
      assert System.monotonic_time(:millisecond) < deadline
      Process.sleep(10)
      await_request_removed(conn_pid, deadline)
    end
  end

  defp connection_pid(%GRPC.Channel{pool: pool}) do
    [{pool_pid, _}] =
      Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool})

    [%{channel: %{adapter_payload: %{conn_pid: conn_pid}}}] =
      pool_pid |> :sys.get_state() |> Map.fetch!(:channels) |> Map.values()

    conn_pid
  end

  defp wait_for_reset({:manual, owner}) do
    send(owner, {:request_ready, self()})

    receive do
      {:reset, ^owner} -> owner
    end
  end

  defp wait_for_reset(delay_ms) do
    Process.sleep(delay_ms)
    nil
  end

  defp request_stream(socket) do
    {:ok, <<size::24, type, flags, _::1, stream::31>>} = :gen_tcp.recv(socket, 9, 5_000)

    if size > 0 do
      {:ok, _payload} = :gen_tcp.recv(socket, size, 5_000)
    end

    cond do
      type == 4 and (flags &&& 1) == 0 ->
        :ok = :gen_tcp.send(socket, frame(4, 1, 0, <<>>))
        request_stream(socket)

      type in [0, 1] and (flags &&& 1) == 1 ->
        stream

      true ->
        request_stream(socket)
    end
  end

  defp frame(type, flags, stream, payload) do
    <<byte_size(payload)::24, type, flags, 0::1, stream::31, payload::binary>>
  end
end
