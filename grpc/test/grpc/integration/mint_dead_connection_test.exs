defmodule GRPC.Integration.MintDeadConnectionTest do
  # A call can reach the connection process after the socket closed, but before the
  # process reads `:tcp_closed`. The send fails, and Mint >= 1.12 closes the socket.
  # `:gen_tcp.close/1` also removes a queued `:tcp_closed`, so nothing else reports
  # the dead connection.
  # async: false, because it toggles `:pool_enabled`.
  use GRPC.Integration.TestCase, async: false

  @adapter GRPC.Client.Adapters.Mint
  @ceiling 5_000

  defmodule HelloServer do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(req, _stream), do: %Helloworld.HelloReply{message: "Hello, #{req.name}"}
  end

  setup do
    previous = Application.get_env(:grpc, :pool_enabled)
    on_exit(fn -> Application.put_env(:grpc, :pool_enabled, previous) end)
  end

  for pool? <- [true, false], retry <- [0, 3] do
    test "calls work again after one finds the socket closed (pool: #{pool?}, retry: #{retry})" do
      Application.put_env(:grpc, :pool_enabled, unquote(pool?))

      run_server(HelloServer, fn port ->
        channel = connect(port, adapter_opts: [retry: unquote(retry)])
        assert {:ok, _reply} = say_hello(channel)

        assert {:error, %GRPC.RPCError{status: 14}} = call_on_closed_socket(channel)

        # The server never stopped, so only the client can be at fault from here on.
        assert {:ok, _reply} = port |> connect([]) |> say_hello()

        assert {:ok, _reply} = retry_until_ok(channel)
      end)
    end
  end

  # Suspends the connection process, only to fix the order of its mailbox: the call
  # first, then the closed socket. A busy process gets the same order by itself.
  defp call_on_closed_socket(channel) do
    conn_pid = conn_pid(channel)
    :sys.suspend(conn_pid)

    call = Task.async(fn -> say_hello(channel) end)
    await_queued(conn_pid, "the call", &match?({:"$gen_call", _from, _request}, &1))

    # A killed handler closes the socket without a GOAWAY, as a crashed server does.
    for pid <- :ranch.procs(inspect(HelloServer), :connections), do: Process.exit(pid, :kill)
    await_queued(conn_pid, ":tcp_closed", &match?({:tcp_closed, _socket}, &1))

    :sys.resume(conn_pid)
    Task.await(call, @ceiling)
  end

  # Returns the last reply, so that a failure shows what the caller still gets.
  defp retry_until_ok(channel, deadline \\ deadline()) do
    case say_hello(channel) do
      {:ok, _reply} = ok ->
        ok

      error ->
        if past?(deadline) do
          error
        else
          Process.sleep(20)
          retry_until_ok(channel, deadline)
        end
    end
  end

  defp await_queued(pid, what, matches?, deadline \\ deadline()) do
    {:messages, messages} = Process.info(pid, :messages)

    cond do
      Enum.any?(messages, matches?) ->
        :ok

      past?(deadline) ->
        flunk("#{what} never reached the connection process")

      true ->
        Process.sleep(10)
        await_queued(pid, what, matches?, deadline)
    end
  end

  defp deadline, do: System.monotonic_time(:millisecond) + @ceiling
  defp past?(deadline), do: System.monotonic_time(:millisecond) > deadline

  defp connect(port, opts) do
    {:ok, channel} = GRPC.Stub.connect("127.0.0.1:#{port}", [adapter: @adapter] ++ opts)
    on_exit(fn -> GRPC.Stub.disconnect(channel) end)
    channel
  end

  defp say_hello(channel) do
    Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: "World"},
      timeout: @ceiling
    )
  end

  defp conn_pid(%{pool: pool_ref}) when not is_nil(pool_ref) do
    [{pool_pid, _}] =
      Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

    [%{channel: %{adapter_payload: %{conn_pid: pid}}}] =
      Map.values(:sys.get_state(pool_pid).channels)

    pid
  end

  defp conn_pid(%{adapter_payload: %{conn_pid: pid}}), do: pid
end
