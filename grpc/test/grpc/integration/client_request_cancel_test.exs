defmodule GRPC.Integration.ClientRequestCancelTest do
  # The server signals each request to the registered test process.
  use GRPC.Integration.TestCase, async: false

  alias GRPC.Client.Adapters.{Gun, Mint}
  alias Routeguide.{Feature, Point, Rectangle}
  alias Routeguide.RouteGuide.Stub

  defmodule Server do
    use GRPC.Server, service: Routeguide.RouteGuide.Service

    def get_feature(_point, _stream) do
      wait_for_test()
      %Feature{name: "ok"}
    end

    def list_features(%{lo: %{latitude: 1}}, stream) do
      for n <- 1..3, do: GRPC.Server.send_reply(stream, %Feature{name: to_string(n)})
      wait_for_test()
    end

    def list_features(_rect, _stream), do: wait_for_test()

    def record_route(_points, stream), do: send_headers_and_wait(stream)

    def route_chat(_notes, stream), do: send_headers_and_wait(stream)

    defp send_headers_and_wait(stream) do
      send(GRPC.Integration.ClientRequestCancelTest, {:serving, self()})

      receive do
        :send_headers -> GRPC.Server.send_headers(stream, %{})
      end

      receive do
        :finish -> :ok
      after
        5_000 -> :ok
      end
    end

    defp wait_for_test do
      send(GRPC.Integration.ClientRequestCancelTest, {:serving, self()})

      receive do
        :finish -> :ok
      after
        5_000 -> raise "client did not cancel the call"
      end
    end
  end

  setup do
    Process.register(self(), __MODULE__)
    :ok
  end

  for adapter <- [Mint, Gun] do
    describe "#{inspect(adapter)}" do
      @describetag adapter: adapter

      for method <- [:get_feature, :list_features] do
        test "cancel #{method} from another process before headers", %{adapter: adapter} do
          with_channel(adapter, fn channel, connection ->
            owner = self()

            call =
              Task.async(fn ->
                request = if unquote(method) == :get_feature, do: %Point{}, else: %Rectangle{}

                apply(Stub, unquote(method), [
                  channel,
                  request,
                  [on_request: fn cancel -> send(owner, {:cancel, cancel}) end]
                ])
              end)

            assert_receive {:cancel, cancel}, 1_000
            assert_receive {:serving, handler}, 1_000
            server = Process.monitor(handler)
            response = monitor_response(connection)
            assert :ok = cancel.()
            assert :ok = cancel.()
            assert {:error, %GRPC.RPCError{status: 1}} = Task.await(call)
            assert_receive {:DOWN, ^response, :process, _, _}, 1_000
            assert_receive {:DOWN, ^server, :process, _, _}, 1_000

            # Only one lease is available, so this also checks it was returned.
            check_normal_call(channel, connection)
          end)
        end
      end

      test "cancel while reading buffered replies", %{adapter: adapter} do
        with_channel(adapter, fn channel, connection ->
          request = %Rectangle{lo: %Point{latitude: 1}}

          assert {:ok, replies} =
                   Stub.list_features(channel, request,
                     on_request: fn cancel -> send(self(), {:cancel, cancel}) end
                   )

          assert_receive {:cancel, cancel}
          assert_receive {:serving, handler}, 1_000
          server = Process.monitor(handler)
          response = monitor_response(connection)

          assert [{:ok, %Feature{name: "1"}}, {:error, %GRPC.RPCError{status: 1}}] =
                   Enum.map(replies, fn item ->
                     cancel.()
                     item
                   end)

          assert_receive {:DOWN, ^response, :process, _, _}, 1_000
          assert_receive {:DOWN, ^server, :process, _, _}, 1_000
          check_normal_call(channel, connection)
        end)
      end

      test "a failed callback resets the request and returns the lease", %{adapter: adapter} do
        with_channel(adapter, fn channel, connection ->
          assert_raise RuntimeError, "callback failed", fn ->
            Stub.get_feature(channel, %Point{},
              on_request: fn _cancel ->
                assert_receive {:serving, handler}, 1_000
                send(self(), {:monitors, Process.monitor(handler), monitor_response(connection)})
                raise "callback failed"
              end
            )
          end

          assert_receive {:monitors, server, response}
          assert_receive {:DOWN, ^response, :process, _, _}, 1_000
          assert_receive {:DOWN, ^server, :process, _, _}, 1_000
          check_normal_call(channel, connection)
        end)
      end
    end
  end

  test "halting one Mint reader releases another reader between pulls" do
    with_channel(Mint, fn channel, connection ->
      request = %Rectangle{lo: %Point{latitude: 1}}
      assert {:ok, replies} = Stub.list_features(channel, request)
      assert_receive {:serving, _handler}, 1_000
      monitor = monitor_response(connection)

      owner = self()

      reader =
        Task.async(fn ->
          Enum.map(replies, fn reply ->
            send(owner, :between_reads)

            receive do
              :resume -> reply
            end
          end)
        end)

      assert_receive :between_reads, 1_000
      assert [ok: %Feature{name: "2"}] = Enum.take(replies, 1)
      assert_receive {:DOWN, ^monitor, :process, _, :normal}, 1_000
      send(reader.pid, :resume)
      assert [ok: %Feature{name: "1"}] = Task.await(reader)
      check_normal_call(channel, connection)
    end)
  end

  for method <- [:record_route, :route_chat], stage <- [:before, :after] do
    test "cancel #{method} on Mint #{stage} headers while a read is waiting" do
      with_channel(Mint, fn channel, connection ->
        stream = apply(Stub, unquote(method), [channel])
        assert_receive {:serving, handler}, 1_000

        pid = stream.payload.stream_response_pid
        response = Process.monitor(pid)
        :erlang.trace(pid, true, [:receive])

        reader =
          Task.async(fn ->
            case GRPC.Stub.recv(stream) do
              {:ok, replies} when is_struct(replies) or is_function(replies) ->
                Enum.to_list(replies)

              other ->
                [other]
            end
          end)

        assert_receive {:trace, ^pid, :receive, {:"$gen_call", _, {:get_response, _}}}, 1_000

        if unquote(stage) == :after do
          send(handler, :send_headers)

          assert_receive {:trace, ^pid, :receive,
                          {:"$gen_call", _, {:consume_response, {:headers, _}}}},
                         1_000

          # The next message is handled after the headers.
          :sys.get_state(pid)
        end

        :erlang.trace(pid, false, [:receive])
        GRPC.Stub.cancel(stream)

        assert [{:error, %GRPC.RPCError{status: 1}}] = Task.await(reader)
        assert_receive {:DOWN, ^response, :process, _, :normal}, 1_000
        assert {:open, %{requests: requests}} = :sys.get_state(connection)
        assert requests == %{}
        send(handler, :finish)
        check_normal_call(channel, connection)
      end)
    end
  end

  defp check_normal_call(channel, connection) do
    callback = fn _cancel ->
      assert_receive {:serving, handler}, 1_000
      send(self(), {:response, monitor_response(connection)})
      send(handler, :finish)
    end

    assert {:ok, %Feature{name: "ok"}} = Stub.get_feature(channel, %Point{}, on_request: callback)
    assert_receive {:response, response}
    assert_receive {:DOWN, ^response, :process, _, _}, 1_000
  end

  defp monitor_response(connection) do
    case :sys.get_state(connection) do
      {:open, %{requests: requests}} ->
        [%{stream_response_pid: pid}] = Map.values(requests)
        Process.monitor(pid)

      %{response_processes: processes} ->
        [%{response_pid: pid}] = Map.values(processes)
        Process.monitor(pid)
    end
  end

  defp with_channel(adapter, fun) do
    run_server(Server, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}",
          adapter: adapter,
          pool: %{size: 1, max_overflow: 0, max_streams: 1}
        )

      try do
        [{pool, _}] =
          Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, channel.pool})

        [%{channel: %{adapter_payload: %{conn_pid: conn}}}] =
          Map.values(:sys.get_state(pool).channels)

        fun.(channel, conn)
      after
        GRPC.Stub.disconnect(channel)
      end
    end)
  end
end
