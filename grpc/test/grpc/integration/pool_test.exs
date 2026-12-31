defmodule GRPC.Integration.PoolTest do
  use GRPC.Integration.TestCase

  defmodule HelloServer do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(req, _stream) do
      %Helloworld.HelloReply{message: "Hello, #{req.name}"}
    end
  end

  defmodule SlowServer do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(req, _stream) do
      Process.sleep(100)
      %Helloworld.HelloReply{message: "Hello, #{req.name}"}
    end

    def loop_back(req, _stream) do
      client_pid = :erlang.binary_to_term(req.client_pid)
      client_msg = :erlang.binary_to_term(req.client_msg)
      send(client_pid, client_msg)
      Process.sleep(100)
      %Helloworld.LoopBackReply{message: "Hello, #{req.client_name}"}
    end
  end

  defmodule ErrorServer do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(_req, _stream) do
      raise GRPC.RPCError, status: :internal, message: "forced error"
    end
  end

  defmodule StreamingServer do
    use GRPC.Server, service: Routeguide.RouteGuide.Service

    def list_features(_rect, stream) do
      Enum.each(1..5, fn i ->
        GRPC.Server.send_reply(stream, %Routeguide.Feature{name: "Feature #{i}"})
      end)
    end

    def record_route(req_enum, _stream) do
      count = Enum.count(req_enum)
      %Routeguide.RouteSummary{point_count: count}
    end

    def route_chat(req_enum, stream) do
      Enum.each(req_enum, fn note ->
        GRPC.Server.send_reply(stream, note)
      end)
    end
  end

  test "RPC calls work through the pool" do
    run_server(HelloServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}")

      assert {:ok, %Helloworld.HelloReply{message: "Hello, World"}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: "World"})
    end)
  end

  test "a stale pool reference cannot serve a call after disconnect" do
    run_server(HelloServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}")
      assert is_reference(channel.pool)
      assert {:ok, _} = GRPC.Stub.disconnect(channel)

      assert {:error, %GRPC.RPCError{status: status}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: "World"})

      assert status == GRPC.Status.unavailable()
    end)
  end

  test "pool_size controls the number of open channels" do
    run_server(HelloServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", pool: %{size: 3})

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, channel.pool})

      state = :sys.get_state(pool_pid)
      assert map_size(state.channels) == 3
    end)
  end

  test "concurrent requests from multiple processes all succeed" do
    run_server(SlowServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}")

      tasks =
        for i <- 1..20 do
          Task.async(fn ->
            Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: "#{i}"})
          end)
        end

      results = Task.await_many(tasks, 5_000)
      assert Enum.all?(results, fn {status, _} -> status == :ok end)
    end)
  end

  test "channel is returned to pool after use, allowing sequential reuse" do
    run_server(HelloServer, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_overflow: 0, max_streams: 1})

      assert {:ok, _} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: "first"})

      assert {:ok, _} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: "second"})
    end)
  end

  test "overflow channel is opened when all pool channels are at max streams" do
    run_server(SlowServer, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_overflow: 1, max_streams: 1})

      client_pid = self()
      client_msg = :received_loopback_request

      task1 =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(client_pid),
            client_msg: :erlang.term_to_binary({client_msg, 1}),
            client_name: "1"
          })
        end)

      assert_receive {:received_loopback_request, 1}

      task2 =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(client_pid),
            client_msg: :erlang.term_to_binary({client_msg, 2}),
            client_name: "2"
          })
        end)

      assert_receive {:received_loopback_request, 2}

      assert {:ok, %Helloworld.LoopBackReply{}} = Task.await(task1, 2_000)
      assert {:ok, %Helloworld.LoopBackReply{}} = Task.await(task2, 2_000)
    end)
  end

  test "lease is released automatically when caller process dies mid-RPC" do
    run_server(SlowServer, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_streams: 1})

      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      test_pid = self()

      task =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(test_pid),
            client_msg: :erlang.term_to_binary(:acquired),
            client_name: "crash"
          })
        end)

      # Server sends :acquired once it has received the request (channel is held by task)
      assert_receive :acquired
      Task.shutdown(task, :brutal_kill)

      # :sys.get_state is a synchronous GenServer call — it sits behind the :DOWN message
      # in the pool server's mailbox, so by the time it returns the lease is already cleared
      state = :sys.get_state(pool_pid)
      assert Enum.all?(state.channels, fn {_, ch} -> ch.open_streams == 0 end)
      assert map_size(state.leases_by_monitor_ref) == 0

      assert {:ok, _} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: "after"})
    end)
  end

  test "pool replaces a crashed channel immediately to maintain pool_size" do
    run_server(HelloServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", pool: %{size: 2})
      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      %{channels: channels} = :sys.get_state(pool_pid)
      old_references = Map.keys(channels)
      assert Enum.count(old_references) == 2

      [{killed_id, wrapped_ch} | _] = Map.to_list(channels)
      conn_pid = wrapped_ch.channel.adapter_payload.conn_pid

      # Wait for the connection to actually be down so the pool's own :DOWN is
      # guaranteed to have been generated, then poll until it has been handled.
      ref = Process.monitor(conn_pid)
      Process.exit(conn_pid, :kill)
      assert_receive {:DOWN, ^ref, :process, ^conn_pid, _}

      new_references = await_channel_replaced(pool_pid, killed_id)

      assert Enum.count(new_references) == 2
      assert (new_references ++ old_references) |> Enum.uniq() |> Enum.count() == 3

      # The pool keeps serving on the replacement channel.
      assert {:ok, %Helloworld.HelloReply{}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: "after"})
    end)
  end

  defp await_channel_replaced(pool_pid, killed_id, tries \\ 200)

  defp await_channel_replaced(_pool_pid, _killed_id, 0),
    do: flunk("pool did not replace the crashed channel")

  defp await_channel_replaced(pool_pid, killed_id, tries) do
    %{channels: channels} = :sys.get_state(pool_pid)

    if map_size(channels) == 2 and not Map.has_key?(channels, killed_id) do
      Map.keys(channels)
    else
      await_channel_replaced(pool_pid, killed_id, tries - 1)
    end
  end

  test "nil max_overflow allows unbounded overflow connections" do
    run_server(SlowServer, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}",
          pool: %{size: 1, max_overflow: nil, max_streams: 1}
        )

      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      client_pid = self()

      tasks =
        for i <- 1..5 do
          Task.async(fn ->
            Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
              client_pid: :erlang.term_to_binary(client_pid),
              client_msg: :erlang.term_to_binary({:holding, i}),
              client_name: "#{i}"
            })
          end)
        end

      for i <- 1..5, do: assert_receive({:holding, ^i})

      state = :sys.get_state(pool_pid)
      assert map_size(state.channels) == 5

      for task <- tasks, do: assert({:ok, _} = Task.await(task, 2_000))
    end)
  end

  test "overflow channel increases channel count in pool state" do
    run_server(SlowServer, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_overflow: 1, max_streams: 1})

      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      client_pid = self()

      task1 =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(client_pid),
            client_msg: :erlang.term_to_binary(:holding_1),
            client_name: "1"
          })
        end)

      assert_receive :holding_1

      task2 =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(client_pid),
            client_msg: :erlang.term_to_binary(:holding_2),
            client_name: "2"
          })
        end)

      assert_receive :holding_2

      # :sys.get_state is synchronous — by the time it returns the overflow channel is open
      state = :sys.get_state(pool_pid)
      assert map_size(state.channels) == 2

      assert {:ok, _} = Task.await(task1, 2_000)
      assert {:ok, _} = Task.await(task2, 2_000)
    end)
  end

  test "resource_exhausted when pool is full and max_overflow is 0" do
    run_server(SlowServer, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_overflow: 0, max_streams: 1})

      client_pid = self()

      task =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(client_pid),
            client_msg: :erlang.term_to_binary(:holding),
            client_name: "1"
          })
        end)

      assert_receive :holding

      assert {:error, %GRPC.RPCError{status: status}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{
                 name: "blocked"
               })

      assert status == GRPC.Status.resource_exhausted()

      Task.await(task, 2_000)
    end)
  end

  test "resource_exhausted when pool and all overflow channels are at max_streams" do
    run_server(SlowServer, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_overflow: 1, max_streams: 1})

      client_pid = self()

      task1 =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(client_pid),
            client_msg: :erlang.term_to_binary(:holding_1),
            client_name: "1"
          })
        end)

      assert_receive :holding_1

      task2 =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(client_pid),
            client_msg: :erlang.term_to_binary(:holding_2),
            client_name: "2"
          })
        end)

      assert_receive :holding_2

      assert {:error, %GRPC.RPCError{status: status}} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{
                 name: "blocked"
               })

      assert status == GRPC.Status.resource_exhausted()

      assert {:ok, _} = Task.await(task1, 2_000)
      assert {:ok, _} = Task.await(task2, 2_000)
    end)
  end

  test "channel is returned to pool even when RPC returns an error" do
    run_server(ErrorServer, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_streams: 1})

      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      assert {:error, _} =
               Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: "fail"})

      # checkin is a cast — :sys.get_state sits behind it in the mailbox
      state = :sys.get_state(pool_pid)
      assert Enum.all?(state.channels, fn {_, ch} -> ch.open_streams == 0 end)
      assert map_size(state.leases_by_monitor_ref) == 0
    end)
  end

  test "disconnect stops the pool supervisor" do
    run_server(HelloServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}")
      pool_ref = channel.pool

      [{sup_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Supervisor, pool_ref})

      assert Process.alive?(sup_pid)

      {:ok, disconnected} = GRPC.Stub.disconnect(channel)
      assert disconnected.pool == nil

      refute Process.alive?(sup_pid)
    end)
  end

  test "server streaming retains pool lease until stream enumeration completes" do
    run_server(StreamingServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_streams: 1})
      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      rect = %Routeguide.Rectangle{lo: %Routeguide.Point{}, hi: %Routeguide.Point{}}
      {:ok, stream} = Routeguide.RouteGuide.Stub.list_features(channel, rect)

      # Before stream is consumed, lease MUST be held (open_streams == 1)
      state = :sys.get_state(pool_pid)
      assert Enum.any?(state.channels, fn {_, ch} -> ch.open_streams == 1 end)

      # Attempting another call should be resource_exhausted because max_streams is 1
      assert {:error, %GRPC.RPCError{status: status}} =
               Routeguide.RouteGuide.Stub.list_features(channel, rect)

      assert status == GRPC.Status.resource_exhausted()

      # Consume the stream
      features = Enum.to_list(stream)
      assert length(features) == 5

      # After stream is consumed, lease is released (open_streams == 0)
      state = :sys.get_state(pool_pid)
      assert Enum.all?(state.channels, fn {_, ch} -> ch.open_streams == 0 end)
      assert map_size(state.leases_by_monitor_ref) == 0

      # Now a new call succeeds
      assert {:ok, _} = Routeguide.RouteGuide.Stub.list_features(channel, rect)
    end)
  end

  test "server streaming early halt (Stream.take) releases pool lease" do
    run_server(StreamingServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_streams: 1})
      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      rect = %Routeguide.Rectangle{lo: %Routeguide.Point{}, hi: %Routeguide.Point{}}
      {:ok, stream} = Routeguide.RouteGuide.Stub.list_features(channel, rect)

      state = :sys.get_state(pool_pid)
      assert Enum.any?(state.channels, fn {_, ch} -> ch.open_streams == 1 end)

      # Halt early with Stream.take
      [feature] = stream |> Stream.take(1) |> Enum.to_list()
      assert feature == {:ok, %Routeguide.Feature{name: "Feature 1"}}

      # Lease should be released
      state = :sys.get_state(pool_pid)
      assert Enum.all?(state.channels, fn {_, ch} -> ch.open_streams == 0 end)
      assert map_size(state.leases_by_monitor_ref) == 0
    end)
  end

  test "server streaming consumed in Task.async releases pool lease across processes" do
    run_server(StreamingServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_streams: 1})
      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      rect = %Routeguide.Rectangle{lo: %Routeguide.Point{}, hi: %Routeguide.Point{}}
      # Initiated in parent process
      {:ok, stream} = Routeguide.RouteGuide.Stub.list_features(channel, rect)

      state = :sys.get_state(pool_pid)
      assert Enum.any?(state.channels, fn {_, ch} -> ch.open_streams == 1 end)

      # Consumed in Task.async
      task = Task.async(fn -> Enum.to_list(stream) end)
      features = Task.await(task)
      assert length(features) == 5

      # Lease released despite being consumed and checked in by Task PID
      state = :sys.get_state(pool_pid)
      assert Enum.all?(state.channels, fn {_, ch} -> ch.open_streams == 0 end)
      assert map_size(state.leases_by_monitor_ref) == 0
    end)
  end

  test "multiple concurrent streams in same process track leases independently" do
    run_server(StreamingServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_streams: 5})
      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      rect = %Routeguide.Rectangle{lo: %Routeguide.Point{}, hi: %Routeguide.Point{}}
      {:ok, stream1} = Routeguide.RouteGuide.Stub.list_features(channel, rect)
      {:ok, stream2} = Routeguide.RouteGuide.Stub.list_features(channel, rect)

      state = :sys.get_state(pool_pid)
      assert Enum.any?(state.channels, fn {_, ch} -> ch.open_streams == 2 end)
      assert map_size(state.leases_by_monitor_ref) == 2

      # Consuming stream1 releases only 1 lease
      Enum.to_list(stream1)
      state = :sys.get_state(pool_pid)
      assert Enum.any?(state.channels, fn {_, ch} -> ch.open_streams == 1 end)
      assert map_size(state.leases_by_monitor_ref) == 1

      # Consuming stream2 releases the second lease
      Enum.to_list(stream2)
      state = :sys.get_state(pool_pid)
      assert Enum.all?(state.channels, fn {_, ch} -> ch.open_streams == 0 end)
      assert map_size(state.leases_by_monitor_ref) == 0
    end)
  end

  test "client streaming retains lease until recv/2 completes" do
    run_server(StreamingServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_streams: 1})
      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      stream = Routeguide.RouteGuide.Stub.record_route(channel)

      state = :sys.get_state(pool_pid)
      assert Enum.any?(state.channels, fn {_, ch} -> ch.open_streams == 1 end)

      point = %Routeguide.Point{latitude: 1, longitude: 2}
      stream = GRPC.Stub.send_request(stream, point)
      stream = GRPC.Stub.send_request(stream, point)
      stream = GRPC.Stub.end_stream(stream)

      # Still held before recv
      state = :sys.get_state(pool_pid)
      assert Enum.any?(state.channels, fn {_, ch} -> ch.open_streams == 1 end)

      assert {:ok, %Routeguide.RouteSummary{point_count: 2}} = GRPC.Stub.recv(stream)

      # Released after recv
      state = :sys.get_state(pool_pid)
      assert Enum.all?(state.channels, fn {_, ch} -> ch.open_streams == 0 end)
      assert map_size(state.leases_by_monitor_ref) == 0
    end)
  end

  test "client streaming cancel/1 releases pool lease" do
    run_server(StreamingServer, fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_streams: 1})
      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      stream = Routeguide.RouteGuide.Stub.record_route(channel)

      state = :sys.get_state(pool_pid)
      assert Enum.any?(state.channels, fn {_, ch} -> ch.open_streams == 1 end)

      assert %GRPC.Client.Stream{canceled: true} = GRPC.Stub.cancel(stream)

      state = :sys.get_state(pool_pid)
      assert Enum.all?(state.channels, fn {_, ch} -> ch.open_streams == 0 end)
      assert map_size(state.leases_by_monitor_ref) == 0
    end)
  end

  test "overflow connections are reaped and disconnected when returning to idle" do
    run_server(SlowServer, fn port ->
      {:ok, channel} =
        GRPC.Stub.connect("localhost:#{port}", pool: %{size: 1, max_overflow: 1, max_streams: 1})

      pool_ref = channel.pool

      [{pool_pid, _}] =
        Registry.lookup(GRPC.Client.Pool.Registry, {GRPC.Client.Pool.Server, pool_ref})

      client_pid = self()

      task1 =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(client_pid),
            client_msg: :erlang.term_to_binary(:holding_1),
            client_name: "1"
          })
        end)

      assert_receive :holding_1

      task2 =
        Task.async(fn ->
          Helloworld.Greeter.Stub.loop_back(channel, %Helloworld.LoopBackRequest{
            client_pid: :erlang.term_to_binary(client_pid),
            client_msg: :erlang.term_to_binary(:holding_2),
            client_name: "2"
          })
        end)

      assert_receive :holding_2

      # Overflow channel is created -> 2 channels total
      state = :sys.get_state(pool_pid)
      assert map_size(state.channels) == 2

      assert {:ok, _} = Task.await(task1, 2_000)
      assert {:ok, _} = Task.await(task2, 2_000)

      # Once tasks complete and return, excess channels are reaped back to pool_size (1)
      state = :sys.get_state(pool_pid)
      assert map_size(state.channels) == 1
      assert Enum.all?(state.channels, fn {_, ch} -> ch.open_streams == 0 end)
    end)
  end
end
