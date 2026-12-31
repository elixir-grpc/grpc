defmodule GRPC.Client.ConnectionTest do
  use GRPC.Client.DataCase, async: false

  setup do
    previous_pool = Application.get_env(:grpc, :pool_enabled)
    Application.put_env(:grpc, :pool_enabled, false)
    on_exit(fn -> Application.put_env(:grpc, :pool_enabled, previous_pool) end)
  end

  alias GRPC.Channel
  alias GRPC.Client.Connection

  @peer if Code.ensure_loaded?(:peer), do: :peer, else: GRPC.Test.PeerShim

  defmodule CountingInterceptor do
    def init(opts) do
      if pid = Application.get_env(:grpc, :counting_interceptor_pid) do
        send(pid, :interceptor_init)
      end

      opts
    end
  end

  defmodule NoPickResolver do
    def resolve(_target) do
      {:ok,
       %{
         addresses: [%{address: "127.0.0.1", port: 50051}],
         service_config: %{}
       }}
    end

    def init(_target, _opts) do
      test_pid = Application.fetch_env!(:grpc, __MODULE__)
      lb_table = Enum.find(:ets.all(), &(:ets.info(&1, :owner) == self()))
      true = :ets.delete(lb_table)
      send(test_pid, {:connection_started, self()})
      {:ok, nil}
    end
  end

  # Mirrors what GRPC.Client.Resolver.DNS returns for a dns:// target after
  # the hostname fix: each resolved address keeps the target's hostname.
  defmodule HostnameResolver do
    def resolve(_target) do
      {:ok,
       %{
         addresses: [%{address: "127.0.0.1", port: 50051, hostname: "my-service.local"}],
         service_config: %{}
       }}
    end
  end

  setup do
    %{
      ref: make_ref(),
      ip: "127.0.0.1",
      target: "ipv4:127.0.0.1:50051",
      adapter: GRPC.Test.ClientAdapter
    }
  end

  describe "pick_channel/2" do
    test "returns {:error, :no_connection} when the ref is not registered", %{ref: ref} do
      channel = %Channel{ref: ref}

      assert {:error, :no_connection} = Connection.pick_channel(channel)
    end

    test "returns {:ok, channel} once a connection has published its LB state", %{
      ref: ref,
      target: target,
      adapter: adapter
    } do
      {:ok, channel} = Connection.connect(target, adapter: adapter, name: ref)

      assert {:ok, ^channel} = Connection.pick_channel(%Channel{ref: ref})

      Connection.disconnect(channel)
    end
  end

  describe "connect/2 - failed finalize" do
    test "terminates a newly started child when no channel can be picked", %{
      ref: ref,
      adapter: adapter
    } do
      Application.put_env(:grpc, NoPickResolver, self())
      on_exit(fn -> Application.delete_env(:grpc, NoPickResolver) end)

      assert {:error, :no_connection} =
               Connection.connect("test://connection",
                 adapter: adapter,
                 name: ref,
                 resolver: NoPickResolver
               )

      assert_receive {:connection_started, pid}, 500
      monitor_ref = Process.monitor(pid)
      assert_receive {:DOWN, ^monitor_ref, :process, ^pid, _reason}, 500

      assert_not_supervised([pid])
    end
  end

  describe "connect/2 - already_started branch" do
    test "returns {:ok, channel} when the GenServer for the same ref is already running", %{
      ref: ref,
      ip: ip,
      target: target,
      adapter: adapter
    } do
      {:ok, first_channel} = Connection.connect(target, adapter: adapter, name: ref)
      {:ok, second_channel} = Connection.connect(target, adapter: adapter, name: ref)

      assert first_channel.ref == second_channel.ref
      assert second_channel.host == ip
      assert second_channel.port == 50051

      Connection.disconnect(first_channel)
    end

    test "returns an error when the name is already registered to a different target", %{
      ref: ref,
      target: target,
      adapter: adapter
    } do
      {:ok, channel} = Connection.connect(target, adapter: adapter, name: ref)

      assert {:error, {:already_started_with_different_target, ^target}} =
               Connection.connect("ipv4:127.0.0.1:50052", adapter: adapter, name: ref)

      Connection.disconnect(channel)
    end

    test "returns {:error, :no_connection} when already_started but the persistent_term entry is missing",
         %{ref: ref, target: target, adapter: adapter} do
      {:ok, channel} = Connection.connect(target, adapter: adapter, name: ref)

      key = {Connection, :lb, ref}
      entry = :persistent_term.get(key)
      :persistent_term.erase(key)

      assert {:error, :no_connection} = Connection.connect(target, adapter: adapter, name: ref)

      :persistent_term.put(key, entry)
      Connection.disconnect(channel)
    end
  end

  describe "disconnect/1" do
    test "GenServer process is no longer alive after disconnect", %{
      ref: ref,
      target: target,
      adapter: adapter
    } do
      {:ok, channel} = Connection.connect(target, adapter: adapter, name: ref)

      pid = whereis_name(ref)
      ref_mon = Process.monitor(pid)

      {:ok, _} = Connection.disconnect(channel)

      assert_receive {:DOWN, ^ref_mon, :process, ^pid, _reason}, 500

      assert_not_supervised([pid])
    end

    test "pick_channel returns {:error, :no_connection} after disconnect (persistent_term entry is erased)",
         %{ref: ref, target: target, adapter: adapter} do
      {:ok, channel} = Connection.connect(target, adapter: adapter, name: ref)

      {:ok, _} = Connection.disconnect(channel)

      assert {:error, :no_connection} = Connection.pick_channel(channel)
    end
  end

  describe "LB ETS table lifecycle" do
    test "disconnect/1 exits the GenServer and the ETS table is freed", %{
      ref: ref,
      target: target,
      adapter: adapter
    } do
      {:ok, channel} =
        Connection.connect(target, adapter: adapter, name: ref, lb_policy: :round_robin)

      tid = lb_tid(ref)
      assert :ets.info(tid) != :undefined

      pid = whereis_name(ref)
      ref_mon = Process.monitor(pid)

      {:ok, _} = Connection.disconnect(channel)

      assert_receive {:DOWN, ^ref_mon, :process, ^pid, _reason}, 500

      assert :ets.info(tid) == :undefined
    end

    test "terminate/2 frees the ETS table when the process is killed", %{
      ref: ref,
      target: target,
      adapter: adapter
    } do
      {:ok, _channel} =
        Connection.connect(target, adapter: adapter, name: ref, lb_policy: :round_robin)

      tid = lb_tid(ref)
      pid = whereis_name(ref)
      ref_mon = Process.monitor(pid)

      GenServer.stop(pid, :shutdown)
      assert_receive {:DOWN, ^ref_mon, :process, ^pid, :shutdown}, 500

      assert :ets.info(tid) == :undefined
    end
  end

  describe "pick_channel/2 races with disconnect/1" do
    test "many concurrent picks complete without crashing while disconnect runs", %{
      ref: ref,
      target: target,
      adapter: adapter
    } do
      {:ok, channel} =
        Connection.connect(target, adapter: adapter, name: ref, lb_policy: :round_robin)

      parent = self()
      picker_count = 50
      picks_per_proc = 100

      pickers =
        for i <- 1..picker_count do
          spawn_link(fn ->
            results =
              for _ <- 1..picks_per_proc do
                Connection.pick_channel(channel)
              end

            send(parent, {:done, i, results})
          end)
        end

      Process.sleep(2)
      {:ok, _} = Connection.disconnect(channel)

      for _ <- 1..picker_count do
        assert_receive {:done, _, results}, 2_000

        for r <- results do
          assert match?({:ok, %Channel{}}, r) or r == {:error, :no_connection}
        end
      end

      for pid <- pickers do
        refute Process.alive?(pid)
      end
    end
  end

  describe "resource leaks over repeated connect/disconnect" do
    test "50 binary-heavy cycles leave supervisor memory bounded after garbage collection", %{
      target: target,
      adapter: adapter
    } do
      supervisor = Process.whereis(GRPC.Client.Supervisor)
      :erlang.garbage_collect(supervisor)
      {:memory, before_memory} = Process.info(supervisor, :memory)

      pids =
        for cycle <- 1..50 do
          ref = make_ref()
          header = {"x-test-data", :binary.copy(<<cycle>>, 100_000)}

          {:ok, channel} =
            Connection.connect(target, adapter: adapter, name: ref, headers: [header])

          pid = whereis_name(ref)
          {:ok, _} = Connection.disconnect(channel)
          pid
        end

      assert_not_supervised(pids)

      :erlang.garbage_collect(supervisor)
      {:memory, after_memory} = Process.info(supervisor, :memory)

      # Residual heap after one GC is typically tens of KB; real header leaks are MBs.
      assert after_memory <= before_memory + 250_000,
             "supervisor memory grew: before=#{before_memory} after=#{after_memory}"
    end

    test "100 cycles leave persistent_term clean and no per-LB tables leak", %{
      target: target,
      adapter: adapter
    } do
      before_table_count = length(:ets.all())
      before_pt_count = connection_pt_count()

      for _ <- 1..100 do
        ref = make_ref()
        {:ok, channel} = Connection.connect(target, adapter: adapter, name: ref)
        {:ok, _} = Connection.disconnect(channel)
      end

      after_pt_count = connection_pt_count()
      after_table_count = length(:ets.all())

      assert after_pt_count == before_pt_count,
             "persistent_term leaked: before=#{before_pt_count} after=#{after_pt_count}"

      assert after_table_count - before_table_count <= 5,
             "ETS tables leaked: before=#{before_table_count} after=#{after_table_count}"
    end
  end

  describe "connect/2 - fail-fast contract" do
    test "returns the dial error and tears the process down when the backend is unreachable", %{
      ref: ref
    } do
      attach_telemetry([:grpc, :client, :connection, :disconnected])

      assert {:error, :connection_refused} =
               Connection.connect("ipv4:127.0.0.1:50051",
                 adapter: GRPC.Test.FailingClientAdapter,
                 adapter_opts: [failing_hosts: ["127.0.0.1"]],
                 name: ref
               )

      assert_receive {:telemetry, [:grpc, :client, :connection, :disconnected], _,
                      %{name: ^ref, reason: :shutdown, pid: pid}},
                     1_000

      mon = Process.monitor(pid)
      assert_receive {:DOWN, ^mon, :process, ^pid, _reason}, 1_000
    end

    test "raises in the caller on invalid options" do
      assert_raise ArgumentError, fn ->
        Connection.connect("ipv4:127.0.0.1:50051",
          adapter: GRPC.Test.ClientAdapter,
          adapter_opts: :not_a_list
        )
      end
    end

    test "raises in the caller on invalid adapter-specific options" do
      assert_raise ArgumentError, ~r/:retry must be a non-negative integer or :infinity/, fn ->
        Connection.connect("ipv4:127.0.0.1:50051",
          adapter: GRPC.Client.Adapters.Mint,
          adapter_opts: [retry: -1]
        )
      end
    end

    test "interceptor init/1 runs once per connect", %{
      ref: ref,
      target: target,
      adapter: adapter
    } do
      Application.put_env(:grpc, :counting_interceptor_pid, self())
      on_exit(fn -> Application.delete_env(:grpc, :counting_interceptor_pid) end)

      {:ok, channel} =
        Connection.connect(target,
          adapter: adapter,
          name: ref,
          interceptors: [CountingInterceptor]
        )

      assert_receive :interceptor_init
      refute_received :interceptor_init

      Connection.disconnect(channel)
    end
  end

  describe "connect/2 - hostname from the resolver" do
    test "carries the dns:// hostname onto the channel for TLS SNI", %{ref: ref} do
      resolver = HostnameResolver

      {:ok, channel} =
        Connection.connect("dns://my-service.local:50051",
          adapter: GRPC.Test.ClientAdapter,
          name: ref,
          resolver: resolver
        )

      assert channel.host == "127.0.0.1"
      assert channel.hostname == "my-service.local"

      Connection.disconnect(channel)
    end
  end

  describe "connect/2 - distributed named channels" do
    test "a remote Mint reader can time out, exit, and be replaced without losing replies" do
      alias GRPC.Client.Adapters.Mint.StreamResponseProcess
      {owner, reader} = mint_peers()
      {pid, _} = mint_response(owner, :server_stream)
      timed = StreamResponseProcess.build_stream(pid, true, 10)
      assert [error: :deadline_exceeded] = @peer.call(reader, Enum, :to_list, [timed])

      expired = {:deadline, System.monotonic_time(:millisecond) - 1}
      expired_read = StreamResponseProcess.build_stream(pid, true, expired)
      assert [error: :deadline_exceeded] = @peer.call(reader, Enum, :to_list, [expired_read])

      replies = StreamResponseProcess.build_stream(pid, true, :infinity)
      waiting = @peer.call(reader, :erlang, :spawn, [Enum, :to_list, [replies]])
      assert_reader_monitors(owner, pid, [{:process, waiting}])
      @peer.call(reader, Process, :exit, [waiting, :kill])
      assert_reader_monitors(owner, pid, [])

      :ok =
        @peer.call(owner, StreamResponseProcess, :consume, [pid, :headers, [{"grpc-status", "0"}]])

      :ok = @peer.call(owner, StreamResponseProcess, :done, [pid])
      assert [headers: %{"grpc-status" => "0"}] = @peer.call(reader, Enum, :to_list, [replies])
      refute @peer.call(owner, Process, :alive?, [pid])
    end

    test "Mint streams can be opened on one node and enumerated on another" do
      alias GRPC.Client.Adapters.Mint.StreamResponseProcess
      {owner, reader} = mint_peers()

      for type <- [:server_stream, :bidirectional_stream] do
        {pid, stream} = mint_response(owner, type)

        :ok =
          @peer.call(owner, StreamResponseProcess, :consume, [
            pid,
            :headers,
            [{"content-type", "application/grpc"}]
          ])

        {:ok, replies} = @peer.call(owner, GRPC.Stub, :recv, [stream])
        reply = build(:hello_reply_rpc)
        message = Protobuf.encode(reply)
        frame = <<0, byte_size(message)::32, message::binary>>
        :ok = @peer.call(owner, StreamResponseProcess, :consume, [pid, :data, frame])
        error = GRPC.RPCError.exception(:unavailable, "lost")
        :ok = @peer.call(owner, StreamResponseProcess, :consume, [pid, :error, error])
        assert [ok: ^reply, error: ^error] = @peer.call(reader, Enum, :to_list, [replies])
      end
    end

    test "named Gun channels own independent local transports across connected nodes" do
      {:ok, _, port} = GRPC.Server.start(FeatureServer, 0)

      on_exit(fn ->
        :ok = GRPC.Server.stop(FeatureServer)
      end)

      {peer1, node1} = start_peer()
      {peer2, node2} = start_peer()

      on_exit(fn ->
        stop_peer(peer1)
        stop_peer(peer2)
      end)

      assert :pong == @peer.call(peer1, :net_adm, :ping, [node2])
      assert :pong == @peer.call(peer2, :net_adm, :ping, [node1])
      assert :ok == @peer.call(peer1, :global, :sync, [])
      assert :ok == @peer.call(peer2, :global, :sync, [])

      target = "ipv4:127.0.0.1:#{port}"
      ref = :shared_channel

      assert {:ok, %Channel{ref: ^ref} = channel1} =
               @peer.call(peer1, Connection, :connect, [target, [name: ref]])

      assert {:ok, %Channel{ref: ^ref} = channel2} =
               @peer.call(peer2, Connection, :connect, [target, [name: ref]])

      assert {:ok, %Channel{adapter_payload: %{conn_pid: pid1}}} =
               @peer.call(peer1, Connection, :pick_channel, [channel1])

      assert {:ok, %Channel{adapter_payload: %{conn_pid: pid2}}} =
               @peer.call(peer2, Connection, :pick_channel, [channel2])

      assert node(pid1) == node1
      assert node(pid2) == node2
      refute pid1 == pid2

      point = %Routeguide.Point{latitude: 1, longitude: 2}
      expected = %Routeguide.Feature{location: point, name: "1,2"}

      assert {:ok, ^expected} =
               @peer.call(peer1, Routeguide.RouteGuide.Stub, :get_feature, [channel1, point])

      assert {:ok, ^expected} =
               @peer.call(peer2, Routeguide.RouteGuide.Stub, :get_feature, [channel2, point])

      remote_channel = %Channel{ref: make_ref(), adapter_payload: %{conn_pid: pid1}}

      assert {:error, %GRPC.RPCError{status: status}} =
               Routeguide.RouteGuide.Stub.get_feature(remote_channel, point)

      assert status == GRPC.Status.unavailable()

      assert {:ok, %Channel{}} = @peer.call(peer1, Connection, :disconnect, [channel1])

      assert {:ok, ^expected} =
               @peer.call(peer2, Routeguide.RouteGuide.Stub, :get_feature, [channel2, point])
    end
  end

  defp supervisor_child_pids do
    for {_, pid, _, _} <- DynamicSupervisor.which_children(GRPC.Client.Supervisor), do: pid
  end

  # Only the children this test started are checked: processes left over by
  # other tests can start or restart their own children under the same
  # supervisor at any time. The supervisor can also still list a child for a
  # moment after the test sees it go down, so this waits for it to catch up.
  defp assert_not_supervised(pids, timeout \\ 1_000) do
    deadline = System.monotonic_time(:millisecond) + timeout
    wait_until_not_supervised(pids, deadline)
  end

  defp wait_until_not_supervised(pids, deadline) do
    case Enum.filter(supervisor_child_pids(), &(&1 in pids)) do
      [] ->
        :ok

      still_supervised ->
        if System.monotonic_time(:millisecond) < deadline do
          Process.sleep(10)
          wait_until_not_supervised(pids, deadline)
        else
          flunk("still supervised: #{inspect(still_supervised)}")
        end
    end
  end

  defp connection_pt_count do
    Enum.count(:persistent_term.get(), &match?({{Connection, _, _}, _}, &1))
  end

  defp lb_tid(ref) do
    pid = whereis_name(ref)
    %{lb_state: %{tid: tid}} = :sys.get_state(pid)
    tid
  end

  defp mint_peers do
    {owner, owner_node} = start_peer()
    on_exit(fn -> stop_peer(owner) end)
    {reader, _} = start_peer()
    on_exit(fn -> stop_peer(reader) end)
    assert :pong == @peer.call(reader, :net_adm, :ping, [owner_node])
    {owner, reader}
  end

  defp mint_response(owner, type) do
    alias GRPC.Client.Adapters.Mint.StreamResponseProcess
    flag = if type == :bidirectional_stream, do: @peer.call(owner, :atomics, :new, [1, []])
    stream = build(:client_stream, grpc_type: type, cancel_flag: flag)

    {:ok, pid} =
      @peer.call(owner, :gen_statem, :start, [StreamResponseProcess, {stream, true, nil}, []])

    payload = %{stream_response_pid: pid, response: {:ok, %{request_ref: make_ref()}}}
    {pid, %{stream | payload: payload}}
  end

  defp assert_reader_monitors(peer, pid, expected) do
    deadline = System.monotonic_time(:millisecond) + 2_000
    wait_for_monitors(peer, pid, expected, deadline)
  end

  defp wait_for_monitors(peer, pid, expected, deadline) do
    {:monitors, monitors} = @peer.call(peer, Process, :info, [pid, :monitors])

    if monitors != expected and System.monotonic_time(:millisecond) < deadline do
      wait_for_monitors(peer, pid, expected, deadline)
    else
      assert monitors == expected
    end
  end

  defp start_peer do
    {:ok, peer, node} =
      @peer.start_link(%{
        name: @peer.random_name(~c"grpcpeer"),
        longnames: true,
        host: ~c"127.0.0.1",
        connection: :standard_io,
        args: [~c"-setcookie", ~c"grpcpeer"]
      })

    :ok = @peer.call(peer, :code, :add_paths, [:code.get_path()])
    {:ok, _apps} = @peer.call(peer, Application, :ensure_all_started, [:grpc])

    {peer, node}
  end

  defp stop_peer(peer) do
    @peer.stop(peer)
  catch
    :exit, _reason ->
      :ok
  end

  defp whereis_name(ref) do
    case Registry.lookup(GRPC.Client.Registry, {Connection, ref}) do
      [{pid, _value}] -> pid
      [] -> nil
    end
  end
end
