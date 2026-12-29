defmodule GRPC.Client.Adapters.GunTest do
  use GRPC.Client.DataCase, async: true

  alias GRPC.Client.Adapters.Gun
  alias GRPC.Client.Adapters.Gun.ConnectionProcess

  defmodule Endpoint do
    use GRPC.Endpoint
    run(FeatureServer)
  end

  setup do
    server_credential = build(:credential)

    {:ok, _, port} =
      GRPC.Server.start_endpoint(Endpoint, 0, adapter_opts: [cred: server_credential])

    on_exit(fn ->
      :ok = GRPC.Server.stop_endpoint(Endpoint)
    end)

    %{
      port: port,
      credential: server_credential
    }
  end

  describe "connect/2" do
    test "connects insecurely (default options)", %{port: port, credential: credential} do
      channel = build(:channel, port: port, host: "localhost", cred: credential)

      assert {:ok, result} = Gun.connect(channel, [])
      assert %{conn_pid: conn_pid} = result.adapter_payload
      assert is_pid(conn_pid)
      assert %{channel | adapter_payload: %{conn_pid: conn_pid}} == result
    end

    test "connects insecurely (custom options)", %{port: port, credential: credential} do
      channel = build(:channel, port: port, host: "localhost", cred: credential)

      # Ensure that it works
      assert {:ok, result} = Gun.connect(channel, transport_opts: [ip: :loopback])
      assert %{conn_pid: conn_pid} = result.adapter_payload
      assert is_pid(conn_pid)
      assert %{channel | adapter_payload: %{conn_pid: conn_pid}} == result

      # Ensure that changing one of the options breaks things
      assert {:error, {:down, :badarg}} ==
               Gun.connect(channel, transport_opts: [ip: "256.0.0.0"])
    end

    test "connects securely (default options)", %{port: port, credential: credential} do
      channel =
        build(:channel,
          port: port,
          scheme: "https",
          host: "localhost",
          cred: credential
        )

      assert {:ok, result} = Gun.connect(channel, tls_opts: channel.cred.ssl)
      assert %{conn_pid: conn_pid} = result.adapter_payload
      assert is_pid(conn_pid)
      assert %{channel | adapter_payload: %{conn_pid: conn_pid}} == result
    end

    test "connects securely (custom options)", %{port: port, credential: credential} do
      channel =
        build(:channel,
          port: port,
          scheme: "https",
          host: "localhost",
          cred: credential
        )

      # Ensure that it works
      assert {:ok, result} =
               Gun.connect(channel,
                 transport_opts: [
                   verify: :verify_none,
                   certfile: credential.ssl[:certfile],
                   ip: :loopback
                 ]
               )

      assert %{conn_pid: conn_pid} = result.adapter_payload
      assert is_pid(conn_pid)
      assert %{channel | adapter_payload: %{conn_pid: conn_pid}} == result

      # Ensure that changing one of the options breaks things
      assert {:error, :timeout} ==
               Gun.connect(channel,
                 await_timeout: 100,
                 transport_opts: [
                   certfile: credential.ssl[:certfile] <> "invalidsuffix",
                   verify: :verify_peer,
                   ip: :loopback
                 ]
               )
    end

    test "reuses the connection process for a named channel", %{
      port: port,
      credential: credential
    } do
      channel =
        build(:channel, port: port, host: "localhost", cred: credential, ref: make_ref())

      assert {:ok, %{adapter_payload: %{conn_pid: conn_pid}} = connected} =
               Gun.connect(channel, [])

      on_exit(fn -> Gun.disconnect(connected) end)

      assert {:ok, %{adapter_payload: %{conn_pid: ^conn_pid}}} = Gun.connect(channel, [])

      assert [{^conn_pid, _}] =
               Registry.lookup(
                 GRPC.Client.Registry,
                 {ConnectionProcess, {channel.ref, channel.host, channel.port}}
               )
    end

    test "does not reuse the connection process for an unnamed channel", %{
      port: port,
      credential: credential
    } do
      channel = build(:channel, port: port, host: "localhost", cred: credential)

      assert {:ok, %{adapter_payload: %{conn_pid: first_pid}} = first} = Gun.connect(channel, [])

      assert {:ok, %{adapter_payload: %{conn_pid: second_pid}} = second} =
               Gun.connect(channel, [])

      on_exit(fn ->
        Gun.disconnect(first)
        Gun.disconnect(second)
      end)

      refute first_pid == second_pid
    end

    test "a stalled handshake doesn't delay connects to other hosts", %{
      port: port,
      credential: credential
    } do
      stalled = stalled_tls_channel(credential)
      parent = self()

      spawn_link(fn ->
        send(parent, {:stalled_result, Gun.connect(stalled, await_timeout: 1_000)})
      end)

      # Let the stalled connect reach the TLS handshake
      Process.sleep(100)

      healthy = build(:channel, port: port, host: "localhost", cred: credential)
      {elapsed_us, {:ok, connected}} = :timer.tc(fn -> Gun.connect(healthy, []) end)
      on_exit(fn -> Gun.disconnect(connected) end)

      assert elapsed_us < 500_000
      assert_receive {:stalled_result, {:error, :timeout}}, 2_000
    end

    test "a second caller on a named channel waits for the handshake in progress", %{
      credential: credential
    } do
      stalled = %{stalled_tls_channel(credential) | ref: make_ref()}
      parent = self()
      started_at = System.monotonic_time(:millisecond)

      for _ <- 1..2 do
        spawn_link(fn ->
          send(parent, {:stalled_result, Gun.connect(stalled, await_timeout: 500)})
        end)
      end

      assert_receive {:stalled_result, {:error, :timeout}}, 2_000
      assert_receive {:stalled_result, {:error, :timeout}}, 2_000

      # Both callers share one handshake instead of running one after the other
      assert System.monotonic_time(:millisecond) - started_at < 900

      wait_for_unregistered({ConnectionProcess, {stalled.ref, stalled.host, stalled.port}})
    end
  end

  # The connection process replies to waiters before it stops, and Registry
  # drops the name only after it sees the exit
  defp wait_for_unregistered(key, attempts \\ 100)

  defp wait_for_unregistered(key, 0) do
    flunk(
      "#{inspect(key)} is still registered: #{inspect(Registry.lookup(GRPC.Client.Registry, key))}"
    )
  end

  defp wait_for_unregistered(key, attempts) do
    if Registry.lookup(GRPC.Client.Registry, key) != [] do
      Process.sleep(5)
      wait_for_unregistered(key, attempts - 1)
    end
  end

  # A TCP listener that accepts and never answers, so the TLS handshake stalls
  defp stalled_tls_channel(credential) do
    {:ok, listen_socket} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
    {:ok, port} = :inet.port(listen_socket)

    acceptor =
      spawn(fn ->
        Stream.repeatedly(fn -> :gen_tcp.accept(listen_socket) end)
        |> Enum.take_while(&match?({:ok, _}, &1))
      end)

    on_exit(fn ->
      Process.exit(acceptor, :kill)
      :gen_tcp.close(listen_socket)
    end)

    build(:channel, port: port, host: "127.0.0.1", scheme: "https", cred: credential)
  end

  describe "disconnect/1" do
    test "keeps adapter_payload as a map with conn_pid set to nil", %{
      port: port,
      credential: credential
    } do
      channel = build(:channel, port: port, host: "localhost", cred: credential)

      {:ok, connected} = Gun.connect(channel, [])
      assert %{conn_pid: conn_pid} = connected.adapter_payload
      assert is_pid(conn_pid)

      {:ok, disconnected} = Gun.disconnect(connected)

      assert %{conn_pid: nil} = disconnected.adapter_payload
    end

    test "disconnect is idempotent — calling it twice succeeds", %{
      port: port,
      credential: credential
    } do
      channel = build(:channel, port: port, host: "localhost", cred: credential)

      {:ok, connected} = Gun.connect(channel, [])
      {:ok, disconnected} = Gun.disconnect(connected)
      {:ok, disconnected_again} = Gun.disconnect(disconnected)

      assert %{conn_pid: nil} = disconnected_again.adapter_payload
    end
  end

  describe "retry_fun/2" do
    test "waits about 100 ms for the first attempt, then backs off" do
      assert %{retries: 99, timeout: first} = Gun.retry_fun(100, %{})
      assert first in 80..120

      assert %{retries: 98, timeout: timeout} = Gun.retry_fun(99, %{})
      assert timeout in 1_280..1_920
    end
  end

  describe "transport telemetry" do
    test "reports lifecycle, settings, occupancy, loss, recovery, and stop", %{
      port: port,
      credential: credential
    } do
      for event <- [
            :started,
            :connected,
            :settings,
            :streams,
            :down,
            :stopped
          ] do
        attach_telemetry([:grpc, :client, :transport, event])
      end

      logical_ref = make_ref()

      channel =
        build(:channel,
          ref: logical_ref,
          port: port,
          host: "localhost",
          scheme: "https",
          cred: credential
        )

      assert {:ok, connected} = Gun.connect(channel, [])
      conn_pid = connected.adapter_payload.conn_pid

      assert_receive {:telemetry, [:grpc, :client, :transport, :started],
                      %{generation: 0, active_streams: 0},
                      %{logical_connection_ref: ^logical_ref, transport_ref: ^conn_pid}}

      assert_receive {:telemetry, [:grpc, :client, :transport, :connected], %{generation: 1},
                      %{reconnect: false}}

      gun_pid = :sys.get_state(conn_pid).gun_pid

      assert_receive {:telemetry, [:grpc, :client, :transport, :settings], %{}, _}
      send(conn_pid, {:gun_notify, gun_pid, :settings_changed, %{max_concurrent_streams: 1}})

      assert_receive {:telemetry, [:grpc, :client, :transport, :settings], %{},
                      %{max_concurrent_streams: 1}}

      assert {:ok, %{stream_ref: stream_ref}} =
               ConnectionProcess.open_stream(conn_pid, "/pending", [])

      assert_receive {:telemetry, [:grpc, :client, :transport, :streams], %{active: 1}, _}

      send(conn_pid, {:gun_down, gun_pid, :http2, :econnreset, [stream_ref]})

      assert_receive {:telemetry, [:grpc, :client, :transport, :streams], %{active: 0}, _}

      assert_receive {:telemetry, [:grpc, :client, :transport, :down], %{streams_terminated: 1},
                      _}

      send(conn_pid, {:gun_up, gun_pid, :http2})

      assert_receive {:telemetry, [:grpc, :client, :transport, :connected], %{generation: 2},
                      %{reconnect: true}}

      assert {:ok, %{stream_ref: recovered_stream_ref}} =
               ConnectionProcess.open_stream(conn_pid, "/pending", [])

      assert_receive {:telemetry, [:grpc, :client, :transport, :streams], %{active: 1}, _}
      assert :ok = ConnectionProcess.cancel(conn_pid, recovered_stream_ref)
      assert_receive {:telemetry, [:grpc, :client, :transport, :streams], %{active: 0}, _}

      assert {:ok, _} = Gun.disconnect(connected)

      assert_receive {:telemetry, [:grpc, :client, :transport, :stopped],
                      %{streams_terminated: 0}, _}
    end
  end

  describe "receive_data/2" do
    test "a unary call cancels and cleans up when the peer never returns headers" do
      connected = connect_quiet()
      conn_pid = connected.adapter_payload.conn_pid
      request = %Helloworld.HelloRequest{name: "timeout"}

      task =
        Task.async(fn ->
          Helloworld.Greeter.Stub.say_hello(connected, request, timeout: 500)
        end)

      {stream_ref, response_pid} = wait_for_response_process(conn_pid)
      monitor_ref = Process.monitor(response_pid)

      assert {:error, %GRPC.RPCError{status: status}} = Task.await(task, 1_000)
      assert status == GRPC.Status.deadline_exceeded()
      assert_receive {:DOWN, ^monitor_ref, :process, ^response_pid, :normal}
      refute Map.has_key?(:sys.get_state(conn_pid).response_processes, stream_ref)
    end

    test "cancels and cleans up a stream when response headers time out" do
      connected = connect_quiet()
      conn_pid = connected.adapter_payload.conn_pid

      assert {:ok, %{stream_ref: stream_ref, response_pid: response_pid}} =
               ConnectionProcess.open_stream(conn_pid, "/pending", [])

      monitor_ref = Process.monitor(response_pid)

      stream = %GRPC.Client.Stream{
        channel: connected,
        payload: %{stream_ref: stream_ref, response_pid: response_pid},
        server_stream: false
      }

      assert {:error, %GRPC.RPCError{status: status}} = Gun.receive_data(stream, timeout: 0)
      assert status == GRPC.Status.deadline_exceeded()
      assert_receive {:DOWN, ^monitor_ref, :process, ^response_pid, :normal}
      refute Map.has_key?(:sys.get_state(conn_pid).response_processes, stream_ref)
    end

    test "a finite call deadline cleans up before receive is called" do
      connected = connect_quiet()

      %{stream_ref: stream_ref, response_pid: response_pid} =
        open_pending_stream(connected, System.monotonic_time(:millisecond))

      monitor_ref = Process.monitor(response_pid)

      # The deadline has already passed, so the process may exit before the monitor is set up.
      assert_receive {:DOWN, ^monitor_ref, :process, ^response_pid, reason}
                     when reason in [:normal, :noproc]

      refute Map.has_key?(
               :sys.get_state(connected.adapter_payload.conn_pid).response_processes,
               stream_ref
             )
    end

    test "cancels and cleans up a stream when the response stalls after headers" do
      connected = connect_quiet()

      %{stream: stream, stream_ref: stream_ref, response_pid: response_pid} =
        open_pending_stream(connected)

      monitor_ref = Process.monitor(response_pid)

      send(
        response_pid,
        {:gun_response, self(), stream_ref, :nofin, 200, [{"content-type", "application/grpc"}]}
      )

      assert {:error, %GRPC.RPCError{status: status}} = Gun.receive_data(stream, timeout: 0)
      assert status == GRPC.Status.deadline_exceeded()
      assert_receive {:DOWN, ^monitor_ref, :process, ^response_pid, :normal}

      refute Map.has_key?(
               :sys.get_state(stream.channel.adapter_payload.conn_pid).response_processes,
               stream_ref
             )
    end

    test "repeated timeouts leave no response processes or bookkeeping" do
      connected = connect_quiet()
      conn_pid = connected.adapter_payload.conn_pid

      for _ <- 1..3 do
        %{stream_ref: stream_ref, response_pid: response_pid} =
          open_pending_stream(connected, System.monotonic_time(:millisecond))

        monitor_ref = Process.monitor(response_pid)

        # The deadline has already passed, so the process may exit before the monitor is set up.
        assert_receive {:DOWN, ^monitor_ref, :process, ^response_pid, reason}
                       when reason in [:normal, :noproc]

        refute Map.has_key?(:sys.get_state(conn_pid).response_processes, stream_ref)
      end

      assert :sys.get_state(conn_pid).response_processes == %{}
      assert Process.alive?(conn_pid)
    end

    test "explicit cancellation keeps its existing cleanup behavior" do
      connected = connect_quiet()

      %{stream: stream, stream_ref: stream_ref, response_pid: response_pid} =
        open_pending_stream(connected)

      monitor_ref = Process.monitor(response_pid)
      canceled = GRPC.Stub.cancel(stream)

      assert canceled.canceled
      assert :ok = ConnectionProcess.cancel(connected.adapter_payload.conn_pid, stream_ref)
      assert Process.alive?(connected.adapter_payload.conn_pid)
      assert_receive {:DOWN, ^monitor_ref, :process, ^response_pid, :normal}

      refute Map.has_key?(
               :sys.get_state(connected.adapter_payload.conn_pid).response_processes,
               stream_ref
             )

      assert {:error, %GRPC.RPCError{status: status}} = GRPC.Stub.recv(canceled)
      assert status == GRPC.Status.cancelled()
    end

    test "a trailers-only error preserves repeated values on request" do
      for {format, expected} <- [{true, "b"}, {:lists, ["a", "b"]}] do
        {:ok, pid} = Gun.StreamResponseProcess.start_link()

        send(
          pid,
          {:gun_response, self(), make_ref(), :fin, 200,
           [
             {"content-type", "application/grpc"},
             {"grpc-status", "7"},
             {"x-key", "a"},
             {"x-key", "b"}
           ]}
        )

        stream = %GRPC.Client.Stream{payload: %{response_pid: pid}, server_stream: false}

        assert {:error, %GRPC.RPCError{status: 7}, %GRPC.Client.ErrorMetadata{} = metadata} =
                 Gun.receive_data(stream, return_headers: format, return_error_metadata: true)

        assert metadata.headers == %{}
        assert metadata.trailers["x-key"] == expected
      end
    end

    test "classifies a remote RPC error without changing it" do
      attach_telemetry([:grpc, :client, :rpc, :stop])
      {:ok, response_pid} = GRPC.Client.Adapters.Gun.StreamResponseProcess.start_link()

      send(
        response_pid,
        {:gun_response, self(), make_ref(), :fin, 200,
         [
           {"content-type", "application/grpc"},
           {"grpc-status", "13"},
           {"grpc-message", "remote error"}
         ]}
      )

      stream = %GRPC.Client.Stream{payload: %{response_pid: response_pid}, server_stream: false}

      assert {:error, %GRPC.RPCError{} = error} =
               GRPC.Client.Telemetry.client_span(stream, :request, fn ->
                 Gun.receive_data(stream, timeout: 100)
               end)

      assert error.status == GRPC.Status.internal()

      assert_receive {:telemetry, [:grpc, :client, :rpc, :stop], _measurements,
                      %{failure_stage: :remote, failure_reason: nil}}
    end

    test "maps connection-level gun errors to unavailable RPC errors" do
      {:ok, response_pid} = GRPC.Client.Adapters.Gun.StreamResponseProcess.start_link()

      reason = {:protocol_error, :"The preface was not received in a reasonable amount of time."}
      send(response_pid, {:gun_error, self(), reason})

      stream = %GRPC.Client.Stream{payload: %{response_pid: response_pid}, server_stream: false}
      unavailable = GRPC.Status.unavailable()

      assert {:error, %GRPC.RPCError{status: ^unavailable, message: message}} =
               Gun.receive_data(stream, timeout: 100)

      assert message =~ "connection_error"
      assert message =~ "preface"
    end

    test "cancels stream and drops response process when caller process dies", %{
      port: port,
      credential: credential
    } do
      channel = build(:channel, port: port, host: "localhost", cred: credential)
      {:ok, %{adapter_payload: %{conn_pid: conn_pid}}} = Gun.connect(channel, [])

      parent = self()

      {caller_pid, caller_ref} =
        spawn_monitor(fn ->
          {:ok, %{stream_ref: stream_ref, response_pid: response_pid}} =
            ConnectionProcess.open_stream(conn_pid, "/routeguide.RouteGuide/RouteChat", [])

          send(parent, {:stream_opened, stream_ref, response_pid})
          exit(:boom)
        end)

      assert_receive {:stream_opened, stream_ref, response_pid}
      assert_receive {:DOWN, ^caller_ref, :process, ^caller_pid, :boom}

      state = :sys.get_state(conn_pid)
      refute Map.has_key?(state.response_processes, stream_ref)
      refute Process.alive?(response_pid)
    end
  end

  describe "final response framing" do
    @headers [{"content-type", "application/grpc"}]
    @ok_trailers [{"grpc-status", "0"}]
    @empty_message <<0, 0::32>>

    test "a unary reply needs a message even when trailers report OK" do
      for type <- [:unary, :client_stream] do
        assert {:error, %GRPC.RPCError{status: 12}} =
                 receive_reply(type, [{:gun_response, :fin, @headers ++ @ok_trailers}])

        assert {:error, %GRPC.RPCError{status: 12}} =
                 receive_reply(type, [
                   {:gun_response, :nofin, @headers},
                   {:gun_trailers, @ok_trailers}
                 ])

        assert {:ok, %Helloworld.HelloReply{}} =
                 receive_reply(type, [
                   {:gun_response, :nofin, @headers},
                   {:gun_data, :nofin, @empty_message},
                   {:gun_trailers, @ok_trailers}
                 ])
      end
    end

    test "an empty server stream may end with trailers-only OK" do
      assert {:ok, []} =
               receive_reply(:server_stream, [{:gun_response, :fin, @headers ++ @ok_trailers}])
    end

    test "DATA with END_STREAM is missing status even if initial headers carry one" do
      events = [
        {:gun_response, :nofin, @headers ++ [{"grpc-status", "9"}]},
        {:gun_data, :fin, @empty_message}
      ]

      assert {:error, %GRPC.RPCError{status: 2}} = receive_reply(:unary, events)

      for type <- [:server_stream, :bidirectional_stream] do
        assert {:ok, replies} = receive_reply(type, events)

        assert [ok: %Helloworld.HelloReply{}, error: %GRPC.RPCError{status: 2}] =
                 Enum.to_list(replies)
      end
    end

    test "a truncated prefix or body before OK trailers fails after complete messages" do
      for partial <- [<<0, 0>>, <<0, 2::32, "x">>] do
        assert {:ok, replies} =
                 receive_reply(:server_stream, [
                   {:gun_response, :nofin, @headers},
                   {:gun_data, :nofin, @empty_message <> partial},
                   {:gun_trailers, @ok_trailers}
                 ])

        assert [ok: %Helloworld.HelloReply{}, error: %GRPC.RPCError{status: 13}] =
                 Enum.to_list(replies)
      end
    end

    test "non-OK trailers take precedence over an incomplete message" do
      events = [
        {:gun_response, :nofin, @headers},
        {:gun_data, :nofin, <<0, 5::32, "x">>},
        {:gun_trailers, [{"grpc-status", "7"}]}
      ]

      assert {:ok, replies} = receive_reply(:server_stream, events)
      assert [error: %GRPC.RPCError{status: 7}] = Enum.to_list(replies)
    end

    test "the final DATA frame still enforces unary message size and count" do
      channel = connect_quiet()

      for {data, expected} <- [{<<0, 0xFFFFFFFF::32>>, 8}, {@empty_message <> @empty_message, 12}] do
        %{stream: stream, stream_ref: ref, response_pid: pid} = open_pending_stream(channel)
        send(pid, {:gun_response, self(), ref, :nofin, 200, @headers})
        send(pid, {:gun_data, self(), ref, :fin, data})

        assert {:error, %GRPC.RPCError{status: ^expected}} =
                 Gun.receive_data(%{stream | codec: GRPC.Codec.Proto}, timeout: 1_000)
      end
    end

    test "a dropped connection after a message remains UNAVAILABLE" do
      events = [
        {:gun_response, :nofin, @headers},
        {:gun_data, :nofin, @empty_message},
        {:connection_down, :closed}
      ]

      assert {:error, %GRPC.RPCError{status: 14}} = receive_reply(:unary, events)
      assert {:ok, replies} = receive_reply(:server_stream, events)
      assert [ok: _, error: %GRPC.RPCError{status: 14}] = Enum.to_list(replies)
    end
  end

  defp receive_reply(type, events) do
    {:ok, pid} = Gun.StreamResponseProcess.start_link()
    ref = make_ref()

    Enum.each(events, fn
      {:gun_response, fin, headers} -> send(pid, {:gun_response, self(), ref, fin, 200, headers})
      {:gun_data, fin, data} -> send(pid, {:gun_data, self(), ref, fin, data})
      {:gun_trailers, trailers} -> send(pid, {:gun_trailers, self(), ref, trailers})
      {:connection_down, reason} -> send(pid, {:connection_down, reason})
    end)

    stream =
      build(:client_stream,
        grpc_type: type,
        server_stream: type in [:server_stream, :bidirectional_stream],
        payload: %{response_pid: pid}
      )

    Gun.receive_data(stream, timeout: 1_000)
  end

  defp connect_quiet do
    {:ok, listen_socket} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
    {:ok, port} = :inet.port(listen_socket)
    test_pid = self()

    peer =
      spawn_link(fn ->
        {:ok, socket} = :gen_tcp.accept(listen_socket)
        :ok = :gen_tcp.send(socket, <<0::24, 0x04, 0, 0::32>>)
        :ok = :gen_tcp.send(socket, <<0::24, 0x04, 0x01, 0::32>>)
        send(test_pid, {:peer_ready, self()})

        receive do
          :close -> :gen_tcp.close(socket)
        end
      end)

    channel = build(:channel, port: port, host: "localhost")
    assert {:ok, connected} = Gun.connect(channel, [])
    assert_receive {:peer_ready, ^peer}

    on_exit(fn ->
      Gun.disconnect(connected)
      send(peer, :close)
      :gen_tcp.close(listen_socket)
    end)

    connected
  end

  defp wait_for_response_process(conn_pid, attempts \\ 100)

  defp wait_for_response_process(_conn_pid, 0), do: flunk("request was not dispatched")

  defp wait_for_response_process(conn_pid, attempts) do
    case :sys.get_state(conn_pid).response_processes do
      processes when map_size(processes) == 0 ->
        Process.sleep(1)
        wait_for_response_process(conn_pid, attempts - 1)

      processes ->
        [{stream_ref, %{response_pid: response_pid}}] = Map.to_list(processes)
        {stream_ref, response_pid}
    end
  end

  defp open_pending_stream(connected, deadline \\ :infinity) do
    conn_pid = connected.adapter_payload.conn_pid
    stream = build(:client_stream, channel: connected)
    headers = GRPC.Transport.HTTP2.client_headers_without_reserved(stream, timeout: :infinity)

    assert {:ok, %{stream_ref: stream_ref, response_pid: response_pid}} =
             ConnectionProcess.open_stream(conn_pid, stream.path, headers, deadline)

    %{
      stream: %GRPC.Client.Stream{
        channel: connected,
        payload: %{stream_ref: stream_ref, response_pid: response_pid, deadline: deadline},
        server_stream: false
      },
      stream_ref: stream_ref,
      response_pid: response_pid
    }
  end
end
