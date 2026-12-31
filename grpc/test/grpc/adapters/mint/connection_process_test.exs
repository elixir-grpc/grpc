defmodule GRPC.Client.Adapters.Mint.ConnectionProcessTest do
  use GRPC.Client.DataCase, async: true
  alias GRPC.Client.Adapters.Mint.ConnectionProcess
  alias GRPC.Client.Adapters.Mint.StreamResponseProcess

  import ExUnit.CaptureLog

  # Unique Ranch listener names so this module can run async without racing
  # other suites that still start the shared FeatureServer module directly.
  defmodule Endpoint do
    use GRPC.Endpoint
    run(FeatureServer)
  end

  defmodule ReconnectExhaustedEndpoint do
    use GRPC.Endpoint
    run(FeatureServer)
  end

  defmodule ReconnectUnavailableEndpoint do
    use GRPC.Endpoint
    run(FeatureServer)
  end

  setup_all do
    {:ok, _, port} = GRPC.Server.start_endpoint(Endpoint, 0)

    on_exit(fn ->
      :ok = GRPC.Server.stop_endpoint(Endpoint)
    end)

    %{port: port}
  end

  describe "start_link/4" do
    test "non-successful connection stops the connection process without exiting it's caller" do
      Process.flag(:trap_exit, true)

      logs =
        capture_log(fn ->
          assert {:error, %Mint.TransportError{reason: :econnrefused}} ==
                   ConnectionProcess.start_link(:http, "localhost", 12345, [])
        end)

      assert logs =~ "unable to establish a connection"
    end

    test "connects insecurely (default options)", %{port: port} do
      {:ok, pid} = ConnectionProcess.start_link(:http, "localhost", port, [])
      assert Process.alive?(pid)
    end
  end

  describe "disconnect/1" do
    test "stop the process when disconnecting", %{port: port} do
      {:ok, pid} = ConnectionProcess.start_link(:http, "localhost", port, [])
      ref = Process.monitor(pid)
      assert :ok == ConnectionProcess.disconnect(pid)
      assert_receive {:DOWN, ^ref, :process, ^pid, :normal}, 1_000
    end

    test "returns :ok when the process is already dead", %{port: port} do
      {:ok, pid} = ConnectionProcess.start_link(:http, "localhost", port, [])
      ref = Process.monitor(pid)
      :ok = ConnectionProcess.disconnect(pid)
      assert_receive {:DOWN, ^ref, :process, ^pid, :normal}, 1_000

      assert :ok == ConnectionProcess.disconnect(pid)
    end

    test "close the connection when disconnect", %{port: port} do
      {:ok, pid} = ConnectionProcess.start_link(:http, "localhost", port, [])
      {:open, state} = :sys.get_state(pid)

      tag = make_ref()

      assert {:stop, :normal, new_state} =
               ConnectionProcess.handle_event({:call, {self(), tag}}, :disconnect, :open, state)

      assert_received {^tag, :ok}
      refute Mint.HTTP.open?(new_state.conn)
    end
  end

  describe "transport telemetry" do
    test "reports initial lifecycle, occupancy, and explicit stop", %{port: port} do
      for event <- [:started, :connected, :settings, :streams, :stopped] do
        attach_telemetry([:grpc, :client, :transport, event])
      end

      logical_ref = make_ref()

      metadata = %{
        logical_connection_ref: logical_ref,
        target: {"127.0.0.1", port},
        adapter: GRPC.Client.Adapters.Mint
      }

      {:ok, pid} =
        ConnectionProcess.start_link(:http, "127.0.0.1", port,
          protocols: [:http2],
          grpc_transport_metadata: metadata
        )

      assert_receive {:telemetry, [:grpc, :client, :transport, :started],
                      %{generation: 0, active_streams: 0},
                      %{logical_connection_ref: ^logical_ref, transport_ref: ^pid}}

      assert_receive {:telemetry, [:grpc, :client, :transport, :connected], %{generation: 1},
                      %{reconnect: false}}

      assert_receive {:telemetry, [:grpc, :client, :transport, :settings], %{},
                      %{max_concurrent_streams: :unknown}},
                     1_000

      {:ok, response_pid} = StreamResponseProcess.start_link(build(:client_stream), false, nil)

      {:ok, %{request_ref: request_ref}} =
        ConnectionProcess.request(
          pid,
          "POST",
          "/pending",
          [],
          :stream,
          response_pid,
          GRPC.Codec.Proto
        )

      assert_receive {:telemetry, [:grpc, :client, :transport, :streams], %{active: 1}, _}
      assert :ok = ConnectionProcess.cancel(pid, request_ref, 5_000)
      assert_receive {:telemetry, [:grpc, :client, :transport, :streams], %{active: 0}, _}

      assert :ok = ConnectionProcess.disconnect(pid)

      assert_receive {:telemetry, [:grpc, :client, :transport, :stopped],
                      %{streams_terminated: 0}, _},
                     1_000
    end

    test "bounds a reliably known connection failure stage" do
      Process.flag(:trap_exit, true)
      attach_telemetry([:grpc, :client, :transport, :connect_error])

      assert {:error, %Mint.TransportError{reason: :econnrefused}} =
               ConnectionProcess.start_link(:http, "127.0.0.1", 1,
                 grpc_transport_metadata: %{
                   logical_connection_ref: make_ref(),
                   target: {"127.0.0.1", 1},
                   adapter: GRPC.Client.Adapters.Mint
                 }
               )

      assert_receive {:telemetry, [:grpc, :client, :transport, :connect_error], %{},
                      %{stage: :tcp, reason: %Mint.TransportError{reason: :econnrefused}}}
    end
  end

  describe "request - :stream" do
    setup :valid_connection

    test "start stream request and put empty state for ref", %{
      request: {method, path, headers},
      state: state
    } do
      request = {:request, method, path, headers, :stream, {self(), GRPC.Codec.Proto}}
      response = ConnectionProcess.handle_event({:call, nil}, request, :open, state)

      assert {:keep_state, new_state, [{:reply, _, {:ok, %{request_ref: request_ref}}}]} =
               response

      assert is_reference(request_ref)

      req_state = new_state.requests[request_ref]
      assert req_state.stream_response_pid == self()
      assert req_state.done == false
      assert req_state.response == %{}
      assert is_reference(req_state.monitor_ref)

      assert state.conn != new_state.conn
    end

    test "returns error when connection is closed", %{
      request: {method, path, headers},
      state: state
    } do
      {:ok, conn} = Mint.HTTP.close(state.conn)
      request = {:request, method, path, headers, :stream, {self(), GRPC.Codec.Proto}}

      response =
        ConnectionProcess.handle_event({:call, nil}, request, :backoff, %{state | conn: conn})

      assert {:keep_state, new_state, [{:reply, _, {:error, error}}]} = response
      assert state.conn != new_state.conn

      assert %GRPC.RPCError{
               status: GRPC.Status.unavailable(),
               message: "the connection is closed"
             } == error
    end

    test "returns error response when mint returns an error when starting stream request", %{
      request: {method, path, headers},
      state: state
    } do
      # Simulates the server closing the connection before we update the state
      {:ok, _conn} = Mint.HTTP.close(state.conn)

      request = {:request, method, path, headers, :stream, {self(), GRPC.Codec.Proto}}
      response = ConnectionProcess.handle_event({:call, nil}, request, :open, state)

      assert {:keep_state, new_state,
              [{:reply, _, {:error, error}}, {:next_event, :internal, :check_connection_status}]} =
               response

      refute Mint.HTTP.open?(new_state.conn)
      assert %Mint.TransportError{__exception__: true, reason: :closed} == error
    end
  end

  describe "request - payload" do
    setup :valid_connection

    test "start stream request, enqueue payload to be process and continue", %{
      request: {method, path, headers},
      state: state
    } do
      body = <<1, 2, 3>>
      request = {:request, method, path, headers, body, {self(), GRPC.Codec.Proto}}
      response = ConnectionProcess.handle_event({:call, nil}, request, :open, state)

      assert {:keep_state, new_state,
              [
                {:reply, _, {:ok, %{request_ref: request_ref}}},
                {:next_event, :internal, :process_request_stream_queue}
              ]} = response

      assert is_reference(request_ref)

      req_state = new_state.requests[request_ref]
      assert req_state.stream_response_pid == self()
      assert req_state.done == false
      assert req_state.response == %{}
      assert is_reference(req_state.monitor_ref)

      assert {[{request_ref, body, nil}], []} == new_state.request_stream_queue
      assert state.conn != new_state.conn
    end

    test "returns error response when connection is closed", %{
      request: {method, path, headers},
      state: state
    } do
      {:ok, conn} = Mint.HTTP.close(state.conn)
      body = <<1, 2, 3>>
      request = {:request, method, path, headers, body, {self(), GRPC.Codec.Proto}}

      response =
        ConnectionProcess.handle_event({:call, nil}, request, :backoff, %{state | conn: conn})

      assert {:keep_state, new_state, [{:reply, _, {:error, error}}]} = response
      assert state.conn != new_state.conn

      assert %GRPC.RPCError{
               status: GRPC.Status.unavailable(),
               message: "the connection is closed"
             } == error
    end

    test "returns error response when mint returns an error when starting stream request", %{
      request: {method, path, headers},
      state: state
    } do
      body = <<1, 2, 3>>
      request = {:request, method, path, headers, body, {self(), GRPC.Codec.Proto}}

      # Simulates the server closing the connection before we update the state
      {:ok, _conn} = Mint.HTTP.close(state.conn)

      response = ConnectionProcess.handle_event({:call, nil}, request, :open, state)

      assert {:keep_state, _new_state,
              [{:reply, _, {:error, error}}, {:next_event, :internal, :check_connection_status}]} =
               response

      assert %Mint.TransportError{reason: :closed} == error
    end
  end

  describe "stream_body" do
    setup :quiet_connection
    setup :valid_stream_request

    test "reply with :ok when stream :eof is successful", %{
      request_ref: request_ref,
      state: state
    } do
      response =
        ConnectionProcess.handle_event(
          {:call, nil},
          {:stream_body, request_ref, :eof},
          :open,
          state
        )

      assert {:keep_state, new_state, [{:reply, _, :ok}]} = response
      assert new_state.conn != state.conn
    end

    test "reply with error when stream :eof is errors", %{request_ref: request_ref, state: state} do
      # Simulates the server closing the connection before we update the state
      {:ok, _conn} = Mint.HTTP.close(state.conn)

      response =
        ConnectionProcess.handle_event(
          {:call, nil},
          {:stream_body, request_ref, :eof},
          :open,
          state
        )

      assert {:keep_state, _new_state,
              [{:reply, _, {:error, error}}, {:next_event, :internal, :check_connection_status}]} =
               response

      assert %Mint.TransportError{__exception__: true, reason: :closed} == error
    end

    test "continue to process payload stream", %{request_ref: request_ref, state: state} do
      response =
        ConnectionProcess.handle_event(
          {:call, self()},
          {:stream_body, request_ref, <<1, 2, 3>>},
          :open,
          state
        )

      assert {:keep_state, new_state, [{:next_event, :internal, :process_request_stream_queue}]} =
               response

      assert {[{request_ref, <<1, 2, 3>>, self()}], []} == new_state.request_stream_queue
      assert new_state.conn == state.conn
    end
  end

  describe "cancel_request" do
    setup :quiet_connection
    setup :valid_stream_request
    setup :valid_stream_response

    test "ends a reply in progress with CANCELLED, not a missing status", %{
      request_ref: request_ref,
      state: state
    } do
      response_pid = state.requests[request_ref].stream_response_pid
      content_type = [{"content-type", "application/grpc"}]
      :ok = StreamResponseProcess.consume(response_pid, :headers, content_type)

      assert {:keep_state, _state, [{:reply, _, :ok}]} =
               ConnectionProcess.handle_event(
                 {:call, nil},
                 {:cancel_request, request_ref},
                 :open,
                 state
               )

      replies =
        response_pid |> StreamResponseProcess.build_stream(true, 1_000) |> Enum.to_list()

      assert [headers: _, error: %GRPC.RPCError{status: 1}] = replies
    end

    test "cancel before headers removes the request and reports CANCELLED", %{
      request_ref: ref,
      stream_response_pid: pid,
      state: state
    } do
      assert {:keep_state, state, [{:reply, _, :ok}]} =
               ConnectionProcess.handle_event({:call, nil}, {:cancel_request, ref}, :open, state)

      assert state.requests == %{}

      assert [error: %GRPC.RPCError{status: 1}] =
               pid |> StreamResponseProcess.build_stream(true, 1_000) |> Enum.to_list()
    end

    test "replies :ok and pops the ref when the stream response process is dead",
         %{
           request_ref: request_ref,
           stream_response_pid: response_pid,
           state: state
         } do
      Process.unlink(response_pid)
      monitor = Process.monitor(response_pid)
      Process.exit(response_pid, :kill)
      assert_receive {:DOWN, ^monitor, :process, ^response_pid, :killed}

      response =
        ConnectionProcess.handle_event({:call, nil}, {:cancel_request, request_ref}, :open, state)

      assert {:keep_state, new_state, [{:reply, _, :ok}]} = response
      assert %{} == new_state.requests
    end

    test "is a no-op on state.requests when the ref was already popped",
         %{request_ref: request_ref, state: state} do
      {_ref, state_without_ref} = pop_in(state.requests[request_ref])
      assert %{} == state_without_ref.requests

      response =
        ConnectionProcess.handle_event(
          {:call, nil},
          {:cancel_request, request_ref},
          :open,
          state_without_ref
        )

      assert {:keep_state, new_state, [{:reply, _, _reply}]} = response
      assert %{} == new_state.requests
    end
  end

  defmodule FailedTransport do
    def send(_socket, _bytes), do: {:error, %Mint.TransportError{reason: :eio}}
    def close(socket), do: :gen_tcp.close(socket)
  end

  describe "failed send followed by a failed reset" do
    setup :quiet_connection
    setup :valid_stream_request

    for size <- [1, 100_000] do
      test "retires the connection after a #{size} byte send", %{
        state: state,
        request_ref: ref,
        stream_response_pid: pid
      } do
        state = %{state | conn: %{state.conn | transport: FailedTransport}}
        body = :binary.copy(<<1>>, unquote(size))

        {:keep_state, state, _} =
          ConnectionProcess.handle_event({:call, nil}, {:stream_body, ref, body}, :open, state)

        assert {:keep_state, state, [{:next_event, :internal, :check_connection_status}]} =
                 ConnectionProcess.handle_event(
                   :internal,
                   :process_request_stream_queue,
                   :open,
                   state
                 )

        refute Mint.HTTP.open?(state.conn)
        assert state.requests == %{}

        assert {:stop, :normal, _} =
                 ConnectionProcess.handle_event(:internal, :check_connection_status, :open, state)

        assert [error: %Mint.TransportError{reason: :eio}] =
                 pid |> StreamResponseProcess.build_stream(true, 1_000) |> Enum.to_list()
      end
    end
  end

  describe ":process_stream_queue" do
    setup :quiet_connection
    setup :valid_stream_request
    setup :valid_stream_response

    test "do nothing when there is no window_size in the connection", %{
      request_ref: request_ref,
      state: state
    } do
      # hacky to simulate a window size of zero since this is usually updated with the requests interaction
      state = %{state | conn: %{state.conn | send_window_size: 0}}
      # enqueue the payload onto the request queue
      {_, state, _} =
        ConnectionProcess.handle_event(
          {:call, self()},
          {:stream_body, request_ref, <<1, 2, 3>>},
          :open,
          state
        )

      assert {:keep_state, new_state} =
               ConnectionProcess.handle_event(
                 :internal,
                 :process_request_stream_queue,
                 :open,
                 state
               )

      assert new_state == state
    end

    test "(body_size > window_size) chunk payload stream what is possible and enqueue the rest at the begining of the queue to give priority to the current request",
         %{request_ref: request_ref, state: state} do
      # hacky to simulate a window size of 2 bytes since this is usually updated with the requests interaction
      state = %{state | conn: %{state.conn | send_window_size: 2}}
      # enqueue the payload onto the request queue. Add to items to the queue,
      # this way we can check is the rest is of the payload goes to the first position to the queue
      {_, state, _} =
        ConnectionProcess.handle_event(
          {:call, self()},
          {:stream_body, request_ref, <<1, 2, 3>>},
          :open,
          state
        )

      {_, state, _} =
        ConnectionProcess.handle_event(
          {:call, self()},
          {:stream_body, request_ref, <<4, 5, 6>>},
          :open,
          state
        )

      assert {:keep_state, new_state} =
               ConnectionProcess.handle_event(
                 :internal,
                 :process_request_stream_queue,
                 :open,
                 state
               )

      # mint update window_size for us.
      # This is how we check if the body was streamed
      assert new_state.conn.send_window_size == 0
      assert {{:value, head_of_queue}, queue} = :queue.out(new_state.request_stream_queue)
      assert {{:value, rest}, {[], []}} = :queue.out(queue)

      # <<1, 2, 3>> got enqueue first, we streamed 2 bytes, now we have only one left <<3>>
      assert {request_ref, <<3>>, self()} == head_of_queue

      # Next to be processed is <<4, 5, 6>>
      assert {request_ref, <<4, 5, 6>>, self()} == rest
    end

    test "(window_size >= body_size) stream bod, send end_stream message and reply caller process (when process ref is present)",
         %{request_ref: request_ref, state: state} do
      {_, state, _} =
        ConnectionProcess.handle_event(
          {:call, {self(), :tag}},
          {:stream_body, request_ref, <<1, 2, 3>>},
          :open,
          state
        )

      assert {:keep_state, _new_state, []} =
               ConnectionProcess.handle_event(
                 :internal,
                 :process_request_stream_queue,
                 :open,
                 state
               )

      assert_receive {:tag, :ok}, 500
    end

    test "(window_size >= body_size) stream body, send end_stream message and don't reply caller process (when precess ref is nil)",
         %{request_ref: request_ref, state: state} do
      {_, state, _} =
        ConnectionProcess.handle_event(
          {:call, nil},
          {:stream_body, request_ref, <<1, 2, 3>>},
          :open,
          state
        )

      assert {:keep_state, _new_state, []} =
               ConnectionProcess.handle_event(
                 :internal,
                 :process_request_stream_queue,
                 :open,
                 state
               )

      refute_received {:tag, :ok}
    end

    test "(window_size >= body_size) stream body, send end_stream message and check request_queue when queue is not empty",
         %{request_ref: request_ref, state: state} do
      {_, state, _} =
        ConnectionProcess.handle_event(
          {:call, {self(), :tag}},
          {:stream_body, request_ref, <<1, 2, 3>>},
          :open,
          state
        )

      {_, state, _} =
        ConnectionProcess.handle_event(
          {:call, {self(), :tag}},
          {:stream_body, request_ref, <<4, 5, 6>>},
          :open,
          state
        )

      assert {:keep_state, _new_state, [{:next_event, :internal, :process_request_stream_queue}]} =
               ConnectionProcess.handle_event(
                 :internal,
                 :process_request_stream_queue,
                 :open,
                 state
               )

      assert_receive {:tag, :ok}, 500
    end

    test "send error to the caller process when server return an error and there is a process ref",
         %{request_ref: request_ref, state: state} do
      # Simulates the server closing the connection before we update the state
      {:ok, _conn} = Mint.HTTP.close(state.conn)

      {_, state, _} =
        ConnectionProcess.handle_event(
          {:call, {self(), :tag}},
          {:stream_body, request_ref, <<1, 2, 3>>},
          :open,
          state
        )

      assert {:keep_state, _new_state, [{:next_event, :internal, :check_connection_status}]} =
               ConnectionProcess.handle_event(
                 :internal,
                 :process_request_stream_queue,
                 :open,
                 state
               )

      assert_receive {:tag, {:error, %Mint.TransportError{reason: :closed, __exception__: true}}},
                     500
    end

    test "send error message to stream response process when caller process ref is empty",
         %{request_ref: request_ref, state: state, stream_response_pid: response_pid} do
      {_, state, _} =
        ConnectionProcess.handle_event(
          {:call, nil},
          {:stream_body, request_ref, <<1>>},
          :open,
          state
        )

      # Close connection to simulate an error (like the server closing the connection before we update state)
      {:ok, _conn} = Mint.HTTP.close(state.conn)

      assert {:keep_state, new_state, [{:next_event, :internal, :check_connection_status}]} =
               ConnectionProcess.handle_event(
                 :internal,
                 :process_request_stream_queue,
                 :open,
                 state
               )

      assert new_state.requests == %{}

      {_response_status, response_state} = :sys.get_state(response_pid)

      assert :queue.to_list(response_state.responses) == [
               error: %Mint.TransportError{reason: :closed, __exception__: true}
             ]
    end
  end

  describe "a send that finds the socket closed takes the connection down" do
    setup :quiet_connection
    setup :valid_stream_request

    setup %{process_pid: pid} do
      # A socket closed by its owner sends no `:tcp_closed`, so only the failed
      # send can report it.
      :sys.replace_state(pid, fn {:open, state} ->
        :ok = :gen_tcp.close(state.conn.socket)
        {:open, state}
      end)

      :ok
    end

    for body <- [:stream, "body"] do
      test "request with body #{inspect(body)}", %{
        process_pid: pid,
        request: {method, path, headers},
        stream_response_pid: response_pid
      } do
        assert {:error, %Mint.TransportError{reason: :closed}} =
                 ConnectionProcess.request(
                   pid,
                   method,
                   path,
                   headers,
                   unquote(body),
                   response_pid,
                   GRPC.Codec.Proto
                 )

        assert_connection_down(pid)
      end
    end

    # The largest body is over the default window of 65,535 bytes, so it is sent in chunks.
    for {name, body} <- [
          {"a body", "body"},
          {"a body in chunks", String.duplicate("a", 65_536)},
          {"the end of the body", :eof}
        ] do
      test "stream #{name}", %{process_pid: pid, request_ref: request_ref} do
        assert {:error, %Mint.TransportError{reason: :closed}} =
                 ConnectionProcess.stream_request_body(pid, request_ref, unquote(body))

        assert_connection_down(pid)
      end
    end

    test "cancel a request", %{process_pid: pid, request_ref: request_ref} do
      assert {:error, %Mint.TransportError{reason: :closed}} =
               ConnectionProcess.cancel(pid, request_ref, 5_000)

      assert_connection_down(pid)
    end

    @tag :capture_log
    test "cancel the request of a dead response process", %{
      process_pid: pid,
      stream_response_pid: response_pid
    } do
      Process.unlink(response_pid)
      Process.exit(response_pid, :kill)

      assert_connection_down(pid)
    end
  end

  describe "connection_closed - no requests" do
    setup :valid_connection
    setup :attach_reconnect_telemetry

    test "send a message to parent process to inform the connection is down", %{
      state: state
    } do
      socket = state.conn.socket
      # this is a mocked message to inform the connection is closed
      tcp_message = {:tcp_closed, socket}

      assert {:stop, :normal, new_state} =
               ConnectionProcess.handle_event(:info, tcp_message, :open, state)

      assert new_state.conn.state == :closed
      assert_receive {:elixir_grpc, :connection_down, pid}, 500
      assert pid == self()
    end

    test "does not attempt reconnect when retry is 0", %{
      state: state
    } do
      socket = state.conn.socket
      tcp_message = {:tcp_closed, socket}

      assert {:stop, :normal, new_state} =
               ConnectionProcess.handle_event(:info, tcp_message, :open, state)

      assert new_state.conn.state == :closed
      assert new_state.retry == 0
      assert_receive {:elixir_grpc, :connection_down, _pid}, 500
      refute_received {:telemetry, [:grpc, :client, :mint, :reconnect, :exhausted], _, _}
    end
  end

  describe "connection_closed - with retry" do
    setup :valid_connection_with_retry
    setup :attach_reconnect_telemetry

    test "attempts reconnect when retry > 0 and connection drops", %{
      state: state
    } do
      socket = state.conn.socket
      tcp_message = {:tcp_closed, socket}

      assert {:next_state, :open, new_state, []} =
               ConnectionProcess.handle_event(:info, tcp_message, :open, state)

      assert new_state.conn.state != :closed
      assert new_state.retry_attempt == 0
      refute_received {:elixir_grpc, :connection_down, _pid}
    end
  end

  describe "GOAWAY on an idle connection - with retry" do
    setup :valid_connection_with_retry

    test "closes the socket of the connection it replaces", %{process_pid: pid} do
      wait_until_open(pid)
      {:open, %{conn: %{socket: old_socket}}} = :sys.get_state(pid)

      goaway_frame = <<8::24, 0x07, 0, 0::32, 0::32, 0::32>>
      send(pid, {:tcp, old_socket, goaway_frame})

      {:open, new_state} = :sys.get_state(pid)
      assert new_state.conn.socket != old_socket
      assert Port.info(old_socket) == nil
    end
  end

  @tag :capture_log
  test "backoff rejects calls and still retries after late socket messages" do
    %{process_pid: pid, listener: listener, state: state} = quiet_connection(%{}, retry: 2)
    monitor = Process.monitor(pid)
    :ok = :gen_tcp.close(listener)

    :sys.replace_state(pid, fn {:open, data} -> {:open, %{data | retry_timeout_ms: 250}} end)
    closed = {:tcp_closed, state.conn.socket}
    send(pid, closed)
    assert {:backoff, %{retry_attempt: 1}} = :sys.get_state(pid)
    send(pid, closed)
    assert {:error, %GRPC.RPCError{status: 14}} = ConnectionProcess.cancel(pid, make_ref(), 1_000)
    assert {:backoff, %{retry_attempt: 1}} = :sys.get_state(pid)
    assert_receive {:elixir_grpc, :connection_down, ^pid}, 2_000
    assert_receive {:DOWN, ^monitor, :process, ^pid, :normal}
  end

  describe "duplicate connection close notifications" do
    @describetag private_endpoint: ReconnectUnavailableEndpoint
    setup :start_private_endpoint
    setup :valid_connection_with_retry

    test "does not start another retry chain after GOAWAY and tcp_closed", %{
      process_pid: pid
    } do
      wait_until_open(pid)
      {:open, state} = :sys.get_state(pid)
      :ok = GRPC.Server.stop_endpoint(ReconnectUnavailableEndpoint)

      goaway_frame = <<8::24, 0x07, 0, 0::32, 0::32, 0::32>>
      goaway = {:tcp, state.conn.socket, goaway_frame}
      closed = {:tcp_closed, state.conn.socket}
      unavailable_state = %{state | retry_timeout_ms: 60_000}

      assert {:next_state, :backoff, retrying_state, [{:state_timeout, 60_000, :reconnect}]} =
               ConnectionProcess.handle_event(:info, goaway, :open, unavailable_state)

      assert retrying_state.retry_attempt == 1

      assert {:keep_state, still_retrying_state} =
               ConnectionProcess.handle_event(:info, closed, :backoff, retrying_state)

      assert still_retrying_state.retry_attempt == 1
    end
  end

  describe "connection_closed - with retry - exhausted" do
    @describetag private_endpoint: ReconnectExhaustedEndpoint
    setup :start_private_endpoint
    setup :valid_connection_with_retry
    setup :attach_reconnect_telemetry

    test "notifies parent when all retry attempts are exhausted", %{
      state: state,
      port: port,
      process_pid: pid
    } do
      # Close the live client first so Cowboy shutdown does not wait on drain.
      ref = Process.monitor(pid)
      :ok = ConnectionProcess.disconnect(pid)
      assert_receive {:DOWN, ^ref, :process, ^pid, _reason}, 1_000
      :ok = GRPC.Server.stop_endpoint(ReconnectExhaustedEndpoint)

      exhausted_state = %{state | retry: 1, retry_attempt: 1}

      result =
        ConnectionProcess.handle_event(:state_timeout, :reconnect, :backoff, exhausted_state)

      assert {:stop, :normal, _} = result
      assert_receive {:elixir_grpc, :connection_down, _pid}, 500

      assert_receive {:telemetry, [:grpc, :client, :mint, :reconnect, :exhausted], %{}, metadata}
      assert metadata.attempt == 1
      assert metadata.max == 1
      assert metadata.host == "127.0.0.1"
      assert metadata.port == port
      assert metadata.scheme == :http
    end
  end

  describe "connection_closed - retry: :infinity" do
    setup :valid_connection_with_infinite_retry
    setup :attach_reconnect_telemetry

    test "reconnects when the connection drops", %{state: state} do
      tcp_message = {:tcp_closed, state.conn.socket}

      assert {:next_state, :open, new_state, []} =
               ConnectionProcess.handle_event(:info, tcp_message, :open, state)

      assert Mint.HTTP.open?(new_state.conn)
      assert new_state.retry_attempt == 0

      refute_received {:elixir_grpc, :connection_down, _pid}
      refute_received {:telemetry, [:grpc, :client, :mint, :reconnect, :exhausted], _, _}
    end
  end

  describe "connection_closed - with request" do
    setup :quiet_connection
    setup :valid_stream_request
    setup :valid_stream_response

    test "send a message to parent process to inform the connection is down and end stream response process",
         %{
           state: state,
           stream_response_pid: response_pid
         } do
      attach_telemetry([:grpc, :client, :transport, :down])
      socket = state.conn.socket
      # this is a mocked message to inform the connection is closed
      tcp_message = {:tcp_closed, socket}

      assert {:stop, :normal, new_state} =
               ConnectionProcess.handle_event(:info, tcp_message, :open, state)

      assert new_state.conn.state == :closed
      assert_receive {:elixir_grpc, :connection_down, pid}, 500
      {response_status, response_state} = :sys.get_state(response_pid)

      assert :queue.to_list(response_state.responses) == [
               error: %GRPC.RPCError{
                 status: GRPC.Status.unavailable(),
                 message: "the connection is closed"
               }
             ]

      assert response_status in [:succeeded, :failed, :refused]
      assert pid == self()

      assert_receive {:telemetry, [:grpc, :client, :transport, :down], %{streams_terminated: 1},
                      _}
    end

    test "connection loss releases all senders sharing a request", %{
      state: state,
      request_ref: ref,
      stream_response_pid: pid
    } do
      {:ok, other} = StreamResponseProcess.start_link(build(:client_stream), true, nil)
      other_ref = make_ref()

      state =
        ConnectionProcess.State.put_empty_ref_state(
          state,
          other_ref,
          other,
          Process.monitor(other),
          GRPC.Codec.Proto
        )

      queue = :queue.from_list([{ref, "first", {self(), :one}}, {ref, "second", {self(), :two}}])
      state = %{state | request_stream_queue: queue}

      assert {:stop, :normal, closed} =
               ConnectionProcess.handle_event(
                 :info,
                 {:tcp_closed, state.conn.socket},
                 :open,
                 state
               )

      assert closed.requests == %{}
      assert :queue.is_empty(closed.request_stream_queue)
      assert_receive {:one, {:error, %GRPC.RPCError{status: 14}}}
      assert_receive {:two, {:error, %GRPC.RPCError{status: 14}}}

      for response <- [pid, other] do
        assert [error: %GRPC.RPCError{status: 14}] =
                 response |> StreamResponseProcess.build_stream(true, 1_000) |> Enum.to_list()
      end
    end

    test "send a message to parent process to inform the connection is down and reply pending process",
         %{
           state: state,
           request_ref: request_ref,
           stream_response_pid: response_pid
         } do
      socket = state.conn.socket
      # this is a mocked message to inform the connection is closed
      tcp_message = {:tcp_closed, socket}

      response =
        ConnectionProcess.handle_event(
          {:call, {self(), :tag}},
          {:stream_body, request_ref, <<1, 2, 3>>},
          :open,
          state
        )

      {:keep_state, state, [{:next_event, :internal, :process_request_stream_queue}]} = response

      assert {:stop, :normal, new_state} =
               ConnectionProcess.handle_event(:info, tcp_message, :open, state)

      assert new_state.conn.state == :closed
      assert_receive {:elixir_grpc, :connection_down, pid}, 500
      {response_status, response_state} = :sys.get_state(response_pid)

      assert :queue.to_list(response_state.responses) == [
               error: %GRPC.RPCError{
                 status: GRPC.Status.unavailable(),
                 message: "the connection is closed"
               }
             ]

      assert response_status in [:succeeded, :failed, :refused]
      assert pid == self()
    end
  end

  describe "connection_closed - with dead stream response process" do
    setup :quiet_connection
    setup :valid_stream_request
    setup :valid_stream_response

    test "does not crash when ending the stream response process fails",
         %{
           state: state,
           stream_response_pid: response_pid
         } do
      Process.unlink(response_pid)
      monitor = Process.monitor(response_pid)
      Process.exit(response_pid, :kill)
      assert_receive {:DOWN, ^monitor, :process, ^response_pid, :killed}

      socket = state.conn.socket
      tcp_message = {:tcp_closed, socket}

      assert {:stop, :normal, new_state} =
               ConnectionProcess.handle_event(:info, tcp_message, :open, state)

      assert new_state.conn.state == :closed
      assert_receive {:elixir_grpc, :connection_down, _pid}, 500
    end
  end

  describe "response frames for a dead stream response process" do
    setup :valid_connection

    setup do
      test_pid = self()
      handler_id = "test-stream-response-dead-#{inspect(test_pid)}"

      :telemetry.attach(
        handler_id,
        [:grpc, :client, :mint, :stream_response, :dead],
        fn name, measurements, metadata, [] ->
          send(test_pid, {:telemetry, name, measurements, metadata})
        end,
        []
      )

      on_exit(fn -> :telemetry.detach(handler_id) end)
      :ok
    end

    test "cancels the affected request and keeps the connection alive", %{
      process_pid: pid,
      request: {method, path, headers}
    } do
      dead_pid = spawn(fn -> :ok end)
      monitor = Process.monitor(dead_pid)
      assert_receive {:DOWN, ^monitor, :process, ^dead_pid, _reason}

      {:ok, %{request_ref: request_ref}} =
        ConnectionProcess.request(pid, method, path, headers, :stream, dead_pid, GRPC.Codec.Proto)

      :ok = ConnectionProcess.stream_request_body(pid, request_ref, :eof)

      assert_receive {:telemetry, [:grpc, :client, :mint, :stream_response, :dead], %{},
                      metadata},
                     500

      assert metadata.request_ref == request_ref
      assert metadata.stream_response_pid == dead_pid
      assert metadata.reason != nil
      assert Process.alive?(pid)
    end
  end

  describe "body writes after cancellation" do
    setup :valid_connection

    @tag :capture_log
    test "keeps the connection usable when a cancelled request sends a late body",
         %{process_pid: pid, request: {method, path, headers}} do
      response_pid = start_unlinked_response_process()

      {:ok, %{request_ref: request_ref}} =
        ConnectionProcess.request(
          pid,
          method,
          path,
          headers,
          :stream,
          response_pid,
          GRPC.Codec.Proto
        )

      stream = %GRPC.Client.Stream{
        channel: %{adapter: GRPC.Client.Adapters.Mint, adapter_payload: %{conn_pid: pid}},
        payload: %{response: {:ok, %{request_ref: request_ref}}}
      }

      assert %{canceled: true} = cancelled_stream = GRPC.Stub.cancel(stream)
      Process.unlink(pid)
      on_exit(fn -> ConnectionProcess.disconnect(pid) end)

      assert {:error, error} =
               ConnectionProcess.stream_request_body(pid, request_ref, <<1, 2, 3>>)

      assert error ==
               GRPC.RPCError.exception(GRPC.Status.cancelled(), "the request was cancelled")

      assert :ok = ConnectionProcess.stream_request_body(pid, request_ref, :eof)

      assert ^cancelled_stream =
               GRPC.Stub.send_request(cancelled_stream, %Routeguide.Point{}, end_stream: true)

      assert {:error, %GRPC.RPCError{status: 1}} = GRPC.Stub.recv(cancelled_stream)
      assert Process.alive?(pid)

      %{stream: stream, pid: live_pid} =
        start_feature_request(pid, method, "/routeguide.RouteGuide/GetFeature", headers)

      assert [{:ok, %Routeguide.Feature{name: "1,2"}}] = Enum.to_list(stream)
      assert_process_exits(live_pid)
    end
  end

  # Regression tests for https://github.com/elixir-grpc/grpc/issues/347: a
  # stream response process that exits mid-request must not take the shared
  # connection process, or the other requests on it, down.
  describe "stream response process exits mid-request, with a concurrent request" do
    setup :valid_connection

    setup do
      attach_telemetry([:grpc, :client, :mint, :stream_response, :dead])
      :ok
    end

    @tag :capture_log
    test "drops the request and its queued body chunks when the process exits",
         %{process_pid: pid, request: {method, _path, headers}} do
      get_feature = "/routeguide.RouteGuide/GetFeature"

      # No body is sent, so the server keeps this request open.
      dead_pid = start_unlinked_response_process()

      {:ok, %{request_ref: dead_ref}} =
        ConnectionProcess.request(
          pid,
          method,
          get_feature,
          headers,
          :stream,
          dead_pid,
          GRPC.Codec.Proto
        )

      %{stream: stream, pid: live_pid} =
        start_feature_request(pid, method, get_feature, headers)

      # A body write still waiting for flow control when the process exits.
      from = {self(), make_ref()}

      :sys.replace_state(pid, fn {:open, state} ->
        queue = :queue.in({dead_ref, <<1, 2, 3>>, from}, state.request_stream_queue)
        {:open, ConnectionProcess.State.update_request_stream_queue(state, queue)}
      end)

      Process.exit(dead_pid, :kill)

      assert_receive {:telemetry, [:grpc, :client, :mint, :stream_response, :dead], %{},
                      %{request_ref: ^dead_ref, stream_response_pid: ^dead_pid}},
                     1_000

      # The callback that sent the event has returned by the time the system
      # message below is handled, so this state is the final one.
      {:open, state} = :sys.get_state(pid)
      refute Map.has_key?(state.requests, dead_ref)
      refute Enum.any?(:queue.to_list(state.request_stream_queue), &match?({^dead_ref, _, _}, &1))

      {_pid, tag} = from
      assert_receive {^tag, {:error, %GRPC.RPCError{status: 1}}}

      # The other request on the same connection still completes.
      assert [{:ok, %Routeguide.Feature{name: "1,2"}}] = Enum.to_list(stream)
      assert Process.alive?(pid)
      assert_process_exits(live_pid)
      {:open, state} = :sys.get_state(pid)
      assert state.requests == %{}
    end

    @tag :capture_log
    test "drops the frames the server sends for a process that exited before they were read",
         %{process_pid: pid, request: {method, _path, headers}} do
      # The server answers this unimplemented RPC straight away. Suspending
      # the response process makes the connection process block in the call
      # that hands it the first frame, so the process can be killed while the
      # connection process is waiting for it, and not before the frames arrive.
      dead_pid = start_unlinked_response_process()
      :ok = :sys.suspend(dead_pid)

      {:ok, %{request_ref: dead_ref}} =
        ConnectionProcess.request(
          pid,
          method,
          "/routeguide.RouteGuide/RecordRoute",
          headers,
          :stream,
          dead_pid,
          GRPC.Codec.Proto
        )

      await(fn -> Process.info(dead_pid, :message_queue_len) == {:message_queue_len, 1} end)

      # The connection process is blocked on the suspended process, so this
      # request waits in its mailbox until the process is killed below.
      live_request =
        Task.async(fn ->
          start_feature_request(pid, method, "/routeguide.RouteGuide/GetFeature", headers)
        end)

      Process.exit(dead_pid, :kill)

      assert_receive {:telemetry, [:grpc, :client, :mint, :stream_response, :dead], %{},
                      %{request_ref: ^dead_ref, stream_response_pid: ^dead_pid}},
                     1_000

      %{stream: stream, pid: live_pid} = Task.await(live_request)
      assert [{:ok, %Routeguide.Feature{name: "1,2"}}] = Enum.to_list(stream)
      assert Process.alive?(pid)
      assert_process_exits(live_pid)
      {:open, state} = :sys.get_state(pid)
      assert state.requests == %{}
      assert :queue.is_empty(state.request_stream_queue)
    end
  end

  describe "incoming stream errors" do
    setup :quiet_connection
    setup :valid_stream_request
    setup :valid_stream_response

    test "delivers per-stream errors to the stream response process instead of crashing",
         %{stream_response_pid: response_pid, state: state} do
      # A server can fail a single stream while the connection stays healthy —
      # e.g. RST_STREAM(REFUSED_STREAM), or GOAWAY racing requests that were
      # already in flight. Mint.HTTP2.stream/2 then returns the raced request
      # as an {:error, ref, %Mint.HTTPError{}} entry in the responses list.
      # Inject a raw RST_STREAM frame for our in-flight request as if it
      # arrived on the socket: length 4, type 0x3 (RST_STREAM), flags 0,
      # the request's stream id; payload: error code 0x7 (REFUSED_STREAM).
      stream_id = state.conn.next_stream_id - 2
      rst_stream_frame = <<4::24, 0x03, 0, stream_id::32, 0x07::32>>
      message = {:tcp, state.conn.socket, rst_stream_frame}

      assert {:keep_state, new_state, []} =
               ConnectionProcess.handle_event(:info, message, :open, state)

      # the request is dropped, the connection process and connection survive
      assert %{} == new_state.requests
      assert Mint.HTTP.open?(new_state.conn)

      # the caller-facing stream response process got the error and was closed
      {response_status, response_state} = :sys.get_state(response_pid)
      assert response_status in [:succeeded, :failed, :refused]

      assert [{:error, %GRPC.RPCError{status: status}}] =
               :queue.to_list(response_state.responses)

      assert status == GRPC.Status.unavailable()

      refute_receive {:elixir_grpc, :connection_down, _pid}
    end
  end

  describe "dead stream response process with a queued body write" do
    setup :quiet_connection
    setup :valid_stream_request
    setup :valid_stream_response

    test "replies to the queued write with a cancelled RPCError instead of a bare string", %{
      state: state,
      request_ref: request_ref,
      stream_response_pid: response_pid
    } do
      Process.unlink(response_pid)
      monitor = Process.monitor(response_pid)
      Process.exit(response_pid, :kill)
      assert_receive {:DOWN, ^monitor, :process, ^response_pid, :killed}

      # Simulates a `stream_request_body/3` caller still queued (blocked on
      # flow control) for this ref when the stream response process died.
      from = {self(), make_ref()}

      queue = :queue.in({request_ref, <<1, 2, 3>>, from}, state.request_stream_queue)
      state = ConnectionProcess.State.update_request_stream_queue(state, queue)

      # Inject a raw DATA frame for our in-flight request as if it arrived on
      # the socket, so that `consume_or_cancel_stream/4` detects the dead
      # stream response process: length 3, type 0x0 (DATA), flags 0, the
      # request's stream id, payload <<1, 2, 3>>.
      stream_id = state.conn.next_stream_id - 2
      data_frame = <<3::24, 0x00, 0, stream_id::32, 1, 2, 3>>
      message = {:tcp, state.conn.socket, data_frame}

      assert {:keep_state, new_state, []} =
               ConnectionProcess.handle_event(:info, message, :open, state)

      # the queued write and the request are dropped, the connection survives
      assert :queue.is_empty(new_state.request_stream_queue)
      assert %{} == new_state.requests
      assert Mint.HTTP.open?(new_state.conn)

      {_pid, tag} = from
      assert_receive {^tag, {:error, error}}

      assert GRPC.RPCError.exception(GRPC.Status.cancelled(), "the request was cancelled") ==
               error
    end
  end

  describe "non-200 responses" do
    setup :quiet_connection
    setup :valid_stream_request
    setup :valid_stream_response

    test "reports the HTTP status to the stream response process",
         %{stream_response_pid: response_pid, state: state} do
      assert {:keep_state, _state, []} = receive_bad_gateway(state)
      {_response_status, response_state} = :sys.get_state(response_pid)

      assert [
               {:error, %GRPC.RPCError{status: 14, message: "status got is 502 instead of 200"}}
             ] = :queue.to_list(response_state.responses)
    end

    test "cancels the failed stream before the body arrives and keeps the connection open",
         %{stream_response_pid: response_pid, state: state} do
      assert Mint.HTTP.open_request_count(state.conn) == 1
      assert {:keep_state, new_state, []} = receive_bad_gateway(state)

      assert Mint.HTTP.open_request_count(new_state.conn) == 0
      assert new_state.requests == %{}
      assert {:failed, _} = :sys.get_state(response_pid)
      assert Mint.HTTP.open?(new_state.conn)
    end

    defp receive_bad_gateway(state) do
      # Send :status 502 without END_STREAM so the request stays open unless cancelled.
      stream_id = state.conn.next_stream_id - 2
      headers_frame = <<5::24, 0x01, 0x04, stream_id::32, 0x08, 0x03, "502">>

      ConnectionProcess.handle_event(
        :info,
        {:tcp, state.conn.socket, headers_frame},
        :open,
        state
      )
    end
  end

  describe "keepalive" do
    test "keeps the connection open while the server acknowledges pings", %{port: port} do
      # Closing takes 10 unacknowledged pings (200ms), so a slow pong can't trip
      # it, while a lost pong still closes the connection well within the sleep.
      %{process_pid: pid} =
        valid_connection(%{port: port}, keepalive: 20, keepalive_tolerance: 10)

      Process.sleep(500)
      {:open, state} = :sys.get_state(pid)
      assert Mint.HTTP.open?(state.conn)
    end

    @tag :capture_log
    test "still detects an unresponsive peer while draining", ctx do
      connection =
        quiet_connection(ctx,
          keepalive: 100,
          keepalive_tolerance: 3,
          notify_drain: true,
          retry: 3
        )

      %{state: state} = valid_stream_request(connection)
      pid = connection.process_pid
      stream_id = state.conn.next_stream_id - 2
      goaway = <<8::24, 0x07, 0, 0::32, stream_id::32, 0::32>>
      send(pid, {:tcp, state.conn.socket, goaway})
      assert_receive {:elixir_grpc, :draining, ^pid}
      assert {:draining, _} = :sys.get_state(pid)
      assert_receive {:elixir_grpc, :connection_down, ^pid}, 2_000
    end

    @tag :capture_log
    test "closes the connection when the server stops acknowledging pings", ctx do
      %{process_pid: pid} = quiet_connection(ctx, keepalive: 20, keepalive_tolerance: 2)
      assert_receive {:elixir_grpc, :connection_down, ^pid}, 1_000
    end
  end

  describe ":keepalive" do
    setup :quiet_connection

    test "each pong acknowledges one ping", %{state: state} do
      ping_ack = {:tcp, state.conn.socket, <<8::24, 0x06, 0x01, 0::32, 0::64>>}

      {:keep_state, state, []} =
        ConnectionProcess.handle_event(:state_timeout, :keepalive, :open, state)

      assert {:keep_state, %{pings_unacked: 2} = state, []} =
               ConnectionProcess.handle_event(:state_timeout, :keepalive, :open, state)

      assert {:keep_state, %{pings_unacked: 1} = state, []} =
               ConnectionProcess.handle_event(:info, ping_ack, :open, state)

      assert {:keep_state, %{pings_unacked: 0}, []} =
               ConnectionProcess.handle_event(:info, ping_ack, :open, state)
    end

    @tag :capture_log
    test "closes the connection when the ping cannot be sent", %{state: state} do
      :ok = :gen_tcp.close(state.conn.socket)

      assert {:stop, :normal, %{pings_unacked: 0, conn: conn}} =
               ConnectionProcess.handle_event(:state_timeout, :keepalive, :open, state)

      refute Mint.HTTP.open?(conn)
      assert_receive {:elixir_grpc, :connection_down, _pid}
    end
  end

  describe ":keepalive - with retry" do
    setup ctx, do: valid_connection(ctx, retry: 3, keepalive: 60_000, keepalive_tolerance: 1)

    @tag :capture_log
    test "reconnects with a fresh ping count when the tolerance is exceeded", %{state: state} do
      state = %{state | pings_unacked: 1}

      assert {:next_state, :open, %{pings_unacked: 0, conn: conn},
              [{:state_timeout, 60_000, :keepalive}]} =
               ConnectionProcess.handle_event(:state_timeout, :keepalive, :open, state)

      assert Mint.HTTP.open?(conn)
      refute_received {:elixir_grpc, :connection_down, _pid}
    end

    test "does nothing while reconnecting", %{state: state} do
      {:ok, conn} = Mint.HTTP.close(state.conn)
      state = %{state | conn: conn}

      assert {:keep_state, ^state} =
               ConnectionProcess.handle_event(:info, :keepalive, :backoff, state)
    end
  end

  describe "retry_timeout/1" do
    test "returns exponentially increasing timeouts" do
      t1 = ConnectionProcess.retry_timeout(1)
      t2 = ConnectionProcess.retry_timeout(2)
      t5 = ConnectionProcess.retry_timeout(5)

      assert t1 >= 800 and t1 <= 1200
      assert t2 > t1
      assert t5 > t2
    end

    test "caps at 120 seconds for attempt >= 11" do
      t11 = ConnectionProcess.retry_timeout(11)
      t15 = ConnectionProcess.retry_timeout(15)

      assert t11 >= 96_000 and t11 <= 144_000
      assert t15 >= 96_000 and t15 <= 144_000
    end
  end

  describe "reconnect" do
    setup :valid_connection_with_retry
    setup :attach_reconnect_telemetry

    test "successfully reconnects when server is available", %{
      state: state,
      port: port
    } do
      attach_telemetry([:grpc, :client, :transport, :connected])
      failed_state = %{state | retry_attempt: 1}

      assert {:next_state, :open, new_state, []} =
               ConnectionProcess.handle_event(:state_timeout, :reconnect, :backoff, failed_state)

      assert Mint.HTTP.open?(new_state.conn)
      assert new_state.retry_attempt == 0

      assert_receive {:telemetry, [:grpc, :client, :mint, :reconnect, :stop], measurements,
                      metadata}

      assert is_integer(measurements.duration)
      assert measurements.duration >= 0
      assert metadata.attempt == 2
      assert metadata.max == 3
      assert metadata.host == "127.0.0.1"
      assert metadata.port == port
      assert metadata.scheme == :http

      assert_receive {:telemetry, [:grpc, :client, :transport, :connected], %{generation: 2},
                      %{reconnect: true}}
    end
  end

  describe "reconnect - unavailable" do
    @describetag private_endpoint: ReconnectUnavailableEndpoint
    setup :start_private_endpoint
    setup :valid_connection_with_retry
    setup :attach_reconnect_telemetry

    test "schedules another reconnect when server is unavailable", %{
      state: state,
      port: port,
      process_pid: pid
    } do
      # Close the live client first so Cowboy shutdown does not wait on drain.
      ref = Process.monitor(pid)
      :ok = ConnectionProcess.disconnect(pid)
      assert_receive {:DOWN, ^ref, :process, ^pid, _reason}, 1_000
      :ok = GRPC.Server.stop_endpoint(ReconnectUnavailableEndpoint)

      failed_state = %{state | retry_attempt: 0, retry_timeout_ms: 10}

      assert {:next_state, :backoff, new_state, [{:state_timeout, 10, :reconnect}]} =
               ConnectionProcess.handle_event(:state_timeout, :reconnect, :backoff, failed_state)

      assert new_state.retry_attempt == 1

      assert_receive {:telemetry, [:grpc, :client, :mint, :reconnect, :error], measurements,
                      metadata}

      assert is_integer(measurements.duration)
      assert measurements.duration >= 0
      assert metadata.attempt == 1
      assert metadata.max == 3
      assert metadata.host == "127.0.0.1"
      assert metadata.port == port
      assert metadata.scheme == :http
      assert metadata.reason != nil
    end
  end

  defp start_unlinked_response_process do
    {:ok, response_pid} = StreamResponseProcess.start_link(build(:client_stream), true, nil)
    Process.unlink(response_pid)
    response_pid
  end

  # Starts a unary GetFeature request that the server answers with
  # Feature "1,2", and returns the stream over its response and the pid of
  # the process that produces it.
  defp start_feature_request(conn_pid, method, path, headers) do
    stream = build(:client_stream, response_mod: Routeguide.Feature)
    {:ok, response_pid} = StreamResponseProcess.start_link(stream, false, nil)
    point = %Routeguide.Point{latitude: 1, longitude: 2}
    {:ok, body, _size} = GRPC.Message.to_data(GRPC.Codec.Proto.encode(point))

    {:ok, %{request_ref: ref}} =
      ConnectionProcess.request(
        conn_pid,
        method,
        path,
        headers,
        body,
        response_pid,
        GRPC.Codec.Proto
      )

    %{
      stream: StreamResponseProcess.build_stream(response_pid, false, 5_000),
      pid: response_pid,
      ref: ref
    }
  end

  defp assert_connection_down(pid) do
    assert_receive {:elixir_grpc, :connection_down, ^pid}, 1_000
    assert_process_exits(pid)
  end

  # The process stops itself once its stream is done.
  defp assert_process_exits(pid) do
    monitor = Process.monitor(pid)
    assert_receive {:DOWN, ^monitor, :process, ^pid, _reason}, 1_000
  end

  # Polls `fun` until it returns true, up to about a second.
  defp await(fun, attempts \\ 200) do
    cond do
      fun.() -> :ok
      attempts == 0 -> flunk("condition not met in time")
      true -> Process.sleep(5) && await(fun, attempts - 1)
    end
  end

  defp start_private_endpoint(%{private_endpoint: endpoint}) do
    {:ok, _, port} = GRPC.Server.start_endpoint(endpoint, 0)

    on_exit(fn ->
      _ = GRPC.Server.stop_endpoint(endpoint)
    end)

    %{port: port}
  end

  defp valid_connection(%{port: port}, opts \\ []) do
    {:ok, pid} =
      ConnectionProcess.start_link(
        :http,
        "127.0.0.1",
        port,
        Keyword.merge([protocols: [:http2]], opts)
      )

    {:open, state} = :sys.get_state(pid)
    version = Application.spec(:grpc) |> Keyword.get(:vsn)

    headers = [
      {"content-type", "application/grpc"},
      {"user-agent", "grpc-elixir/#{version}"},
      {"te", "trailers"}
    ]

    %{
      process_pid: pid,
      state: state,
      port: port,
      request: {"POST", "/routeguide.RouteGuide/RecordRoute", headers}
    }
  end

  defp valid_stream_request(%{request: {method, path, headers}, process_pid: pid}) do
    # Must not use self() here: a fast server response makes ConnectionProcess
    # GenServer.call the stream response pid while this setup is blocked in
    # :sys.get_state/1, which deadlocks the test process.
    stream = build(:client_stream)
    {:ok, stream_response_pid} = StreamResponseProcess.start_link(stream, true, nil)

    {:ok, %{request_ref: request_ref}} =
      ConnectionProcess.request(
        pid,
        method,
        path,
        headers,
        :stream,
        stream_response_pid,
        GRPC.Codec.Proto
      )

    {:open, state} = :sys.get_state(pid)

    %{
      request_ref: request_ref,
      state: state,
      stream_response_pid: stream_response_pid
    }
  end

  defp valid_stream_response(%{request_ref: request_ref, state: state} = ctx) do
    stream = build(:client_stream)
    {:ok, pid} = StreamResponseProcess.start_link(stream, true, nil)
    state = update_stream_response_process_to_test_pid(state, request_ref, pid)
    Map.merge(ctx, %{state: state, stream_response_pid: pid})
  end

  def update_stream_response_process_to_test_pid(state, request_ref, test_pid) do
    request_ref_state = state.requests[request_ref]

    %{state | requests: %{request_ref => %{request_ref_state | stream_response_pid: test_pid}}}
  end

  # Like valid_connection/2, but against a bare TCP server that only completes
  # the HTTP/2 preface (server SETTINGS + ack) and then stays silent — so no
  # real server frames race the ones injected by the test.
  defp quiet_connection(_ctx, opts \\ []) do
    {:ok, listen_socket} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
    {:ok, port} = :inet.port(listen_socket)

    spawn_link(fn ->
      {:ok, socket} = :gen_tcp.accept(listen_socket)
      :ok = :gen_tcp.send(socket, <<0::24, 0x04, 0, 0::32>>)
      :ok = :gen_tcp.send(socket, <<0::24, 0x04, 0x01, 0::32>>)

      receive do
        :close -> :gen_tcp.close(socket)
      end
    end)

    on_exit(fn -> :gen_tcp.close(listen_socket) end)

    {:ok, pid} =
      ConnectionProcess.start_link(
        :http,
        "localhost",
        port,
        Keyword.merge([protocols: [:http2]], opts)
      )

    # The state snapshot must only be taken once the connection has processed
    # the server preface: HTTP/2 requires SETTINGS to be the first server
    # frame, so a snapshot taken earlier would treat the frame injected by the
    # test as a protocol error.
    wait_until_open(pid)

    {:open, state} = :sys.get_state(pid)
    version = Application.spec(:grpc) |> Keyword.get(:vsn)

    headers = [
      {"content-type", "application/grpc"},
      {"user-agent", "grpc-elixir/#{version}"},
      {"te", "trailers"}
    ]

    %{
      listener: listen_socket,
      process_pid: pid,
      state: state,
      port: port,
      request: {"POST", "/routeguide.RouteGuide/RecordRoute", headers}
    }
  end

  defp wait_until_open(pid, attempts_left \\ 100) do
    if attempts_left == 0, do: raise("connection did not finish the HTTP/2 handshake")

    {:open, state} = :sys.get_state(pid)

    if state.conn.state == :open do
      :ok
    else
      Process.sleep(10)
      wait_until_open(pid, attempts_left - 1)
    end
  end

  defp valid_connection_with_retry(ctx), do: valid_connection(ctx, retry: 3)

  defp valid_connection_with_infinite_retry(ctx), do: valid_connection(ctx, retry: :infinity)

  defp attach_reconnect_telemetry(_ctx) do
    test_pid = self()
    handler_id = "test-reconnect-telemetry-#{inspect(test_pid)}"

    :telemetry.attach_many(
      handler_id,
      [
        [:grpc, :client, :mint, :reconnect, :stop],
        [:grpc, :client, :mint, :reconnect, :error],
        [:grpc, :client, :mint, :reconnect, :exhausted]
      ],
      fn name, measurements, metadata, [] ->
        send(test_pid, {:telemetry, name, measurements, metadata})
      end,
      []
    )

    on_exit(fn -> :telemetry.detach(handler_id) end)
    :ok
  end
end
