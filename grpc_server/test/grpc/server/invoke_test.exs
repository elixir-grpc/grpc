defmodule GRPC.Server.InvokeTest do
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog

  alias GRPC.RPCError
  alias GRPC.Server.Context

  # Handlers and interceptors run in the worker of a call; this is the test.
  def test_pid, do: hd(Process.get(:"$callers"))

  defmodule Message do
    defstruct [:text]
  end

  defmodule Service do
    use GRPC.Service, name: "invoke.Service"

    rpc :Unary, Message, Message
    rpc :ClientStream, stream(Message), Message
    rpc :ServerStream, Message, stream(Message)
    rpc :Bidi, stream(Message), stream(Message)
    rpc :Missing, Message, Message
  end

  defmodule Server do
    use GRPC.Server, service: Service

    alias GRPC.Server.InvokeTest

    def unary(%{text: "crash"}, _stream), do: raise("boom")

    def unary(%{text: "block"}, _stream) do
      linked = spawn_link(fn -> Process.sleep(:infinity) end)
      send(InvokeTest.test_pid(), {:blocked, self(), linked})
      Process.sleep(:infinity)
    end

    def unary(%{text: "headers"} = request, stream) do
      GRPC.Server.set_headers(stream, %{"x-set" => "1"})
      GRPC.Server.send_headers(stream, %{"x-sent" => "2"})
      GRPC.Server.set_headers(stream, %{"x-late" => "3"})
      GRPC.Server.set_trailers(stream, %{"x-trailer" => "4"})
      GRPC.Server.send_headers(stream, %{})
      request
    end

    def unary(request, stream) do
      send(InvokeTest.test_pid(), {:handler, stream})
      request
    end

    def client_stream(requests, _stream) do
      texts = requests |> Stream.map(& &1.text) |> Enum.take_while(&(&1 != "stop"))
      %Message{text: Enum.join(texts)}
    end

    def server_stream(%{text: "fail"} = request, stream) do
      GRPC.Server.send_reply(stream, request)

      raise GRPC.RPCError,
        status: :aborted,
        message: "after a reply",
        details: [%Google.Protobuf.Any{type_url: "type", value: "value"}]
    end

    def server_stream(%{text: "none"}, _stream), do: :ok

    def server_stream(%{text: "count"}, stream) do
      for n <- 1..3 do
        send(InvokeTest.test_pid(), {:producing, n})
        GRPC.Server.send_reply(stream, %Message{text: "#{n}"})
      end
    end

    def server_stream(%{text: "compressed"} = request, stream) do
      GRPC.Server.set_compressor(stream, GRPC.Compressor.Gzip)
      GRPC.Server.send_reply(stream, request)
      GRPC.Server.send_reply(stream, request, compress: false)
    end

    def server_stream(%{text: "leak"} = request, stream) do
      test = InvokeTest.test_pid()

      spawn(fn ->
        send(test, {:stray, self()})

        receive do
          :write -> GRPC.Server.send_reply(stream, request)
        end
      end)
    end

    def server_stream(request, stream) do
      GRPC.Server.send_reply(stream, request)
      GRPC.Server.send_reply(stream, request)
    end

    def bidi(requests, stream) do
      requests
      |> GRPC.Stream.from()
      |> GRPC.Stream.run_with(stream)
    end
  end

  # Reports each callback to the test. `state.on_send` decides what a write does.
  defmodule Transport do
    @behaviour GRPC.Server.Transport

    @impl true
    def send_headers(state, headers) do
      state = record(state, {:headers, headers})

      case state[:headers_error] do
        nil -> {:ok, state}
        reason -> {:error, reason, state}
      end
    end

    @impl true
    def send_message(state, message, opts) do
      state = record(state, {:message, message.text, opts})

      case state.on_send.(message) do
        :ok -> {:ok, state}
        {:error, reason} -> {:error, reason, state}
      end
    end

    @impl true
    def finish(state, status, trailers), do: record(state, {:finish, status, trailers})

    defp record(state, event) do
      send(state.test, event)
      %{state | events: state.events + 1}
    end
  end

  # For calls in a process of their own: `handle_info/2` takes every other
  # message of its process, which would be the test's own assertions.
  defmodule ListeningTransport do
    @behaviour GRPC.Server.Transport

    @impl true
    defdelegate send_headers(state, headers), to: Transport
    @impl true
    defdelegate send_message(state, message, opts), to: Transport
    @impl true
    defdelegate finish(state, status, trailers), to: Transport

    @impl true
    def handle_info(:disconnect, state), do: {:cancel, state}
    def handle_info(:crash, _state), do: raise("handle_info failed")
    def handle_info(_message, state), do: {:ok, state}
  end

  defmodule NoReply do
    @behaviour GRPC.Server.Interceptor

    @impl true
    def init(opts), do: opts

    @impl true
    def call(_request, stream, _next, _opts), do: {:ok, stream, :noreply}
  end

  defmodule NoReplyEndpoint do
    use GRPC.Endpoint

    intercept NoReply
    run Server
  end

  defmodule BadReturn do
    @behaviour GRPC.Server.Interceptor

    @impl true
    def init(opts), do: opts

    @impl true
    def call(_request, _stream, _next, _opts), do: {:error, :nope}
  end

  defmodule BadReturnEndpoint do
    use GRPC.Endpoint

    intercept BadReturn
    run Server
  end

  defmodule Recorder do
    @behaviour GRPC.Server.Interceptor

    @impl true
    def init(name), do: name

    @impl true
    def call(request, stream, next, name) do
      send(GRPC.Server.InvokeTest.test_pid(), {:interceptor, name})
      next.(request, stream)
    end
  end

  defmodule Reject do
    @behaviour GRPC.Server.Interceptor

    @impl true
    def init(opts), do: opts

    @impl true
    def call(_request, _stream, _next, _opts) do
      {:error, RPCError.exception(:permission_denied, "rejected")}
    end
  end

  defmodule Endpoint do
    use GRPC.Endpoint

    intercept Recorder, :endpoint
    run Server, interceptors: [{Recorder, :server}]
  end

  defmodule RejectingEndpoint do
    use GRPC.Endpoint

    intercept Reject
    run Server
  end

  defp context(extra \\ []) do
    {on_send, extra} = Keyword.pop(extra, :on_send, fn _ -> :ok end)
    state = %{test: self(), events: 0, on_send: on_send}
    struct!(Context, [transport: Transport, state: state] ++ extra)
  end

  defp invoke(target, method, request, context \\ context()) do
    GRPC.Server.invoke(target, "/invoke.Service/#{method}", request, context)
  end

  defp messages(texts), do: Enum.map(texts, &%Message{text: &1})

  # The transport callbacks of a finished call, in order.
  defp events do
    receive do
      {:headers, headers} -> [{:headers, headers} | events()]
      {:message, text, _opts} -> [{:message, text} | events()]
      {:finish, status, trailers} -> [{:finish, status, trailers} | events()]
    after
      0 -> []
    end
  end

  defp interceptor_calls do
    receive do
      {:interceptor, name} -> [name | interceptor_calls()]
    after
      0 -> []
    end
  end

  defp wait_for_worker(owner) do
    case Process.info(owner, :monitors) do
      {:monitors, [process: worker]} ->
        worker

      _ ->
        Process.sleep(1)
        wait_for_worker(owner)
    end
  end

  describe "the four shapes" do
    test "unary" do
      assert {:ok, %{events: 3}} = invoke(Server, "Unary", %Message{text: "a"})
      assert events() == [{:headers, %{}}, {:message, "a"}, {:finish, :ok, %{}}]
    end

    test "client streaming takes any enumerable" do
      requests = Map.new([{1, %Message{text: "a"}}]) |> Stream.map(&elem(&1, 1))

      assert {:ok, _state} = invoke(Server, "ClientStream", requests)
      assert events() == [{:headers, %{}}, {:message, "a"}, {:finish, :ok, %{}}]
    end

    test "server streaming" do
      assert {:ok, _state} = invoke(Server, "ServerStream", %Message{text: "a"})

      assert events() ==
               [{:headers, %{}}, {:message, "a"}, {:message, "a"}, {:finish, :ok, %{}}]
    end

    test "bidi takes a list as a stream of messages" do
      assert {:ok, _state} = invoke(Server, "Bidi", messages(["a", "b"]))

      assert events() ==
               [{:headers, %{}}, {:message, "a"}, {:message, "b"}, {:finish, :ok, %{}}]
    end

    test "a request stream is read only as far as the handler reads it" do
      test = self()

      requests =
        Stream.map(messages(["a", "stop", "b"]), fn message ->
          send(test, {:read, message.text})
          message
        end)

      assert {:ok, _state} = invoke(Server, "ClientStream", requests)

      assert_received {:read, "stop"}
      refute_received {:read, "b"}
    end

    test "an error from the request stream ends the call with it" do
      requests =
        Stream.map([1], fn _ -> raise RPCError, status: :invalid_argument, message: "bad" end)

      assert {:error, %RPCError{status: 3, message: "bad"}, _state} =
               invoke(Server, "ClientStream", requests)
    end
  end

  describe "resolution and context" do
    test "method/2 describes a path of an endpoint or a server" do
      for target <- [Server, Endpoint] do
        assert {:ok, %{request: Message, response: Message, grpc_type: :bidirectional_stream}} =
                 GRPC.Server.method(target, "/invoke.Service/Bidi")

        assert GRPC.Server.method(target, "/invoke.Service/bidi") == :error
        assert GRPC.Server.method(target, "/other.Service/Bidi") == :error
      end
    end

    test "an endpoint runs its interceptors before the server's, once each" do
      assert {:ok, _state} = invoke(Endpoint, "Unary", %Message{})
      assert interceptor_calls() == [:endpoint, :server]
      assert_received {:handler, %{endpoint: Endpoint}}
    end

    test "a standalone server runs no interceptors" do
      assert {:ok, _state} = invoke(Server, "Unary", %Message{})
      assert interceptor_calls() == []
      assert_received {:handler, %{endpoint: nil}}
    end

    test "the handler sees the call and the context" do
      deadline = System.monotonic_time(:millisecond) + 60_000
      metadata = %{"authorization" => "token", "x-bytes-bin" => "AQI"}
      peer = {{127, 0, 0, 1}, 1234}

      context =
        context(deadline: deadline, metadata: metadata, peer: peer, cert: "der", local: :local)

      assert {:ok, _state} = invoke(Server, "Unary", %Message{}, context)

      assert_received {:handler, stream}
      assert stream.server == Server
      assert stream.service_name == "invoke.Service"
      assert stream.method_name == "Unary"
      assert stream.grpc_type == :unary
      assert stream.request_mod == Message
      assert stream.response_mod == Message
      assert stream.deadline == deadline
      assert stream.local == :local
      assert stream.http_request_headers == metadata
      assert GRPC.Stream.get_headers(stream)["x-bytes-bin"] == <<1, 2>>
      assert stream.adapter.get_peer(stream.payload) == peer
      assert stream.adapter.get_cert(stream.payload) == "der"
      assert is_binary(stream.request_id)

      assert {:ok, _state} = invoke(Server, "Unary", %Message{})
      assert_received {:handler, %{request_id: other_id}}
      assert other_id != stream.request_id
    end

    test "unknown procedures are unimplemented and create no atoms" do
      name = "Nope#{System.unique_integer([:positive])}"

      for target <- [Server, Endpoint],
          path <- ["/invoke.Service/#{name}", "/#{name}/Unary", name, "/invoke.Service/unary"] do
        assert {:error, %RPCError{status: 12} = error, _state} =
                 GRPC.Server.invoke(target, path, nil, context())

        assert events() == [{:headers, %{}}, {:finish, {:error, error}, %{}}]
      end

      assert_raise ArgumentError, fn -> String.to_existing_atom(name) end
    end

    test "a declared method without a handler is unimplemented" do
      assert {:error, %RPCError{status: 12}, _state} = invoke(Endpoint, "Missing", %Message{})
      assert interceptor_calls() == []
    end
  end

  describe "response state" do
    test "headers are sent once and trailers go to finish" do
      assert {:error, %RPCError{status: 13}, _state} =
               invoke_logged("Unary", %Message{text: "headers"})

      assert [
               {:headers, %{"x-set" => "1", "x-sent" => "2"}},
               {:finish, {:error, _}, %{"x-trailer" => "4"}}
             ] = events()
    end

    test "the chosen compressor reaches each write" do
      assert {:ok, _state} = invoke(Server, "ServerStream", %Message{text: "compressed"})

      assert_received {:message, _, first}
      assert_received {:message, _, second}
      assert first[:compressor] == GRPC.Compressor.Gzip
      assert first[:timeout] == :infinity
      assert second[:compressor] == nil
    end
  end

  describe "errors" do
    test "a rejecting interceptor ends the call before the handler" do
      assert {:error, %RPCError{status: 7, message: "rejected"}, _state} =
               invoke(RejectingEndpoint, "Unary", %Message{})

      refute_received {:handler, _}
    end

    test "a failure after a reply keeps the reply and the error details" do
      assert {:error, %RPCError{status: 10, details: [detail]} = error, _state} =
               invoke(Server, "ServerStream", %Message{text: "fail"})

      assert detail.type_url == "type"

      assert events() ==
               [{:headers, %{}}, {:message, "fail"}, {:finish, {:error, error}, %{}}]
    end

    test "an unexpected return is UNKNOWN, logged and finished once" do
      {result, log} = with_log(fn -> invoke(BadReturnEndpoint, "Unary", %Message{}) end)

      assert {:error, %RPCError{status: 2} = error, _state} = result
      assert log =~ "Unexpected return from the RPC: {:error, :nope}"
      assert events() == [{:headers, %{}}, {:finish, {:error, error}, %{}}]
    end

    test "an unexpected exception is UNKNOWN and logged" do
      log =
        capture_log(fn ->
          assert {:error, %RPCError{status: 2, message: "Internal Server Error"}, _state} =
                   invoke(Server, "Unary", %Message{text: "crash"})
        end)

      assert log =~ "boom"
    end
  end

  describe "slow writes and early ends" do
    test "a blocked write blocks the handler" do
      # The transport runs in the test process, so it can look for the next reply.
      on_send = fn
        %{text: "1"} ->
          assert_receive {:producing, 1}
          refute_receive {:producing, 2}, 50

        _ ->
          :ok
      end

      context =
        context(
          on_send: fn message ->
            on_send.(message)
            :ok
          end
        )

      assert {:ok, _state} = invoke(Server, "ServerStream", %Message{text: "count"}, context)
      assert_received {:producing, 3}
    end

    for {reason, status} <- [closed: 1, timeout: 4] do
      test "a write that fails with #{reason} stops the handler" do
        context = context(on_send: fn _ -> {:error, unquote(reason)} end)

        assert {:error, %RPCError{status: unquote(status)}, _state} =
                 invoke(Server, "ServerStream", %Message{text: "count"}, context)

        assert_received {:producing, 1}
        refute_received {:producing, 2}
        assert [{:headers, _}, {:message, "1"}, {:finish, {:error, _}, _}] = events()
      end
    end

    test "a deadline kills the handler and what is linked to it" do
      context = context(deadline: System.monotonic_time(:millisecond) + 50)

      assert {:error, %RPCError{status: 4}, _state} =
               invoke(Server, "Unary", %Message{text: "block"}, context)

      # `handle_info/2` took the handler's report, so look at what it left.
      assert [{:headers, _}, {:finish, {:error, _}, _}] = events()
    end

    test "a passed deadline ends the call without running the handler" do
      context = context(deadline: System.monotonic_time(:millisecond) - 1)

      assert {:error, %RPCError{status: 4}, _state} =
               invoke(Server, "Unary", %Message{}, context)

      refute_received {:handler, _}
      assert [{:headers, _}, {:finish, {:error, _}, _}] = events()
    end

    test "a write that outlasts the deadline ends the call" do
      on_send = fn _ -> Process.sleep(60) end
      context = context(on_send: on_send, deadline: System.monotonic_time(:millisecond) + 30)

      assert {:error, %RPCError{status: 4}, _state} =
               invoke(Server, "ServerStream", %Message{text: "count"}, context)

      refute_received {:producing, 2}
    end

    for {message, status} <- [disconnect: 1, crash: 2] do
      test "handle_info/2 on #{message} ends the call and its processes" do
        test = self()
        context = %{context() | transport: ListeningTransport}

        {owner, log} =
          with_log(fn ->
            owner = spawn_link(fn -> report_blocked_call(test, context) end)
            worker = wait_for_worker(owner)
            monitors = Enum.map([worker | wait_for_link(worker)], &Process.monitor/1)

            send(owner, unquote(message))

            assert_receive {:result, {:error, %RPCError{status: unquote(status)}, _state}}

            for monitor <- monitors do
              assert_receive {:DOWN, ^monitor, _, _, _}
            end

            owner
          end)

        assert Process.alive?(owner)
        assert unquote(message) == :disconnect or log =~ "handle_info failed"
        assert [{:headers, _}, {:finish, {:error, _}, _}] = events()
      end
    end

    for {shape, target, method, text} <- [
          {"an empty response stream", Server, "ServerStream", "none"},
          {"a call without a reply", NoReplyEndpoint, "Unary", ""}
        ] do
      test "headers that fail to send fail #{shape}" do
        context = context()
        context = %{context | state: Map.put(context.state, :headers_error, :closed)}

        assert {:error, %RPCError{status: 1} = error, _state} =
                 invoke(unquote(target), unquote(method), %Message{text: unquote(text)}, context)

        assert events() == [{:headers, %{}}, {:finish, {:error, error}, %{}}]
      end
    end

    test "the handler dies with the process that called invoke" do
      context = context()
      owner = spawn(fn -> invoke(Server, "Unary", %Message{text: "block"}, context) end)
      worker = wait_for_worker(owner)

      monitor = Process.monitor(worker)
      Process.exit(owner, :kill)
      assert_receive {:DOWN, ^monitor, _, _, :killed}
    end

    test "a process that outlives the call cannot write, and exits" do
      assert {:ok, _state} = invoke(Server, "ServerStream", %Message{text: "leak"})
      assert_receive {:stray, stray}

      monitor = Process.monitor(stray)
      send(stray, :write)

      assert_receive {:DOWN, ^monitor, _, _, :shutdown}
      assert [{:headers, _}, {:finish, :ok, _}] = events()
    end
  end

  describe "telemetry" do
    setup do
      test = self()
      id = {__MODULE__, test}

      events =
        for event <- [:start, :stop, :exception, :abort] do
          GRPC.Telemetry.server_rpc_prefix() ++ [event]
        end

      :telemetry.attach_many(
        id,
        events,
        fn event, _measurements, %{server: server, stream: stream}, _config ->
          # Handlers are global; other tests run their own calls meanwhile.
          if server == Server and test in [self() | Process.get(:"$callers", [])] do
            send(test, {:telemetry, List.last(event), stream.request_id})
          end
        end,
        nil
      )

      on_exit(fn -> :telemetry.detach(id) end)
    end

    test "each call has one span" do
      assert {:ok, _state} = invoke(Server, "Unary", %Message{})

      assert_received {:telemetry, :start, request_id}
      assert_received {:telemetry, :stop, ^request_id}
      refute_received {:telemetry, _, _}
    end

    test "a killed call publishes an abort" do
      context = context(deadline: System.monotonic_time(:millisecond) + 20)

      assert {:error, _, _} = invoke(Server, "Unary", %Message{text: "block"}, context)

      assert_received {:telemetry, :start, request_id}
      assert_received {:telemetry, :abort, ^request_id}
      refute_received {:telemetry, _, _}
    end
  end

  defp report_blocked_call(test, context) do
    send(test, {:result, invoke(Server, "Unary", %Message{text: "block"}, context)})
    Process.sleep(:infinity)
  end

  defp wait_for_link(worker) do
    case Process.info(worker, :links) do
      {:links, []} ->
        Process.sleep(1)
        wait_for_link(worker)

      {:links, links} ->
        links
    end
  end

  defp invoke_logged(method, request) do
    {result, _log} = with_log(fn -> invoke(Server, method, request) end)
    result
  end
end
