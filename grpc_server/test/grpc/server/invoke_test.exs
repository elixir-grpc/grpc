defmodule GRPC.Server.InvokeTest do
  use ExUnit.Case, async: true

  import ExUnit.CaptureLog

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

    def unary(%{text: "crash"}, _stream), do: raise("boom")

    def unary(request, stream) do
      send(self(), {:handler, stream})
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

  defmodule Recorder do
    @behaviour GRPC.Server.Interceptor

    @impl true
    def init(name), do: name

    @impl true
    def call(request, stream, next, name) do
      send(self(), {:interceptor, name})
      next.(request, stream)
    end
  end

  defmodule Reject do
    @behaviour GRPC.Server.Interceptor

    @impl true
    def init(opts), do: opts

    @impl true
    def call(_request, _stream, _next, _opts) do
      {:error, GRPC.RPCError.exception(:permission_denied, "rejected")}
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

  defmodule CallLocal do
    @behaviour GRPC.Server.Interceptor

    @impl true
    def init(opts), do: opts

    @impl true
    def call(request, stream, next, _opts), do: stream.local.(request, stream, next)
  end

  defmodule LocalEndpoint do
    use GRPC.Endpoint

    intercept CallLocal
    run Server
  end

  defp context(extra \\ %{}) do
    test = self()

    send_reply = fn stream, reply, _opts ->
      send(test, {:reply, reply})
      stream
    end

    Map.merge(%{__interface__: %{send_reply: send_reply}}, extra)
  end

  defp invoke(target, method, request, context \\ context()) do
    GRPC.Server.invoke(target, "/invoke.Service/#{method}", request, context)
  end

  defp messages(texts), do: Enum.map(texts, &%Message{text: &1})

  defp replies do
    receive do
      {:reply, reply} -> [reply.text | replies()]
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

  describe "the four shapes" do
    test "unary returns the reply without sending it" do
      request = %Message{text: "a"}

      assert {:ok, %GRPC.Server.Stream{}, ^request} = invoke(Server, "Unary", request)
      assert replies() == []
    end

    test "client streaming takes any enumerable and returns one reply" do
      requests = Map.new([{1, %Message{text: "a"}}]) |> Stream.map(&elem(&1, 1))

      assert {:ok, _stream, %Message{text: "a"}} = invoke(Server, "ClientStream", requests)
    end

    test "server streaming sends replies and then completes" do
      assert {:ok, %GRPC.Server.Stream{}} = invoke(Server, "ServerStream", %Message{text: "a"})
      assert replies() == ["a", "a"]
    end

    test "bidi takes a list as a stream of messages" do
      assert {:ok, _stream} = invoke(Server, "Bidi", messages(["a", "b"]))
      assert replies() == ["a", "b"]
    end

    test "a request stream is read only as far as the handler reads it" do
      test = self()

      requests =
        Stream.map(messages(["a", "stop", "b"]), fn message ->
          send(test, {:read, message.text})
          message
        end)

      assert {:ok, _stream, %Message{text: "a"}} = invoke(Server, "ClientStream", requests)

      assert_received {:read, "stop"}
      refute_received {:read, "b"}
    end

    test "an unread request stream is never enumerated" do
      requests = Stream.map([1], fn _ -> raise "read" end)

      assert {:error, %GRPC.RPCError{}} = invoke(RejectingEndpoint, "Bidi", requests)
    end
  end

  describe "resolution and context" do
    test "an endpoint runs its interceptors before the server's, once each" do
      assert {:ok, stream, _reply} = invoke(Endpoint, "Unary", %Message{})
      assert stream.endpoint == Endpoint
      assert interceptor_calls() == [:endpoint, :server]
    end

    test "a standalone server runs no interceptors" do
      assert {:ok, %{endpoint: nil}, _reply} = invoke(Server, "Unary", %Message{})
      assert interceptor_calls() == []
    end

    test "the runtime describes the call and keeps the caller's context" do
      deadline = System.monotonic_time(:millisecond) + 60_000
      headers = %{"authorization" => "token"}

      context =
        context(%{deadline: deadline, http_request_headers: headers, service_name: "other"})

      assert {:ok, _stream, _reply} = invoke(Server, "Unary", %Message{}, context)

      assert_received {:handler, stream}
      assert stream.server == Server
      assert stream.service_name == "invoke.Service"
      assert stream.method_name == "Unary"
      assert stream.grpc_type == :unary
      assert stream.request_mod == Message
      assert stream.response_mod == Message
      assert stream.deadline == deadline
      assert stream.http_request_headers == headers
      assert is_binary(stream.request_id)

      assert {:ok, %{request_id: other_id}, _reply} = invoke(Server, "Unary", %Message{})
      assert other_id != stream.request_id
    end

    test "headers and trailers reach the caller's adapter" do
      stream = GRPC.Server.Test.build_stream(Server, :Unary)

      set_both = fn request, stream, next ->
        GRPC.Server.set_headers(stream, %{"x-header" => "1"})
        GRPC.Server.set_trailers(stream, %{"x-trailer" => "2"})
        next.(request, stream)
      end

      context = %{adapter: stream.adapter, payload: stream.payload, local: set_both}

      assert {:ok, _stream, _reply} = invoke(LocalEndpoint, "Unary", %Message{}, context)
      assert GRPC.Server.Test.response_headers(stream) == %{"x-header" => "1"}
      assert GRPC.Server.Test.response_trailers(stream) == %{"x-trailer" => "2"}
    end

    test "unknown procedures are unimplemented and create no atoms" do
      name = "Nope#{System.unique_integer([:positive])}"

      for target <- [Server, Endpoint],
          path <- ["/invoke.Service/#{name}", "/#{name}/Unary", name, "/invoke.Service/unary"] do
        assert {:error, %GRPC.RPCError{status: 12}} =
                 GRPC.Server.invoke(target, path, %Message{}, context())
      end

      assert_raise ArgumentError, fn -> String.to_existing_atom(name) end
    end

    test "a declared method without a handler is unimplemented" do
      assert {:error, %GRPC.RPCError{status: 12}} = invoke(Endpoint, "Missing", %Message{})
      assert interceptor_calls() == []
    end
  end

  describe "errors" do
    test "a rejecting interceptor ends the call before the handler" do
      assert {:error, %GRPC.RPCError{status: 7, message: "rejected"}} =
               invoke(RejectingEndpoint, "Unary", %Message{})

      refute_received {:handler, _}
    end

    test "a failure after a reply keeps the reply and the error details" do
      assert {:error, %GRPC.RPCError{status: 10, message: "after a reply", details: [detail]}} =
               invoke(Server, "ServerStream", %Message{text: "fail"})

      assert detail.type_url == "type"
      assert replies() == ["fail"]
    end

    test "an unexpected exception is returned with its stacktrace" do
      log =
        capture_log(fn ->
          assert {:error, %{kind: :error, reason: %RuntimeError{}, stack: [_ | _]}} =
                   invoke(Server, "Unary", %Message{text: "crash"})
        end)

      assert log =~ "boom"
    end
  end

  describe "telemetry" do
    setup do
      test = self()
      id = {__MODULE__, test}

      events =
        for event <- [:start, :stop, :exception] do
          GRPC.Telemetry.server_rpc_prefix() ++ [event]
        end

      :telemetry.attach_many(
        id,
        events,
        fn event, _measurements, %{server: server, stream: stream}, _config ->
          # Handlers are global; other tests run their own calls meanwhile.
          if self() == test and server == Server do
            send(test, {:telemetry, List.last(event), stream.request_id})
          end
        end,
        nil
      )

      on_exit(fn -> :telemetry.detach(id) end)
    end

    test "each call has one span" do
      assert {:ok, %{request_id: request_id}, _reply} = invoke(Server, "Unary", %Message{})

      assert_received {:telemetry, :start, ^request_id}
      assert_received {:telemetry, :stop, ^request_id}
      refute_received {:telemetry, _, _}
    end

    test "a failed call ends its span with an exception" do
      assert {:error, _} = invoke(Server, "ServerStream", %Message{text: "fail"})

      assert_received {:telemetry, :start, request_id}
      assert_received {:telemetry, :exception, ^request_id}
      refute_received {:telemetry, _, _}
    end
  end
end
