defmodule GRPC.Integration.ClientRetryTest do
  use ExUnit.Case, async: true

  import Bitwise

  alias GRPC.Client.Adapters.{Gun, Mint}
  alias GRPC.Client.ServiceConfig

  @unknown GRPC.Status.unknown()
  @unavailable GRPC.Status.unavailable()
  @internal GRPC.Status.internal()
  @cancelled GRPC.Status.cancelled()
  @deadline_exceeded GRPC.Status.deadline_exceeded()

  # `script.(attempt)` says how the server answers that attempt.
  defmodule Handler do
    def init(req, {test, counter, script}) do
      {:ok, _, req} = :cowboy_req.read_body(req)
      attempt = :counters.get(counter, 1) + 1
      :counters.add(counter, 1, 1)
      send(test, {:attempt, attempt, :cowboy_req.headers(req)})
      {:ok, respond(script.(attempt), req), nil}
    end

    defp headers(extra),
      do: Map.merge(%{"content-type" => "application/grpc+proto"}, extra)

    defp respond({:trailers_only, status, extra}, req) do
      :cowboy_req.reply(200, headers(Map.put(extra, "grpc-status", "#{status}")), "", req)
    end

    defp respond({:headers_then_error, status, extra}, req) do
      req = :cowboy_req.stream_reply(200, headers(extra), req)
      :ok = :cowboy_req.stream_trailers(%{"grpc-status" => "#{status}"}, req)
      req
    end

    defp respond(:ok, req) do
      reply = Protobuf.encode(%Helloworld.HelloReply{message: "hello"})
      req = :cowboy_req.stream_reply(200, headers(%{}), req)
      :ok = :cowboy_req.stream_body(<<0, byte_size(reply)::32, reply::binary>>, :nofin, req)
      :ok = :cowboy_req.stream_trailers(%{"grpc-status" => "0"}, req)
      req
    end

    defp respond(:hang, req) do
      Process.sleep(2_000)
      respond(:ok, req)
    end
  end

  defmodule Interceptor do
    @behaviour GRPC.Client.Interceptor
    def init(opts), do: opts

    def call(stream, request, next, test) do
      send(test, :intercepted)
      next.(stream, request)
    end
  end

  defmodule Unavailable do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(%{name: name}, _stream) do
      send(String.to_existing_atom(name), :served)
      raise GRPC.RPCError, status: :unavailable, message: "not yet"
    end
  end

  for adapter <- [Gun, Mint] do
    describe "#{inspect(adapter)}" do
      @describetag adapter: adapter

      test "retries a trailers-only failure below the interceptors", context do
        channel =
          serve(context, &fail_first(&1, 2),
            default_service_config: config(),
            interceptors: [{Interceptor, self()}]
          )

        assert {:ok, %{message: "hello"}} = hello(channel)

        assert [nil, "1", "2"] ==
                 for(headers <- attempts(3), do: headers["grpc-previous-rpc-attempts"])

        assert_received :intercepted
        refute_received :intercepted
      end

      test "does not retry without a policy", context do
        channel = serve(context, &fail_first(&1, 1))

        assert {:error, %GRPC.RPCError{status: @unavailable}} = hello(channel)
        attempts(1)
      end

      test "does not retry another status", context do
        channel =
          serve(context, fn _ -> {:trailers_only, @internal, %{}} end,
            default_service_config: config()
          )

        assert {:error, %GRPC.RPCError{status: @internal}} = hello(channel)
        attempts(1)
      end

      test "does not retry once headers arrived, even without metadata", context do
        channel =
          serve(context, fn _ -> {:headers_then_error, @unavailable, %{}} end,
            default_service_config: config()
          )

        assert {:error, %GRPC.RPCError{status: @unavailable}} = hello(channel)
        attempts(1)
      end

      test "returns the last error and its metadata after the last attempt", context do
        channel =
          serve(
            context,
            &{:trailers_only, @unavailable, %{"x-attempt" => "#{&1}"}},
            default_service_config: config(%{"maxAttempts" => 10})
          )

        assert {:error, %GRPC.RPCError{status: @unavailable}, %{trailers: %{}} = metadata} =
                 hello(channel, return_headers: true, return_error_metadata: true)

        assert inspect(metadata) =~ "ErrorMetadata"
        assert metadata.trailers["x-attempt"] == "5"
        attempts(5)
      end

      test "honours a lower attempt limit of the channel", context do
        channel =
          serve(context, &fail_first(&1, 9),
            default_service_config: config(),
            max_retry_attempts: 2
          )

        assert {:error, %GRPC.RPCError{}} = hello(channel)
        attempts(2)
      end

      test "sends an oversized request once", context do
        channel =
          serve(context, &fail_first(&1, 1),
            default_service_config: config(),
            retry_buffer_size: 16
          )

        assert {:error, %GRPC.RPCError{status: @unavailable}} =
                 hello(channel, [], String.duplicate("x", 100))

        assert {:ok, _} = hello(channel, [], String.duplicate("x", 100))
        attempts(2)
      end

      test "waits as the server's pushback says", context do
        channel =
          serve(
            context,
            fn
              1 -> {:trailers_only, @unavailable, %{"grpc-retry-pushback-ms" => "150"}}
              _ -> :ok
            end,
            default_service_config: config()
          )

        {elapsed, result} = :timer.tc(fn -> hello(channel) end, :millisecond)
        assert {:ok, _} = result
        assert elapsed >= 150
        attempts(2)
      end

      for value <- ["-1", "soon", "1.5", ""] do
        test "stops on the pushback #{inspect(value)}", context do
          channel =
            serve(
              context,
              fn _ ->
                {:trailers_only, @unavailable, %{"grpc-retry-pushback-ms" => unquote(value)}}
              end,
              default_service_config: config()
            )

          assert {:error, %GRPC.RPCError{status: @unavailable}} = hello(channel)
          attempts(1)
        end
      end

      test "ends at the deadline during a backoff", context do
        channel =
          serve(context, &fail_first(&1, 9),
            default_service_config: config(%{"initialBackoff" => "5s", "maxBackoff" => "5s"})
          )

        {elapsed, result} = :timer.tc(fn -> hello(channel, timeout: 300) end, :millisecond)

        assert {:error, %GRPC.RPCError{status: @deadline_exceeded}} = result
        assert elapsed in 300..2_000
        attempts(1)
      end

      test "sends what is left of the deadline with each attempt", context do
        channel =
          serve(context, &fail_first(&1, 1),
            default_service_config: config(%{"initialBackoff" => "0.3s", "maxBackoff" => "0.3s"})
          )

        assert {:ok, _} = hello(channel, timeout: 2_000)
        [first, second] = for headers <- attempts(2), do: timeout_ms(headers["grpc-timeout"])
        assert first == 2_000
        assert second in 1_000..1_800
      end

      test "bounds a later attempt by the same deadline", context do
        channel =
          serve(
            context,
            fn
              1 -> {:trailers_only, @unavailable, %{}}
              _ -> :hang
            end,
            default_service_config: config()
          )

        {elapsed, result} = :timer.tc(fn -> hello(channel, timeout: 300) end, :millisecond)

        assert {:error, %GRPC.RPCError{status: @deadline_exceeded}} = result
        assert elapsed < 1_500
        attempts(2)
      end

      test "a cancel ends a backoff", context do
        channel =
          serve(context, &fail_first(&1, 9),
            default_service_config: config(%{"initialBackoff" => "5s", "maxBackoff" => "5s"})
          )

        test = self()

        caller =
          Task.async(fn -> hello(channel, on_request: &send(test, {:cancel, &1})) end)

        assert_receive {:cancel, cancel}
        assert_receive {:attempt, 1, _}
        Process.sleep(100)
        cancel.()

        assert {:error, %GRPC.RPCError{status: @cancelled}} = Task.await(caller, 1_000)
        refute_received {:attempt, 2, _}
      end

      test "a cancel reaches a later attempt", context do
        channel =
          serve(
            context,
            fn
              1 -> {:trailers_only, @unavailable, %{}}
              _ -> :hang
            end,
            default_service_config: config()
          )

        test = self()

        caller =
          Task.async(fn -> hello(channel, on_request: &send(test, {:cancel, &1})) end)

        assert_receive {:cancel, cancel}
        assert_receive {:attempt, 2, _}, 1_000
        cancel.()

        assert {:error, %GRPC.RPCError{status: @cancelled}} = Task.await(caller, 1_000)
      end

      test "stops retrying when the channel's tokens run low", context do
        channel =
          serve(context, &fail_first(&1, 100),
            default_service_config:
              Map.put(config(), "retryThrottling", %{"maxTokens" => 6, "tokenRatio" => 1})
          )

        for _ <- 1..3, do: assert({:error, _} = hello(channel))

        # 6 tokens: two retries for the first call, then none while at 3 or less.
        attempts(5)
      end

      test "reports success to telemetry after a retried failure", context do
        channel = serve(context, &fail_first(&1, 1), default_service_config: config())
        handler = "retry-#{inspect(make_ref())}"
        test = self()

        :telemetry.attach(
          handler,
          [:grpc, :client, :rpc, :stop],
          fn _, _, metadata, _ ->
            if self() == test do
              send(test, {:stop, metadata})
            end
          end,
          nil
        )

        on_exit(fn -> :telemetry.detach(handler) end)

        assert {:ok, _} = hello(channel)
        assert_receive {:stop, metadata}
        refute Map.has_key?(metadata, :failure_stage)
        refute_received {:stop, _}
      end

      test "returns each pool lease", context do
        channel =
          serve(context, &fail_first(&1, 2),
            default_service_config: config(),
            pool: %{size: 1, max_overflow: 0, max_streams: 1, health_check_enabled: false}
          )

        assert {:ok, _} = hello(channel, timeout: 1_000)
        assert {:ok, _} = hello(channel, timeout: 1_000)
        attempts(4)
      end

      test "retries a failure raised by a GRPC server", %{adapter: adapter} do
        name = :"retry_test_#{System.unique_integer([:positive])}"
        Process.register(self(), name)
        {:ok, _, port} = GRPC.Server.start(Unavailable, 0)
        on_exit(fn -> GRPC.Server.stop(Unavailable) end)
        channel = connect(port, adapter, default_service_config: config())

        assert {:error, %GRPC.RPCError{status: @unavailable}} =
                 hello(channel, [], Atom.to_string(name))

        for _ <- 1..3, do: assert_received(:served)
        refute_received :served
      end

      test "retries a reset that precedes the headers", %{adapter: adapter} do
        port = raw_server([:reset, :reset, :ok])
        channel = connect(port, adapter, default_service_config: config())

        assert {:ok, %{message: ""}} = hello(channel)
        for attempt <- 1..3, do: assert_received({:raw_attempt, ^attempt})
      end

      test "does not retry a reset that follows the headers", %{adapter: adapter} do
        port = raw_server([:headers_then_reset, :ok])
        channel = connect(port, adapter, default_service_config: config())

        assert {:error, %GRPC.RPCError{status: @unavailable}} = hello(channel)
        assert_received {:raw_attempt, 1}
        refute_receive {:raw_attempt, 2}, 200
      end

      test "does not retry a status-less block that ends the stream", %{adapter: adapter} do
        port = raw_server([:end_without_status, :ok])

        channel =
          connect(port, adapter,
            default_service_config: config(%{"retryableStatusCodes" => ["UNKNOWN"]})
          )

        assert {:error, %GRPC.RPCError{status: @unknown}} = hello(channel)
        assert_received {:raw_attempt, 1}
        refute_receive {:raw_attempt, 2}, 200
      end

      for loss <- [:close, :goaway_close] do
        test "retries after #{loss} before the headers", %{adapter: adapter} do
          port = raw_server([unquote(loss), :ok])

          # Gun reports a lost connection as INTERNAL, Mint as UNAVAILABLE.
          code =
            case adapter do
              Gun -> "INTERNAL"
              Mint -> "UNAVAILABLE"
            end

          overrides = %{
            "initialBackoff" => "1s",
            "maxBackoff" => "1s",
            "retryableStatusCodes" => [code]
          }

          channel = connect(port, adapter, default_service_config: config(overrides))

          assert {:ok, %{message: ""}} = hello(channel, timeout: 5_000)
          assert_received {:raw_attempt, 1}
          assert_received {:raw_attempt, 2}
        end
      end

      test "follows the service config the resolver sends", %{adapter: adapter} do
        port = raw_server(List.duplicate(:reset, 20))

        channel =
          connect(port, adapter, default_service_config: config(%{"maxAttempts" => 2}))

        assert attempts_of_one_call(channel) == 2

        resolve(channel, port, ServiceConfig.parse(Jason.encode!(config())))
        assert attempts_of_one_call(channel) == 3

        resolve(channel, port, ServiceConfig.parse("{}"))
        assert attempts_of_one_call(channel) == 1

        resolve(channel, port, nil)
        assert attempts_of_one_call(channel) == 2
      end

      test "stops on a repeated pushback", %{adapter: adapter} do
        port = raw_server([:two_pushbacks, :ok])
        channel = connect(port, adapter, default_service_config: config())

        assert {:error, %GRPC.RPCError{status: @unavailable}} = hello(channel)
        assert_received {:raw_attempt, 1}
        refute_receive {:raw_attempt, 2}, 200
      end
    end
  end

  defp config(overrides \\ %{}) do
    policy =
      Map.merge(
        %{
          "maxAttempts" => 3,
          "initialBackoff" => "0.01s",
          "maxBackoff" => "0.05s",
          "backoffMultiplier" => 2,
          "retryableStatusCodes" => ["UNAVAILABLE"]
        },
        overrides
      )

    %{"methodConfig" => [%{"name" => [%{}], "retryPolicy" => policy}]}
  end

  defp fail_first(attempt, failures) when attempt <= failures,
    do: {:trailers_only, @unavailable, %{}}

  defp fail_first(_attempt, _failures), do: :ok

  defp serve(%{adapter: adapter}, script, opts \\ []) do
    ref = {__MODULE__, make_ref()}
    state = {self(), :counters.new(1, []), script}
    dispatch = :cowboy_router.compile([{:_, [{:_, Handler, state}]}])
    {:ok, _} = :cowboy.start_clear(ref, [port: 0], %{env: %{dispatch: dispatch}})
    on_exit(fn -> :cowboy.stop_listener(ref) end)
    connect(:ranch.get_port(ref), adapter, opts)
  end

  defp connect(port, adapter, opts) do
    {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", [adapter: adapter] ++ opts)
    on_exit(fn -> GRPC.Stub.disconnect(channel) end)
    channel
  end

  defp hello(channel, opts \\ [], name \\ "caller"),
    do: Helloworld.Greeter.Stub.say_hello(channel, %Helloworld.HelloRequest{name: name}, opts)

  # Asserts that the server saw exactly `count` attempts and returns their headers.
  defp attempts(count) do
    headers =
      for attempt <- 1..count do
        assert_receive {:attempt, ^attempt, headers}, 1_000
        headers
      end

    next = count + 1
    refute_receive {:attempt, ^next, _}, 100
    headers
  end

  # Sends the update a background resolver would send.
  defp resolve(channel, port, service_config) do
    [{pid, _}] =
      Registry.lookup(GRPC.Client.Registry, {GRPC.Client.Connection, channel.ref})

    addresses = [%{address: "localhost", port: port}]
    result = {:ok, %{addresses: addresses, service_config: service_config}}
    send(pid, {:resolver_update, result})
    :sys.get_state(pid)
  end

  defp attempts_of_one_call(channel) do
    assert {:error, %GRPC.RPCError{status: @unavailable}} = hello(channel)
    count_raw_attempts(0)
  end

  defp count_raw_attempts(count) do
    receive do
      {:raw_attempt, _} -> count_raw_attempts(count + 1)
    after
      50 -> count
    end
  end

  defp timeout_ms(value) do
    {number, unit} = Integer.parse(value)
    number * Map.fetch!(%{"m" => 1, "S" => 1_000}, unit)
  end

  @preface "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"

  # An HTTP/2 peer that answers the nth request it gets with the nth step.
  defp raw_server(steps) do
    {:ok, listener} = :gen_tcp.listen(0, [:binary, active: false, reuseaddr: true])
    {:ok, port} = :inet.port(listener)
    test = self()

    server = spawn(fn -> raw_accept(listener, test, steps, 1) end)

    on_exit(fn -> Process.exit(server, :kill) end)
    port
  end

  defp raw_accept(listener, test, steps, attempt) do
    # The listener closes with the test.
    with {:ok, socket} <- :gen_tcp.accept(listener),
         {:ok, @preface} <- :gen_tcp.recv(socket, byte_size(@preface), 5_000) do
      :ok = :gen_tcp.send(socket, frame(4, 0, 0, <<>>))
      {steps, attempt} = raw_loop(socket, test, steps, attempt)
      raw_accept(listener, test, steps, attempt)
    end
  end

  # Returns what is left when the connection ends.
  defp raw_loop(socket, test, steps, attempt) do
    case :gen_tcp.recv(socket, 9) do
      {:ok, <<size::24, type, flags, _::1, stream::31>>} ->
        if size > 0, do: {:ok, _} = :gen_tcp.recv(socket, size)

        cond do
          type == 4 and (flags &&& 1) == 0 ->
            :ok = :gen_tcp.send(socket, frame(4, 1, 0, <<>>))
            raw_loop(socket, test, steps, attempt)

          type in [0, 1] and (flags &&& 1) == 1 ->
            send(test, {:raw_attempt, attempt})
            [step | steps] = steps

            case step do
              :close ->
                :gen_tcp.close(socket)
                {steps, attempt + 1}

              :goaway_close ->
                :ok = :gen_tcp.send(socket, frame(7, 0, 0, <<0::32, 0::32>>))
                :gen_tcp.close(socket)
                {steps, attempt + 1}

              _ ->
                :ok = :gen_tcp.send(socket, raw_reply(step, stream))
                raw_loop(socket, test, steps, attempt + 1)
            end

          true ->
            raw_loop(socket, test, steps, attempt)
        end

      {:error, _} ->
        {steps, attempt}
    end
  end

  defp raw_reply(:reset, stream), do: frame(3, 0, stream, <<7::32>>)

  defp raw_reply(:headers_then_reset, stream),
    do: [frame(1, 4, stream, response_headers()), frame(3, 0, stream, <<7::32>>)]

  defp raw_reply(:end_without_status, stream), do: frame(1, 5, stream, response_headers())

  defp raw_reply(:two_pushbacks, stream) do
    block = [
      response_headers(),
      literal("grpc-status", "14"),
      literal("grpc-retry-pushback-ms", "1"),
      literal("grpc-retry-pushback-ms", "1")
    ]

    frame(1, 5, stream, IO.iodata_to_binary(block))
  end

  defp raw_reply(:ok, stream) do
    [
      frame(1, 4, stream, response_headers()),
      frame(0, 0, stream, <<0, 0::32>>),
      frame(1, 5, stream, literal("grpc-status", "0"))
    ]
  end

  defp response_headers, do: <<0x88>> <> literal("content-type", "application/grpc")

  defp literal(name, value),
    do: <<0, byte_size(name), name::binary, byte_size(value), value::binary>>

  defp frame(type, flags, stream, payload),
    do: <<byte_size(payload)::24, type, flags, 0::1, stream::31, payload::binary>>
end
