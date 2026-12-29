defmodule GRPC.Integration.ClientErrorMetadataTest do
  use GRPC.Integration.TestCase

  import ExUnit.CaptureLog

  alias GRPC.Client.ErrorMetadata
  alias Routeguide.{Feature, Point, Rectangle, RouteNote}
  alias Routeguide.RouteGuide.Stub

  @secret "s3cr3t-session-token"
  @both [return_headers: true, return_error_metadata: true]

  defmodule Server do
    use GRPC.Server, service: Routeguide.RouteGuide.Service

    @secret "s3cr3t-session-token"

    # `latitude: 1` sends the headers on their own before the failure. Else the
    # response is a single block, which this server sends only without custom
    # headers.
    def get_feature(%{latitude: 1}, stream) do
      put_metadata(stream)
      GRPC.Server.send_headers(stream, %{})
      deny()
    end

    # Outlasts the client's timeout.
    def get_feature(%{latitude: 3}, _stream) do
      Process.sleep(500)
      deny()
    end

    def get_feature(_point, stream) do
      put_trailers(stream)
      deny()
    end

    # `latitude: 2` sends a reply, and so the headers, before the failure.
    def list_features(%{lo: %{latitude: 2}}, stream) do
      put_metadata(stream)
      GRPC.Server.send_reply(stream, %Feature{name: "one"})
      deny()
    end

    def list_features(_rect, stream) do
      put_trailers(stream)
      deny()
    end

    def record_route(req_enum, stream) do
      Stream.run(req_enum)
      put_metadata(stream)
      GRPC.Server.send_headers(stream, %{})
      deny()
    end

    def route_chat(req_enum, stream) do
      put_metadata(stream)
      Enum.each(req_enum, &GRPC.Server.send_reply(stream, &1))
      deny()
    end

    defp put_metadata(stream) do
      GRPC.Server.set_headers(stream, %{"x-test-header" => @secret})
      put_trailers(stream)
    end

    defp put_trailers(stream) do
      GRPC.Server.set_trailers(stream, %{"x-test-trailer" => @secret})
    end

    defp deny, do: raise(GRPC.RPCError, status: :permission_denied, message: "denied")
  end

  # Asks for headers, so the adapter gets `return_headers: true` without the caller.
  defmodule HeadersInterceptor do
    @behaviour GRPC.Client.Interceptor

    def init(opts), do: opts
    def return_headers?(_opts), do: true
    def call(stream, req, next, _opts), do: next.(stream, req)
    def handle_recv(_stream, result, _opts), do: result
  end

  for adapter <- [GRPC.Client.Adapters.Gun, GRPC.Client.Adapters.Mint] do
    describe "#{inspect(adapter)} metadata of a failed call" do
      @describetag adapter: adapter

      test "unary, headers before the failure", %{adapter: adapter} do
        with_channel(adapter, [], fn channel ->
          result = Stub.get_feature(channel, %Point{latitude: 1}, @both)

          assert {:error, %GRPC.RPCError{status: 7, message: "denied"},
                  %ErrorMetadata{headers: headers, trailers: trailers}} = result

          assert headers["x-test-header"] == @secret
          assert trailers["x-test-trailer"] == @secret
        end)
      end

      test "unary, one block only", %{adapter: adapter} do
        with_channel(adapter, [], fn channel ->
          assert {:error, %GRPC.RPCError{status: 7},
                  %ErrorMetadata{headers: headers, trailers: trailers}} =
                   Stub.get_feature(channel, %Point{}, @both)

          assert headers == %{}
          assert trailers["x-test-trailer"] == @secret
        end)
      end

      test "needs both options", %{adapter: adapter} do
        with_channel(adapter, [], fn channel ->
          for opts <- [[], [return_headers: true], [return_error_metadata: true]] do
            assert {:error, %GRPC.RPCError{status: 7}} =
                     Stub.get_feature(channel, %Point{latitude: 1}, opts)

            assert [{:error, %GRPC.RPCError{status: 7}}] = list_features(channel, 2, opts, 1)
            assert {:error, %GRPC.RPCError{status: 7}} = list_features(channel, 0, opts, 0)
            assert {:error, %GRPC.RPCError{status: 7}} = record_route(channel, opts)
          end
        end)
      end

      test "server streaming, after a reply", %{adapter: adapter} do
        with_channel(adapter, [], fn channel ->
          assert [{:error, %GRPC.RPCError{status: 7}, %ErrorMetadata{} = metadata}] =
                   list_features(channel, 2, @both, 1)

          assert metadata.headers["x-test-header"] == @secret
          assert metadata.trailers["x-test-trailer"] == @secret
        end)
      end

      test "server streaming, one block only", %{adapter: adapter} do
        with_channel(adapter, [], fn channel ->
          assert {:error, %GRPC.RPCError{status: 7}, %ErrorMetadata{} = metadata} =
                   list_features(channel, 0, @both, 0)

          assert metadata.trailers["x-test-trailer"] == @secret
        end)
      end

      test "client streaming", %{adapter: adapter} do
        with_channel(adapter, [], fn channel ->
          assert {:error, %GRPC.RPCError{status: 7}, %ErrorMetadata{} = metadata} =
                   record_route(channel, @both)

          assert metadata.headers["x-test-header"] == @secret
          assert metadata.trailers["x-test-trailer"] == @secret
        end)
      end

      test "bidirectional streaming", %{adapter: adapter} do
        with_channel(adapter, [], fn channel ->
          assert [{:ok, _}, {:error, %GRPC.RPCError{status: 7}, %ErrorMetadata{} = metadata}] =
                   route_chat(channel, @both)

          assert metadata.trailers["x-test-trailer"] == @secret
          assert [{:ok, _}, {:error, %GRPC.RPCError{status: 7}}] = route_chat(channel, [])
        end)
      end

      test "headers forced by an interceptor do not turn metadata on", %{adapter: adapter} do
        with_channel(adapter, [interceptors: [HeadersInterceptor]], fn channel ->
          for opts <- [[], [return_error_metadata: true]] do
            assert {:error, %GRPC.RPCError{status: 7}} =
                     Stub.get_feature(channel, %Point{latitude: 1}, opts)

            assert [{:error, %GRPC.RPCError{status: 7}}] = list_features(channel, 2, opts, 1)
            assert {:error, %GRPC.RPCError{status: 7}} = record_route(channel, opts)
            assert [{:ok, _}, {:error, %GRPC.RPCError{status: 7}}] = route_chat(channel, opts)
          end

          assert {:error, _, %ErrorMetadata{}} =
                   Stub.get_feature(channel, %Point{latitude: 1}, @both)

          assert {:error, _, %ErrorMetadata{}} = record_route(channel, @both)
        end)
      end

      test "errors of the client itself have no metadata", %{adapter: adapter} do
        with_channel(adapter, [], fn channel ->
          assert {:error, %GRPC.RPCError{status: 4}} =
                   Stub.get_feature(channel, %Point{latitude: 3}, [timeout: 50] ++ @both)
        end)
      end

      test "values stay out of inspect, exception messages and crash reports", %{
        adapter: adapter
      } do
        with_channel(adapter, [], fn channel ->
          {:error, error, metadata} =
            result = Stub.get_feature(channel, %Point{latitude: 1}, @both)

          refute inspect(result) =~ @secret
          refute inspect(metadata, pretty: true) =~ @secret
          refute Exception.message(error) =~ @secret

          match_error = assert_raise MatchError, fn -> {:ok, _} = identity(result) end
          refute Exception.message(match_error) =~ @secret
          refute Exception.format(:error, match_error, []) =~ @secret

          log =
            capture_log(fn ->
              {pid, ref} = spawn_monitor(fn -> {:ok, _} = identity(result) end)
              assert_receive {:DOWN, ^ref, :process, ^pid, _reason}

              {:ok, task_supervisor} = Task.Supervisor.start_link()

              %{pid: pid, ref: ref} =
                Task.Supervisor.async_nolink(task_supervisor, fn -> raise_result(result) end)

              assert_receive {:DOWN, ^ref, :process, ^pid, _reason}
              Logger.flush()
            end)

          assert log =~ "GRPC.Client.ErrorMetadata<redacted>"
          refute log =~ @secret
        end)
      end
    end
  end

  # Hides the type from the compiler, which would warn about a match that never succeeds.
  defp identity(term), do: :erlang.binary_to_term(:erlang.term_to_binary(term))

  defp raise_result(result), do: raise("unexpected result: #{inspect(result)}")

  defp with_channel(adapter, opts, fun) do
    run_server([Server], fn port ->
      {:ok, channel} = GRPC.Stub.connect("localhost:#{port}", [adapter: adapter] ++ opts)

      try do
        fun.(channel)
      after
        GRPC.Stub.disconnect(channel)
      end
    end)
  end

  # Returns the error of a failed call, or the last `count` items of the reply stream.
  defp list_features(channel, mode, opts, count) do
    rectangle = %Rectangle{lo: %Point{latitude: mode}, hi: %Point{}}

    case Stub.list_features(channel, rectangle, opts) do
      {:ok, replies} -> errors(replies, count)
      {:ok, replies, _headers} -> errors(replies, count)
      error -> error
    end
  end

  defp errors(replies, count) do
    replies
    |> Enum.reject(&match?({:ok, _}, &1))
    |> Enum.take(count)
  end

  defp record_route(channel, opts) do
    channel
    |> Stub.record_route()
    |> GRPC.Stub.send_request(%Point{}, end_stream: true)
    |> GRPC.Stub.recv(opts)
  end

  defp route_chat(channel, opts) do
    stream =
      channel
      |> Stub.route_chat()
      |> GRPC.Stub.send_request(%RouteNote{message: "hi"}, end_stream: true)

    case GRPC.Stub.recv(stream, opts) do
      {:ok, replies} -> Enum.to_list(replies)
      {:ok, replies, _headers} -> Enum.reject(replies, &match?({:trailers, _}, &1))
    end
  end
end
