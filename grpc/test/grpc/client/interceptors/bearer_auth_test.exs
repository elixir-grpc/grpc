defmodule GRPC.Client.Interceptors.BearerAuthTest do
  use ExUnit.Case, async: true

  alias GRPC.Client.Interceptors.BearerAuth
  alias GRPC.Client.Stream

  describe "init/1" do
    test "keeps the token function" do
      provider = fn -> {:ok, "token"} end
      assert BearerAuth.init(token: provider) == provider
    end

    test "rejects anything else, without repeating the value" do
      for opts <- [[], [token: "secret"], [token: fn _ -> :ok end]] do
        error = assert_raise ArgumentError, fn -> BearerAuth.init(opts) end
        refute error.message =~ "secret"
      end
    end
  end

  describe "call/4" do
    test "adds the token and keeps other metadata" do
      stream = stream([{"x-channel", "1"}], %{"x-stream" => "2"})

      assert sent_headers(stream, "abc.DEF-123_~+/=") == [
               {"authorization", "Bearer abc.DEF-123_~+/="},
               {"x-channel", "1"},
               {"x-stream", "2"}
             ]
    end

    test "replaces authorization from the channel and the stream, in any case" do
      for channel_headers <- [
            [{"Authorization", "old"}, {"AUTHORIZATION", "older"}],
            %{authorization: "old"}
          ] do
        stream = stream(channel_headers, %{"AuthoriZation" => "old"})

        assert sent_headers(stream, "new") == [{"authorization", "Bearer new"}]
      end
    end

    test "accepts nil channel and stream headers" do
      assert sent_headers(stream(nil, nil), "new") == [{"authorization", "Bearer new"}]
    end

    test "raises for a request-streaming call without a usable token" do
      next = fn _stream, _request -> flunk("the request must not be sent") end

      for type <- [:client_stream, :bidirectional_stream] do
        stream = %{stream([], %{}) | grpc_type: type}

        error =
          assert_raise GRPC.RPCError, fn ->
            BearerAuth.call(stream, nil, next, fn -> {:error, :expired} end)
          end

        assert error.status == GRPC.Status.unauthenticated()
      end
    end

    test "fetches a token for each call" do
      {:ok, tokens} = Agent.start_link(fn -> ["first", "second"] end)
      provider = fn -> {:ok, Agent.get_and_update(tokens, fn [h | t] -> {h, t} end)} end
      next = fn stream, _request -> stream.headers["authorization"] end

      assert BearerAuth.call(stream([], %{}), nil, next, provider) == "Bearer first"
      assert BearerAuth.call(stream([], %{}), nil, next, provider) == "Bearer second"
    end

    test "passes the request and the result through" do
      next = fn _stream, request -> {:ok, {:reply_to, request}} end

      assert BearerAuth.call(stream([], %{}), :request, next, fn -> {:ok, "t"} end) ==
               {:ok, {:reply_to, :request}}
    end

    test "fails as unauthenticated and sends nothing without a usable token" do
      providers = [
        fn -> {:error, "secret reason"} end,
        fn -> {:ok, ""} end,
        fn -> {:ok, nil} end,
        fn -> {:ok, "secret with space"} end,
        fn -> {:ok, "secret\r\nx-injected: 1"} end,
        fn -> {:ok, "secret\n"} end,
        fn -> {:ok, "secret,other"} end,
        fn -> {:ok, "=secret"} end,
        fn -> {:ok, "sec=ret"} end,
        fn -> {:ok, "sécret"} end,
        fn -> "secret" end,
        fn -> raise "secret reason" end,
        fn -> exit({:timeout, "secret reason"}) end,
        fn -> throw("secret reason") end
      ]

      next = fn _stream, _request -> flunk("the request must not be sent") end

      for provider <- providers do
        assert {:error, %GRPC.RPCError{} = error} =
                 BearerAuth.call(stream([], %{}), nil, next, provider)

        assert error.status == GRPC.Status.unauthenticated()
        assert error.message == "could not get a bearer token"
        assert error.details == nil
      end
    end

    test "does not turn errors of the call itself into authentication errors" do
      next = fn _stream, _request -> raise "boom" end

      assert_raise RuntimeError, "boom", fn ->
        BearerAuth.call(stream([], %{}), nil, next, fn -> {:ok, "t"} end)
      end
    end
  end

  defp stream(channel_headers, headers) do
    %Stream{channel: %GRPC.Channel{headers: channel_headers}, headers: headers}
  end

  # The custom metadata that the adapters would send.
  defp sent_headers(stream, token) do
    next = fn stream, _request ->
      stream = %{stream | codec: GRPC.Codec.Proto}

      stream
      |> GRPC.Transport.HTTP2.client_headers_without_reserved([])
      |> Enum.filter(fn {key, _value} ->
        key == "authorization" or String.starts_with?(key, "x-")
      end)
      |> Enum.sort()
    end

    BearerAuth.call(stream, nil, next, fn -> {:ok, token} end)
  end
end
