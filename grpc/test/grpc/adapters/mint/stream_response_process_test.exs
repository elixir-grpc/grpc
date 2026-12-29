defmodule GRPC.Client.Adapters.Mint.StreamResponseProcessTest do
  use GRPC.Client.DataCase
  use ExUnit.Parameterized

  alias GRPC.Client.Adapters.Mint.StreamResponseProcess

  setup do
    state = %{
      buffer: "",
      done: false,
      from: nil,
      grpc_stream: build(:client_stream, grpc_type: :server_stream),
      frames: nil,
      responses: :queue.new(),
      compressor: nil,
      headers: %{},
      grpc_status: :awaiting_headers,
      deadline: nil,
      send_headers_or_trailers: false
    }

    %{state: state}
  end

  describe "handle_call/3 - data" do
    setup do
      part_1 = <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108>>
      part_2 = <<108, 111, 32, 76, 117, 105, 115>>
      full_message = part_1 <> part_2
      %{data: {part_1, part_2, full_message}}
    end

    test "append message to buffer when message is incomplete", %{
      state: state,
      data: {part1, _, _}
    } do
      response =
        StreamResponseProcess.handle_call({:consume_response, {:data, part1}}, self(), state)

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert new_state.buffer == part1
    end

    test "decode full message when incoming date is complete", %{
      state: state,
      data: {_, _, full_message}
    } do
      expected_response_message = {:ok, build(:hello_reply_rpc)}

      response =
        StreamResponseProcess.handle_call(
          {:consume_response, {:data, full_message}},
          self(),
          state
        )

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert new_state.buffer == <<>>
      assert :queue.to_list(new_state.responses) == [expected_response_message]
    end

    test "append incoming message to existing buffer", %{state: state, data: {part1, part2, _}} do
      state = %{state | buffer: part1}
      expected_response_message = {:ok, build(:hello_reply_rpc)}

      response =
        StreamResponseProcess.handle_call({:consume_response, {:data, part2}}, self(), state)

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert new_state.buffer == <<>>
      assert :queue.to_list(new_state.responses) == [expected_response_message]
    end

    test "decode message and put rest on buffer", %{state: state, data: {_, _, full}} do
      extra_data = <<0, 1, 2>>
      data = full <> extra_data
      expected_response_message = {:ok, build(:hello_reply_rpc)}

      response =
        StreamResponseProcess.handle_call({:consume_response, {:data, data}}, self(), state)

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert new_state.buffer == extra_data
      assert :queue.to_list(new_state.responses) == [expected_response_message]
    end

    test "decodes all complete messages when a single chunk contains two full messages", %{
      state: state
    } do
      hello_luis = <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108, 108, 111, 32, 76, 117, 105, 115>>
      bye_luis = <<0, 0, 0, 0, 10, 10, 8, 66, 121, 101, 32, 76, 117, 105, 115>>
      combined = hello_luis <> bye_luis

      response =
        StreamResponseProcess.handle_call({:consume_response, {:data, combined}}, self(), state)

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert new_state.buffer == <<>>

      assert :queue.to_list(new_state.responses) == [
               {:ok, build(:hello_reply_rpc)},
               {:ok, build(:bye_reply_rpc)}
             ]
    end

    test "decodes all complete messages and retains the incomplete tail in the buffer", %{
      state: state
    } do
      hello_luis = <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108, 108, 111, 32, 76, 117, 105, 115>>
      bye_luis = <<0, 0, 0, 0, 10, 10, 8, 66, 121, 101, 32, 76, 117, 105, 115>>
      # first 10 bytes of hello_luis — not enough to form a third full message
      partial = <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108>>
      combined = hello_luis <> bye_luis <> partial

      response =
        StreamResponseProcess.handle_call({:consume_response, {:data, combined}}, self(), state)

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert new_state.buffer == partial

      assert :queue.to_list(new_state.responses) == [
               {:ok, build(:hello_reply_rpc)},
               {:ok, build(:bye_reply_rpc)}
             ]
    end

    test "decodes all complete messages when a single chunk contains three full messages", %{
      state: state
    } do
      hello_luis = <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108, 108, 111, 32, 76, 117, 105, 115>>
      bye_luis = <<0, 0, 0, 0, 10, 10, 8, 66, 121, 101, 32, 76, 117, 105, 115>>
      combined = hello_luis <> bye_luis <> hello_luis

      response =
        StreamResponseProcess.handle_call({:consume_response, {:data, combined}}, self(), state)

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert new_state.buffer == <<>>

      assert :queue.to_list(new_state.responses) == [
               {:ok, build(:hello_reply_rpc)},
               {:ok, build(:bye_reply_rpc)},
               {:ok, build(:hello_reply_rpc)}
             ]
    end
  end

  describe "handle_call/3 - headers/trailers" do
    test_with_params(
      "put error in responses when incoming headers has error status",
      %{state: state},
      fn %{type: type, is_header_enabled: header_enabled?} ->
        state = %{state | send_headers_or_trailers: header_enabled?}

        headers = [
          {"content-length", "0"},
          {"content-type", "application/grpc+proto"},
          {"grpc-message", "Internal Server Error"},
          {"grpc-status", "2"},
          {"server", "Cowboy"}
        ]

        response =
          StreamResponseProcess.handle_call(
            {:consume_response, {type, headers}},
            self(),
            state
          )

        error = %GRPC.RPCError{message: "Internal Server Error", status: 2}

        # The metadata is kept only for a call that asks for headers.
        expected_error =
          if header_enabled? do
            metadata = %GRPC.Client.ErrorMetadata{headers: %{}, trailers: Map.new(headers)}
            {:error, {error, metadata}}
          else
            {:error, error}
          end

        assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
        assert :queue.to_list(finish_headers(type, new_state).responses) == [expected_error]
      end,
      do: [
        {%{type: :headers, is_header_enabled: false}},
        {%{type: :headers, is_header_enabled: true}},
        {%{type: :trailers, is_header_enabled: true}},
        {%{type: :trailers, is_header_enabled: false}}
      ]
    )

    test_with_params(
      "append headers to response when headers are enabled",
      %{state: state},
      fn type ->
        state = %{state | send_headers_or_trailers: true}

        headers = [
          {"content-length", "0"},
          {"content-type", "application/grpc+proto"},
          {"grpc-message", ""},
          {"grpc-status", "0"},
          {"server", "Cowboy"}
        ]

        response =
          StreamResponseProcess.handle_call(
            {:consume_response, {type, headers}},
            self(),
            state
          )

        expected_response = {type, Map.new(headers)}

        assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
        assert :queue.to_list(finish_headers(type, new_state).responses) == [expected_response]
      end,
      do: [{:headers}, {:trailers}]
    )

    test_with_params(
      "skip produce headers when flag is disabled and there are no errors",
      %{state: state},
      fn type ->
        headers = [
          {"content-length", "0"},
          {"content-type", "application/grpc+proto"},
          {"grpc-message", ""},
          {"grpc-status", "0"},
          {"server", "Cowboy"}
        ]

        response =
          StreamResponseProcess.handle_call(
            {:consume_response, {type, headers}},
            self(),
            state
          )

        assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
        assert :queue.is_empty(finish_headers(type, new_state).responses)
      end,
      do: [{:headers}, {:trailers}]
    )

    test "add compressor to state when incoming headers match available compressor", %{
      state: state
    } do
      headers = [
        {"content-length", "0"},
        {"content-type", "application/grpc+proto"},
        {"grpc-message", ""},
        {"grpc-status", "0"},
        {"server", "Cowboy"},
        {"grpc-encoding", "gzip"}
      ]

      response =
        StreamResponseProcess.handle_call(
          {:consume_response, {:headers, headers}},
          self(),
          state
        )

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert GRPC.Compressor.Gzip == new_state.compressor
    end

    test "don't update compressor when unsupported compressor is returned by the server", %{
      state: state
    } do
      headers = [
        {"content-length", "0"},
        {"content-type", "application/grpc+proto"},
        {"grpc-message", ""},
        {"grpc-status", "0"},
        {"server", "Cowboy"},
        {"grpc-encoding", "suzana"}
      ]

      response =
        StreamResponseProcess.handle_call(
          {:consume_response, {:headers, headers}},
          self(),
          state
        )

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert nil == new_state.compressor
    end
  end

  defp finish_headers(:headers, state) do
    assert :queue.is_empty(state.responses)

    {:reply, :ok, state, _} =
      StreamResponseProcess.handle_call({:consume_response, :done}, self(), state)

    state
  end

  defp finish_headers(:trailers, state), do: state

  describe "handle_call/3 - errors" do
    test "add error tuple to responses", %{state: state} do
      error = {:error, "howdy"}

      response =
        StreamResponseProcess.handle_call(
          {:consume_response, error},
          self(),
          state
        )

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert :queue.to_list(new_state.responses) == [error]
    end
  end

  describe "handle_call/3 - errors after done" do
    test "ignore an error when the response has ended", %{state: state} do
      state = %{state | done: true, responses: :queue.in({:trailers, %{}}, :queue.new())}

      response =
        StreamResponseProcess.handle_call({:consume_response, {:error, "late"}}, self(), state)

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert :queue.to_list(new_state.responses) == [{:trailers, %{}}]
    end

    test "the caller gets the reply, not a late error" do
      {:ok, pid} =
        StreamResponseProcess.start_link(
          build(:client_stream, grpc_type: :server_stream),
          true,
          nil
        )

      StreamResponseProcess.consume(pid, :trailers, [{"grpc-status", "0"}])
      StreamResponseProcess.done(pid)
      assert :ok == StreamResponseProcess.consume(pid, :error, "late")
      StreamResponseProcess.done(pid)

      assert [{:trailers, _}] =
               pid |> StreamResponseProcess.build_stream(true, :infinity) |> Enum.to_list()
    end
  end

  describe "handle_call/3 - done" do
    test "set state to done", %{state: state} do
      response =
        StreamResponseProcess.handle_call(
          {:consume_response, :done},
          self(),
          state
        )

      assert {:reply, :ok, new_state, {:continue, :produce_response}} = response
      assert true == new_state.done
    end
  end

  describe "handle_continue/2 - produce_response" do
    test "noreply when process ref is empty", %{state: state} do
      {:noreply, new_state} = StreamResponseProcess.handle_continue(:produce_response, state)
      assert new_state == state
    end

    test "send nil message to caller process (ends Elixir.Stream) when all responses are sent and stream has ended (done: true)",
         %{state: state} do
      state = %{state | from: {self(), :tag}, done: true}

      {:stop, :normal, _new_state} =
        StreamResponseProcess.handle_continue(:produce_response, state)

      assert_receive {:tag, nil}
    end

    test "continue when there are no response to be sent and stream is not done yet", %{
      state: state
    } do
      state = %{state | from: {self(), :tag}, done: false}
      {:noreply, new_state} = StreamResponseProcess.handle_continue(:produce_response, state)
      assert state == new_state
    end

    test "send response to caller when there are responses in the queue", %{state: state} do
      state = %{state | from: {self(), :tag}, done: false, responses: :queue.from_list([1, 2])}
      {:noreply, new_state} = StreamResponseProcess.handle_continue(:produce_response, state)
      %{from: from, responses: responses} = new_state
      assert is_nil(from)
      assert :queue.to_list(responses) == [2]
      assert_receive {:tag, 1}
    end
  end

  describe "consume/3 and done/1 - process no longer alive" do
    test "return an error instead of exiting the caller" do
      pid = spawn(fn -> :ok end)
      Process.exit(pid, :kill)
      refute Process.alive?(pid)

      assert {:error, :noproc} == StreamResponseProcess.consume(pid, :data, <<0>>)
      assert {:error, :noproc} == StreamResponseProcess.done(pid)
    end
  end

  test_with_params(
    "rejects a compressed reply when grpc-encoding is absent or identity",
    fn headers ->
      reply = build(:hello_reply_rpc)
      message = Protobuf.encode(reply)

      assert [ok: ^reply] = unary_response(headers, 0, message)
      assert [error: %GRPC.RPCError{status: 13}] = unary_response(headers, 1, message)
    end,
    do: [{[]}, {[{"grpc-encoding", "identity"}]}]
  )

  defp unary_response(headers, flag, message) do
    stream = build(:client_stream, accepted_compressors: [])
    {:ok, pid} = StreamResponseProcess.start_link(stream, false, nil)
    StreamResponseProcess.consume(pid, :headers, [{"content-type", "application/grpc"} | headers])
    frame = <<flag, byte_size(message)::32, message::binary>>

    if StreamResponseProcess.consume(pid, :data, frame) == :ok do
      StreamResponseProcess.consume(pid, :trailers, [{"grpc-status", "0"}])
      StreamResponseProcess.done(pid)
    end

    pid |> StreamResponseProcess.build_stream(true, :infinity) |> Enum.to_list()
  end

  describe "build_stream/3" do
    setup do
      {:ok, pid} =
        StreamResponseProcess.start_link(
          build(:client_stream, grpc_type: :server_stream),
          true,
          nil
        )

      %{pid: pid}
    end

    test "ends stream when done message is passed", %{pid: pid} do
      stream = StreamResponseProcess.build_stream(pid, true, :infinity)
      StreamResponseProcess.done(pid)
      assert Enum.to_list(stream) == []
    end

    test "emits error tuple on stream when error is given to consume", %{pid: pid} do
      stream = StreamResponseProcess.build_stream(pid, true, :infinity)
      StreamResponseProcess.consume(pid, :error, "an error")
      StreamResponseProcess.done(pid)
      assert [error] = Enum.to_list(stream)
      assert {:error, "an error"} == error
    end

    test "emits an ok tuple with data", %{pid: pid} do
      data_to_consume = <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108, 108, 111, 32, 76, 117, 105, 115>>
      stream = StreamResponseProcess.build_stream(pid, true, :infinity)
      StreamResponseProcess.consume(pid, :data, data_to_consume)
      StreamResponseProcess.done(pid)
      assert [data] = Enum.to_list(stream)
      assert {:ok, build(:hello_reply_rpc)} == data
    end

    test "preserves response messages order", %{pid: pid} do
      hello_luis =
        <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108, 108, 111, 32, 76, 117, 105, 115>>

      bye_luis =
        <<0, 0, 0, 0, 10, 10, 8, 66, 121, 101, 32, 76, 117, 105, 115>>

      stream = StreamResponseProcess.build_stream(pid, true, :infinity)
      StreamResponseProcess.consume(pid, :data, hello_luis)
      StreamResponseProcess.consume(pid, :data, bye_luis)
      StreamResponseProcess.done(pid)

      expected_elements =
        [
          ok: build(:hello_reply_rpc),
          ok: build(:bye_reply_rpc)
        ]

      assert Enum.to_list(stream) == expected_elements
    end

    test "emits all messages when a single chunk contains multiple complete gRPC messages",
         %{pid: pid} do
      hello_luis = <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108, 108, 111, 32, 76, 117, 105, 115>>
      bye_luis = <<0, 0, 0, 0, 10, 10, 8, 66, 121, 101, 32, 76, 117, 105, 115>>
      combined = hello_luis <> bye_luis

      stream = StreamResponseProcess.build_stream(pid, true, :infinity)

      # A single consume call carrying both messages — previously only the
      # first would have been decoded, causing the second to block.
      StreamResponseProcess.consume(pid, :data, combined)
      StreamResponseProcess.done(pid)

      assert Enum.to_list(stream) == [
               {:ok, build(:hello_reply_rpc)},
               {:ok, build(:bye_reply_rpc)}
             ]
    end

    test_with_params(
      "emits headers to stream",
      %{pid: pid},
      fn type ->
        headers = [
          {"content-length", "0"},
          {"content-type", "application/grpc+proto"},
          {"grpc-message", ""},
          {"grpc-status", "0"},
          {"server", "Cowboy"}
        ]

        stream = StreamResponseProcess.build_stream(pid, true, :infinity)
        StreamResponseProcess.consume(pid, type, headers)
        StreamResponseProcess.done(pid)
        assert [{response_type, response_headers}] = Enum.to_list(stream)
        assert type == response_type

        assert %{
                 "content-length" => "0",
                 "content-type" => "application/grpc+proto",
                 "grpc-message" => "",
                 "grpc-status" => "0",
                 "server" => "Cowboy"
               } == response_headers
      end,
      do: [{:headers}, {:trailers}]
    )
  end

  describe "build_stream/3 - deadline" do
    setup do
      {:ok, pid} =
        StreamResponseProcess.start_link(
          build(:client_stream, grpc_type: :server_stream),
          true,
          nil
        )

      %{pid: pid}
    end

    test "emits an error and halts when no response arrives in time", %{pid: pid} do
      stream = StreamResponseProcess.build_stream(pid, true, 10)

      assert Enum.to_list(stream) == [error: :deadline_exceeded]
    end

    test "does not emit an error when the response arrives within the deadline", %{pid: pid} do
      data = <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108, 108, 111, 32, 76, 117, 105, 115>>
      stream = StreamResponseProcess.build_stream(pid, true, :timer.seconds(5))

      StreamResponseProcess.consume(pid, :data, data)
      StreamResponseProcess.done(pid)

      assert Enum.to_list(stream) == [ok: build(:hello_reply_rpc)]
    end
  end
end
