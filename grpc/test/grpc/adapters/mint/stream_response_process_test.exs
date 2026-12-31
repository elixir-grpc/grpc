defmodule GRPC.Client.Adapters.Mint.StreamResponseProcessTest do
  use GRPC.Client.DataCase, async: true
  use ExUnit.Parameterized

  alias GRPC.Client.Adapters.Mint.StreamResponseProcess
  alias GRPC.Client.ErrorMetadata

  @hello <<0, 0, 0, 0, 12, 10, 10, 72, 101, 108, 108, 111, 32, 76, 117, 105, 115>>
  @bye <<0, 0, 0, 0, 10, 10, 8, 66, 121, 101, 32, 76, 117, 105, 115>>
  @content_type {"content-type", "application/grpc+proto"}
  @ok [{"grpc-status", "0"}]
  @not_found [{"grpc-status", "5"}, {"grpc-message", "gone"}]

  test "a stray message does not interrupt the next reply" do
    {:ok, pid} = start([])

    assert ExUnit.CaptureLog.capture_log(fn ->
             send(pid, :unexpected)
             send_events(pid, data: @hello, error: :lost)
             assert read(pid) == [ok: hello(), error: :lost]
           end) =~ "Ignoring unexpected message"
  end

  test "cancel overrides a provisional OK before completion" do
    {:ok, pid} = start(metadata?: true)
    send_events(pid, headers: [@content_type | @ok])
    :ok = StreamResponseProcess.cancel(pid)
    :ok = StreamResponseProcess.done(pid)
    assert [error: %GRPC.RPCError{status: 1}] = read(pid)
  end

  test "a response dispatched before the reader exits is not replayed" do
    {:ok, pid} = start([])
    send_events(pid, data: @hello, data: @bye, error: :lost)

    reader =
      Task.async(fn ->
        # Request an item, then exit without receiving the reply. The state
        # query from the same process is a barrier after dispatch.
        :gen_statem.send_request(pid, {:get_response, :infinity})
        :sys.get_state(pid)
        :ok
      end)

    assert :ok = Task.await(reader)
    assert read(pid) == [ok: bye(), error: :lost]
  end

  describe "messages" do
    test "are delivered in order however the frames arrive" do
      for chunks <- [
            [@hello, @bye, @hello],
            [@hello <> @bye <> @hello],
            [binary_part(@hello, 0, 10), binary_part(@hello, 10, 7) <> @bye <> @hello],
            [@hello <> @bye <> binary_part(@hello, 0, 3), binary_part(@hello, 3, 14)],
            for(<<byte <- @hello <> @bye <> @hello>>, do: <<byte>>)
          ] do
        events = Enum.map(chunks, &{:data, &1})

        assert replies(events ++ [:done], metadata?: false) ==
                 [ok: hello(), ok: bye(), ok: hello()]
      end
    end

    test "are decompressed with the encoding of the headers" do
      message = :zlib.gzip(Protobuf.encode(hello()))
      frame = <<1, byte_size(message)::32, message::binary>>
      events = [headers: [@content_type, {"grpc-encoding", "gzip"}], data: frame, trailers: @ok]

      assert replies(events ++ [:done], metadata?: false) == [ok: hello()]
    end

    test_with_params(
      "are refused when compressed without a matching grpc-encoding",
      fn extra ->
        message = Protobuf.encode(hello())
        {:ok, pid} = start(accepted_compressors: [])

        assert [:ok, :ok, :cancel, :cancel] ==
                 send_events(pid,
                   headers: [@content_type | extra],
                   data: @hello,
                   data: <<1, byte_size(message)::32, message::binary>>,
                   data: @bye
                 )

        assert [ok: reply, error: %GRPC.RPCError{status: 13}] = read(pid)
        assert reply == hello()
      end,
      do: [{[]}, {[{"grpc-encoding", "identity"}]}, {[{"grpc-encoding", "suzana"}]}]
    )
  end

  describe "status" do
    test "a successful reply has its headers and trailers when asked for" do
      events = [headers: [@content_type], data: @hello, trailers: @ok]

      assert replies(events ++ [:done], metadata?: true) == [
               headers: Map.new([@content_type]),
               ok: hello(),
               trailers: Map.new(@ok)
             ]

      assert replies(events ++ [:done], metadata?: false) == [ok: hello()]
    end

    test "a failed reply carries metadata only when asked for" do
      error = GRPC.RPCError.exception(5, "gone")
      trailers = Map.new(@not_found)
      trailers_only = [headers: @not_found]
      with_headers = [headers: [@content_type], trailers: @not_found]

      for {events, headers} <- [{trailers_only, %{}}, {with_headers, Map.new([@content_type])}] do
        assert List.last(replies(events ++ [:done], metadata?: false)) == {:error, error}

        assert List.last(replies(events ++ [:done], metadata?: true)) ==
                 {:error, {error, %ErrorMetadata{headers: headers, trailers: trailers}}}
      end
    end

    test "headers with an OK status and nothing after them are the whole reply" do
      headers = [@content_type | @ok]

      assert replies([{:headers, headers}, :done], metadata?: true) ==
               [headers: Map.new(headers)]

      assert replies([{:headers, headers}, :done], metadata?: false) == []
    end

    test "a status in the headers is not final when data follows" do
      headers = [@content_type | @ok]

      assert [ok: _, error: %GRPC.RPCError{status: 2, message: message}] =
               replies([headers: headers, data: @hello] ++ [:done], metadata?: false)

      assert message == "Response ended without grpc-status"

      assert [ok: _, error: %GRPC.RPCError{status: 5}] =
               replies([headers: headers, data: @hello, trailers: @not_found] ++ [:done],
                 metadata?: false
               )
    end

    test "trailers without a status do not end the reply with success" do
      events = [headers: [@content_type], data: @hello, trailers: [{"x-a", "b"}]]

      assert [
               headers: _,
               ok: _,
               trailers: %{"x-a" => "b"},
               error: %GRPC.RPCError{status: 2}
             ] = replies(events ++ [:done], metadata?: true)
    end

    test "an OK status after half a message is an error" do
      events = [headers: [@content_type], data: binary_part(@hello, 0, 9), trailers: @ok]

      assert [error: %GRPC.RPCError{status: 13, message: "Incomplete gRPC response message"}] =
               replies(events ++ [:done], metadata?: false)
    end

    test "done before anything else is an empty reply" do
      assert replies([:done], metadata?: true) == []
    end

    test "data before headers is delivered and done ends it" do
      assert replies([{:data, @hello}, :done], metadata?: true) == [ok: hello()]
    end
  end

  describe "errors" do
    test "a transport error is reported once" do
      events = [headers: [@content_type], data: @hello, error: :first]

      assert replies(events ++ [:done, :done], metadata?: false) ==
               [ok: hello(), error: :first]
    end

    test "an error after the reply has ended is ignored" do
      events = [headers: [@content_type], trailers: @ok]

      assert replies(events ++ [:done, {:error, :late}, :done], metadata?: true) ==
               [headers: Map.new([@content_type]), trailers: Map.new(@ok)]
    end

    test "stream resets are mapped" do
      reset = fn reason ->
        %Mint.HTTPError{module: Mint.HTTP2, reason: {:server_closed_request, reason}}
      end

      assert [error: %GRPC.RPCError{status: 14}] =
               replies([{:error, reset.(:refused_stream)}, :done], metadata?: false)

      cancel = reset.(:cancel)
      now = System.monotonic_time(:millisecond)

      assert replies([{:error, cancel}, :done], metadata?: false) == [error: cancel]

      assert replies([{:error, cancel}, :done], metadata?: false, deadline: now + 60_000) ==
               [error: cancel]

      assert replies([{:error, cancel}, :done], metadata?: false, deadline: now - 1) ==
               [error: :deadline_exceeded]
    end
  end

  describe "delivery" do
    test "a waiting reader gets each response as it arrives, then the end" do
      {:ok, pid} = start([])
      reader = blocked_reader(pid)

      send_events(pid, data: @hello)
      send_events(pid, data: @bye)
      send_events(pid, [:done])

      assert Task.await(reader) == [ok: hello(), ok: bye()]
    end

    test "a reader that comes after the end gets everything and the process stops" do
      {:ok, pid} = start([])
      monitor = Process.monitor(pid)
      send_events(pid, data: @hello <> @bye, trailers: @ok)
      send_events(pid, [:done])

      assert read(pid) == [ok: hello(), ok: bye()]
      assert_receive {:DOWN, ^monitor, :process, ^pid, :normal}
    end

    test "a dead process is reported to the producer instead of exiting it" do
      pid = spawn(fn -> :ok end)
      monitor = Process.monitor(pid)
      assert_receive {:DOWN, ^monitor, :process, ^pid, _}

      assert {:error, :noproc} == StreamResponseProcess.consume(pid, :data, <<0>>)
      assert {:error, :noproc} == StreamResponseProcess.done(pid)
    end

    test "a stalled process does not hold the producer for long" do
      {:ok, pid} = start([])
      :sys.suspend(pid)

      assert {:error, :timeout} == StreamResponseProcess.consume(pid, :data, @hello)
    end
  end

  describe "deadlines" do
    test "a wait without a response ends with an error" do
      {:ok, pid} = start([])

      assert read(pid, 10) == [error: :deadline_exceeded]
    end

    test "a stalled process does not hold the reader" do
      {:ok, pid} = start([])
      :sys.suspend(pid)

      assert read(pid, 10) == [error: :deadline_exceeded]

      assert read(pid, {:deadline, System.monotonic_time(:millisecond)}) ==
               [error: :deadline_exceeded]
    end

    test "a deadline covers the whole stream" do
      {:ok, pid} = start(metadata?: true)
      send_events(pid, headers: [@content_type], data: @hello)

      at = System.monotonic_time(:millisecond) + 200

      assert [headers: _, ok: _, error: :deadline_exceeded] = read(pid, {:deadline, at})
      assert System.monotonic_time(:millisecond) >= at
    end
  end

  describe "an abandoned read" do
    test "of a killed reader takes neither data nor the error" do
      {:ok, pid} = start([])
      pid |> blocked_reader() |> kill()
      reader = blocked_reader(pid)

      send_events(pid, data: @hello, error: :lost)

      assert Task.await(reader) == [ok: hello(), error: :lost]
    end

    test "that timed out takes neither data nor the error" do
      {:ok, pid} = start([])
      assert read(pid, 10) == [error: :deadline_exceeded]
      reader = blocked_reader(pid)

      send_events(pid, data: @hello, error: :lost)

      assert Task.await(reader) == [ok: hello(), error: :lost]
    end

    test "of a stalled process ends at the deadline and takes nothing" do
      {:ok, pid} = start([])
      :sys.suspend(pid)

      for timeout <- [{:deadline, System.monotonic_time(:millisecond)}, 0, 10] do
        read = Task.async(fn -> read(pid, timeout) end)

        # Short enough to fail a caller that waits past its deadline.
        assert Task.yield(read, 80) == {:ok, [error: :deadline_exceeded]}
      end

      :sys.resume(pid)
      replacement = blocked_reader(pid)
      send_events(pid, data: @hello, error: :lost)

      assert Task.await(replacement) == [ok: hello(), error: :lost]
    end

    test "keeps the result when nobody is left to read it" do
      {:ok, pid} = start([])
      pid |> blocked_reader() |> kill()

      send_events(pid, [:done])

      assert read(pid) == []
    end
  end

  describe "two readers" do
    test "both finish and only one receives the error" do
      assert_two_readers([error: :lost], error: :lost)
    end

    test "both finish when the stream is empty" do
      assert_two_readers([headers: [@content_type], trailers: @ok], [])
    end

    test "a message and a terminal error are each delivered once" do
      assert_two_readers([data: @hello, error: :lost], error: :lost, ok: hello())
    end
  end

  defp assert_two_readers(events, expected) do
    {:ok, pid} = start(metadata?: false)
    Process.unlink(pid)
    monitor = Process.monitor(pid)
    readers = [blocked_reader(pid), blocked_reader(pid)]

    send_events(pid, events)

    assert readers |> Task.await_many() |> Enum.concat() |> Enum.sort() == expected
    assert_receive {:DOWN, ^monitor, :process, ^pid, :normal}
  end

  describe "a stopped process" do
    test "ends the stream of a cancelled call, and exits any other reader" do
      {:ok, pid} = start([])
      GenServer.stop(pid)

      flag = :atomics.new(1, [])
      cancelled = StreamResponseProcess.build_stream(pid, true, 100, flag)

      assert catch_exit(Enum.to_list(cancelled))

      :atomics.put(flag, 1, 1)
      assert Enum.to_list(cancelled) == []
      assert {:noproc, _} = catch_exit(read(pid))
    end

    test "ends the stream of a reader cancelled while it waits" do
      {:ok, pid} = start([])
      flag = :atomics.new(1, [])
      reader = blocked_reader(pid, flag)

      :atomics.put(flag, 1, 1)
      GenServer.stop(pid)

      assert Task.await(reader) == []
    end
  end

  describe "a finished reply" do
    test "is not changed by late events" do
      events = [headers: [@content_type], data: @hello, trailers: @ok]
      late = [data: @bye, headers: [@content_type], trailers: @not_found, error: :late]

      assert replies(events ++ late ++ [:done, :done], metadata?: false) == [ok: hello()]
    end

    test "after a transport error needs no done, and reports the error once" do
      events = [headers: [@content_type], data: @hello, error: :first, error: :second]

      assert replies(events, metadata?: false) == [ok: hello(), error: :first]
    end

    test "after a status needs no done" do
      events = [headers: [@content_type], data: @hello, trailers: @ok]

      assert replies(events, metadata?: false) == [ok: hello()]
    end

    test "after a refusal keeps asking for the reset, and needs no done" do
      {:ok, pid} = start(accepted_compressors: [])

      assert [:ok, :cancel, :cancel, :ok, :ok] ==
               send_events(pid,
                 headers: [@content_type],
                 data: <<1, 1::32, 0>>,
                 data: @hello,
                 trailers: @ok,
                 error: :late
               )

      assert [error: %GRPC.RPCError{status: 13}] = read(pid)
    end
  end

  describe "a reply in progress" do
    test "is not restarted by another header block" do
      events = [
        headers: [@content_type],
        data: @hello,
        headers: [@content_type | @ok]
      ]

      assert [headers: _, ok: _, error: %GRPC.RPCError{status: 2}] =
               replies(events ++ [:done], metadata?: true)
    end

    test "keeps every waiting read, oldest first" do
      {:ok, pid} = start([])
      first = :gen_statem.send_request(pid, {:get_response, :infinity})
      second = :gen_statem.send_request(pid, {:get_response, :infinity})

      send_events(pid, data: @hello <> @bye)

      assert {:reply, {:response, _, first}} = :gen_statem.receive_response(first, 1_000)
      assert {:reply, {:response, _, second}} = :gen_statem.receive_response(second, 1_000)
      assert [first, second] == [ok: hello(), ok: bye()]

      pending = for _ <- 1..2, do: :gen_statem.send_request(pid, {:get_response, :infinity})
      send_events(pid, [:done])

      for request <- pending do
        assert :gen_statem.receive_response(request, 1_000) == {:reply, nil}
      end
    end

    test "does not turn an exit for another reason into the end of a cancelled stream" do
      {:ok, pid} = start([])
      Process.unlink(pid)
      flag = :atomics.new(1, [])
      :atomics.put(flag, 1, 1)
      :erlang.trace(pid, true, [:receive])

      reader =
        spawn_monitor(fn ->
          pid |> StreamResponseProcess.build_stream(true, 5_000, flag) |> Enum.to_list()
        end)

      assert_receive {:trace, ^pid, :receive, {:"$gen_call", _from, {:get_response, _}}}
      Process.exit(pid, :kill)

      {_, monitor} = reader
      assert_receive {:DOWN, ^monitor, :process, _, {:killed, _}}
    end
  end

  defp start(opts) do
    {metadata?, opts} = Keyword.pop(opts, :metadata?, false)
    {deadline, opts} = Keyword.pop(opts, :deadline)
    stream = build(:client_stream, [grpc_type: :server_stream] ++ opts)
    StreamResponseProcess.start_link(stream, metadata?, deadline)
  end

  # What a reader sees after all of `events` have arrived.
  defp replies(events, opts) do
    {:ok, pid} = start(opts)
    send_events(pid, events)
    read(pid)
  end

  defp send_events(pid, events) do
    Enum.map(events, fn
      :done -> StreamResponseProcess.done(pid)
      {type, data} -> StreamResponseProcess.consume(pid, type, data)
    end)
  end

  defp read(pid, timeout \\ 1_000) do
    pid |> StreamResponseProcess.build_stream(true, timeout) |> Enum.to_list()
  end

  defp kill(%Task{pid: pid} = reader) do
    Process.unlink(pid)
    monitor = Process.monitor(pid)
    Task.shutdown(reader, :brutal_kill)
    assert_receive {:DOWN, ^monitor, :process, ^pid, _}
  end

  # A task whose first read has reached the process.
  defp blocked_reader(pid, flag \\ nil) do
    :erlang.trace(pid, true, [:receive])

    reader =
      Task.async(fn ->
        pid |> StreamResponseProcess.build_stream(true, 5_000, flag) |> Enum.to_list()
      end)

    assert_receive {:trace, ^pid, :receive, {:"$gen_call", _from, {:get_response, _}}}
    :erlang.trace(pid, false, [:receive])
    reader
  end

  defp hello do
    build(:hello_reply_rpc)
  end

  defp bye do
    build(:bye_reply_rpc)
  end
end
