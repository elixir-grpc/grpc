defmodule GRPC.Server.ReceiveLimitTest do
  # Sets the message limit application env, which other tests read.
  use ExUnit.Case, async: false

  @limit 1000

  defmodule HelloServer do
    use GRPC.Server,
      service: Helloworld.Greeter.Service,
      compressors: [GRPC.Compressor.Gzip]

    def say_hello(req, _stream), do: %Helloworld.HelloReply{message: "Hello, #{req.name}"}
  end

  defmodule RouteServer do
    use GRPC.Server,
      service: Routeguide.RouteGuide.Service,
      compressors: [GRPC.Compressor.Gzip]

    def route_chat(notes, stream), do: Enum.each(notes, &GRPC.Server.send_reply(stream, &1))
  end

  setup do
    on_exit(fn ->
      Application.delete_env(:grpc, :max_message_length)
      Application.delete_env(:grpc, :server_max_receive_message_length)
    end)
  end

  describe "with a receive limit below the send limit" do
    setup do
      Application.put_env(:grpc, :server_max_receive_message_length, @limit)
    end

    test "a request at the limit is answered with a larger reply" do
      request = hello_of_size(@limit)

      run_server(HelloServer, fn port ->
        for type <- [:grpc, :web, :web_text] do
          assert {"0", reply} = say_hello(port, type, frame(request))
          assert byte_size(reply) > @limit
        end
      end)
    end

    test "a request one byte over the limit is refused" do
      request = hello_of_size(@limit + 1)

      run_server(HelloServer, fn port ->
        for type <- [:grpc, :web, :web_text] do
          assert {"8", message} = say_hello(port, type, frame(request))
          assert message =~ "(#{@limit + 1} bytes, the limit is #{@limit} bytes)"
        end
      end)
    end

    test "each message of a request stream is held to the limit" do
      at_limit = frame(note_of_size(@limit))
      over = frame(note_of_size(@limit + 1))

      run_server(RouteServer, fn port ->
        for type <- [:grpc, :web] do
          assert {"0", replies} = route_chat(port, type, [at_limit, at_limit])
          assert byte_size(replies) == 2 * byte_size(at_limit)

          assert {"8", _} = route_chat(port, type, [over])
        end
      end)
    end
  end

  describe "with a receive limit above :max_message_length" do
    setup do
      Application.put_env(:grpc, :max_message_length, 200)
      Application.put_env(:grpc, :server_max_receive_message_length, @limit)
    end

    test ":max_message_length still bounds what the server receives" do
      run_server(HelloServer, fn port ->
        for type <- [:grpc, :web, :web_text] do
          assert {"8", message} = say_hello(port, type, frame(hello_of_size(201)))
          assert message =~ "(201 bytes, the limit is 200 bytes)"
        end
      end)

      run_server(RouteServer, fn port ->
        for type <- [:grpc, :web] do
          assert {"8", message} = route_chat(port, type, [frame(note_of_size(201))])
          assert message =~ "(201 bytes, the limit is 200 bytes)"
        end
      end)
    end
  end

  describe "a declared length over the limit" do
    setup do
      Application.put_env(:grpc, :server_max_receive_message_length, @limit)
    end

    # Only the prefix is sent and the request stays open, so an answer shows that the
    # server did not wait to buffer the message.
    test "is refused before the message arrives" do
      prefix = <<0, 0xFFFFFFFF::32>>

      run_server(HelloServer, fn port ->
        assert {"8", _} = unfinished_call(port, "/helloworld.Greeter/SayHello", :grpc, prefix)
      end)

      run_server(RouteServer, fn port ->
        for type <- [:grpc, :web] do
          path = "/routeguide.RouteGuide/RouteChat"
          assert {"8", _} = unfinished_call(port, path, type, prefix)
        end
      end)
    end
  end

  describe "a compressed message" do
    test "is held to the receive limit after decompression" do
      Application.put_env(:grpc, :server_max_receive_message_length, @limit)

      at_limit = hello_of_size(@limit)
      over = hello_of_size(@limit + 1)
      assert byte_size(:zlib.gzip(over)) < @limit

      run_server(HelloServer, fn port ->
        for type <- [:grpc, :web, :web_text] do
          assert {"0", _} = say_hello(port, type, gzip_frame(at_limit))
          assert {"8", message} = say_hello(port, type, gzip_frame(over))
          assert message =~ "(#{@limit + 1} bytes, the limit is #{@limit} bytes)"
        end
      end)

      run_server(RouteServer, fn port ->
        for type <- [:grpc, :web] do
          assert {"0", _} = route_chat(port, type, [gzip_frame(note_of_size(@limit))])
          assert {"8", _} = route_chat(port, type, [gzip_frame(note_of_size(@limit + 1))])
        end
      end)
    end

    test "is held to its wire size only when the receive limit is not set" do
      Application.put_env(:grpc, :max_message_length, @limit)

      # The replies are not compressed, so this error shows that the request was read.
      run_server(HelloServer, fn port ->
        assert {"8", message} = say_hello(port, :grpc, gzip_frame(hello_of_size(2 * @limit)))
        assert message =~ "Encoded message is too large"
      end)

      run_server(RouteServer, fn port ->
        frame = gzip_frame(note_of_size(2 * @limit))
        assert {"8", message} = route_chat(port, :grpc, [frame])
        assert message =~ "Encoded message is too large"
      end)
    end
  end

  # An encoded HelloRequest of exactly `size` bytes, for sizes that need a 2-byte length.
  defp hello_of_size(size) do
    request = Protobuf.encode(%Helloworld.HelloRequest{name: String.duplicate("x", size - 3)})
    ^size = byte_size(request)
    request
  end

  defp note_of_size(size) do
    note = Protobuf.encode(%Routeguide.RouteNote{message: String.duplicate("x", size - 3)})
    ^size = byte_size(note)
    note
  end

  defp frame(message), do: <<0, byte_size(message)::32, message::binary>>

  defp gzip_frame(message) do
    compressed = :zlib.gzip(message)
    <<1, byte_size(compressed)::32, compressed::binary>>
  end

  defp say_hello(port, type, frame) do
    call(port, type, "/helloworld.Greeter/SayHello", frame)
  end

  defp route_chat(port, type, frames) do
    call(port, type, "/routeguide.RouteGuide/RouteChat", IO.iodata_to_binary(frames))
  end

  # Returns the status with the error message, or with the reply's frames when it is OK.
  defp call(port, type, path, body) do
    body = if type == :web_text, do: Base.encode64(body), else: body
    conn = open(port)
    ref = :gun.post(conn, path, request_headers(type, body), body)
    result = response(conn, ref, type)
    :gun.close(conn)
    result
  end

  defp unfinished_call(port, path, type, data) do
    conn = open(port)
    ref = :gun.post(conn, path, request_headers(type, data))
    :gun.data(conn, ref, :nofin, data)
    result = response(conn, ref, type)
    :gun.close(conn)
    result
  end

  defp request_headers(type, body) do
    content_type =
      case type do
        :grpc -> "application/grpc+proto"
        :web -> "application/grpc-web+proto"
        :web_text -> "application/grpc-web-text"
      end

    headers = [
      {"content-type", content_type},
      {"te", "trailers"},
      {"grpc-accept-encoding", "gzip"}
    ]

    case body do
      <<1, _::binary>> -> [{"grpc-encoding", "gzip"} | headers]
      "AQ" <> _ -> [{"grpc-encoding", "gzip"} | headers]
      _ -> headers
    end
  end

  defp open(port) do
    {:ok, conn} = :gun.open(~c"localhost", port, %{protocols: [:http2]})
    {:ok, :http2} = :gun.await_up(conn, 5_000)
    conn
  end

  defp response(conn, ref, type), do: response(conn, ref, type, [], <<>>)

  defp response(conn, ref, type, headers, data) do
    case :gun.await(conn, ref, 5_000) do
      {:response, :fin, 200, new} -> result(type, headers ++ new, data)
      {:response, :nofin, 200, new} -> response(conn, ref, type, headers ++ new, data)
      {:data, :fin, chunk} -> result(type, headers, data <> chunk)
      {:data, :nofin, chunk} -> response(conn, ref, type, headers, data <> chunk)
      {:trailers, new} -> result(type, headers ++ new, data)
    end
  end

  defp result(type, headers, data) do
    {messages, trailers} = data |> decode_body(type) |> split_frames(<<>>)
    headers = headers ++ trailers
    {"grpc-status", status} = List.keyfind(headers, "grpc-status", 0)

    case status do
      "0" ->
        {status, messages}

      _ ->
        {"grpc-message", message} = List.keyfind(headers, "grpc-message", 0)
        {status, URI.decode(message)}
    end
  end

  # gRPC-Web-text pads each chunk on its own.
  defp decode_body(data, :web_text) do
    ~r"[A-Za-z0-9+/]+=*"
    |> Regex.scan(data)
    |> Enum.map_join(fn [chunk] -> Base.decode64!(chunk) end)
  end

  defp decode_body(data, _type), do: data

  # Splits a body into its message frames and the headers of a gRPC-Web trailers frame.
  defp split_frames(<<0x80, length::32, text::binary-size(length)>>, messages) do
    trailers =
      for line <- String.split(text, "\r\n", trim: true) do
        [name, value] = String.split(line, ":", parts: 2)
        {name, String.trim(value)}
      end

    {messages, trailers}
  end

  defp split_frames(<<flag, length::32, message::binary-size(length), rest::binary>>, messages) do
    split_frames(rest, messages <> <<flag, length::32, message::binary>>)
  end

  defp split_frames(<<>>, messages), do: {messages, []}

  defp run_server(server, func) do
    {:ok, _pid, port} = GRPC.Server.start(server, 0)

    try do
      func.(port)
    after
      GRPC.Server.stop(server)
    end
  end
end
