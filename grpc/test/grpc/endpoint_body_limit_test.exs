defmodule GRPC.EndpointBodyLimitTest do
  # A server started with GRPC.Server.start_endpoint/3 must keep the handler's
  # 4 MiB default body limit: start_endpoint/3 used to insert max_body_size: nil,
  # which Map.get/3 in the handler read back as "no limit".
  use ExUnit.Case, async: false
  import ExUnit.CaptureLog

  defmodule EndpointServer do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(_req, _stream) do
      %Helloworld.HelloReply{message: "ok"}
    end
  end

  defmodule Endpoint do
    use GRPC.Endpoint
    run(EndpointServer)
  end

  # A 6 MiB body above the 4 MiB default: 1 MiB declared message plus trailing
  # bytes, so the message-length check passes and the body limit must refuse it.
  @declared 1_048_576
  @trailing 5_242_880

  defp body do
    message = :binary.copy(<<?a>>, @declared)
    <<0::8, @declared::32, message::binary, :binary.copy(<<?b>>, @trailing)::binary>>
  end

  defp open_h2(port) do
    {:ok, conn} = :gun.open(~c"localhost", port, %{protocols: [:http2]})
    {:ok, :http2} = :gun.await_up(conn, 5_000)
    conn
  end

  defp find_status(headers) do
    case List.keyfind(headers, "grpc-status", 0) do
      {"grpc-status", v} -> v
      nil -> nil
    end
  end

  defp collect_status(conn, ref, last \\ nil) do
    case :gun.await(conn, ref, 30_000) do
      {:response, :fin, _s, h} -> find_status(h) || last
      {:response, :nofin, _s, h} -> collect_status(conn, ref, find_status(h) || last)
      {:data, :fin, _} -> last
      {:data, :nofin, _} -> collect_status(conn, ref, last)
      {:trailers, t} -> find_status(t) || last
      {:error, r} -> flunk("gun error: #{inspect(r)}")
    end
  end

  defp post(port, b) do
    conn = open_h2(port)

    ref =
      :gun.post(
        conn,
        "/helloworld.Greeter/SayHello",
        [{"content-type", "application/grpc+proto"}, {"te", "trailers"}],
        b
      )

    status = collect_status(conn, ref)
    :gun.close(conn)
    status
  end

  test "start_endpoint applies the 4 MiB default and refuses a larger body" do
    log =
      capture_log(fn ->
        {:ok, _pid, port} = GRPC.Server.start_endpoint(Endpoint, 0)

        try do
          assert post(port, body()) == "8"
        after
          GRPC.Server.stop_endpoint(Endpoint)
        end
      end)

    assert log =~ "Request body exceeded max_body_size"
  end

  test "an explicit max_body_size: nil keeps the default limit" do
    capture_log(fn ->
      {:ok, _pid, port} = GRPC.Server.start_endpoint(Endpoint, 0, max_body_size: nil)

      try do
        assert post(port, body()) == "8"
      after
        GRPC.Server.stop_endpoint(Endpoint)
      end
    end)
  end

  test "start_endpoint still accepts a body within the default" do
    {:ok, _pid, port} = GRPC.Server.start_endpoint(Endpoint, 0)

    try do
      payload = Protobuf.encode(%Helloworld.HelloRequest{name: "hi"})
      assert post(port, <<0::8, byte_size(payload)::32, payload::binary>>) == "0"
    after
      GRPC.Server.stop_endpoint(Endpoint)
    end
  end
end
