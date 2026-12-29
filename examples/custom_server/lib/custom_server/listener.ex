defmodule CustomServer.Listener do
  @moduledoc """
  A server with its own listener, using only the public API of `grpc_server`:
  `GRPC.Server.method/2`, `GRPC.Server.invoke/4` and `GRPC.Server.Transport`.
  """

  use Supervisor

  alias CustomServer.Wire

  @behaviour GRPC.Server.Transport

  @doc "Options: `:target`, a `GRPC.Endpoint` or `GRPC.Server`, and `:port`."
  def start_link(opts), do: Supervisor.start_link(__MODULE__, opts)

  def port(listener) do
    {_, acceptor, _, _} =
      listener |> Supervisor.which_children() |> List.keyfind(:acceptor, 0)

    send(acceptor, {:port, self()})

    receive do
      {:port, port} -> port
    end
  end

  @doc "The processes of the connections that are open."
  def connections(listener) do
    {_, tasks, _, _} = listener |> Supervisor.which_children() |> List.keyfind(Task.Supervisor, 0)
    Task.Supervisor.children(tasks)
  end

  @impl Supervisor
  def init(opts) do
    target = Keyword.fetch!(opts, :target)
    port = Keyword.get(opts, :port, 0)
    listener = self()

    acceptor = %{
      id: :acceptor,
      start: {Task, :start_link, [fn -> listen(listener, target, port) end]}
    }

    Supervisor.init([Task.Supervisor, acceptor], strategy: :one_for_all)
  end

  defp listen(listener, target, port) do
    {:ok, socket} =
      :gen_tcp.listen(
        port,
        [ip: {127, 0, 0, 1}, reuseaddr: true, sndbuf: 65_536] ++ Wire.options()
      )

    {_, tasks, _, _} = listener |> Supervisor.which_children() |> List.keyfind(Task.Supervisor, 0)
    {:ok, port} = :inet.port(socket)

    # Accepting in its own process leaves this one to answer `port/1`.
    spawn_link(fn -> accept(socket, tasks, target) end)
    answer_port(port)
  end

  defp answer_port(port) do
    receive do
      {:port, from} ->
        send(from, {:port, port})
        answer_port(port)
    end
  end

  defp accept(listen_socket, tasks, target) do
    {:ok, socket} = :gen_tcp.accept(listen_socket)

    {:ok, connection} =
      Task.Supervisor.start_child(tasks, fn ->
        receive do
          :socket_ready -> serve(socket, target)
        end
      end)

    :ok = :gen_tcp.controlling_process(socket, connection)
    send(connection, :socket_ready)
    accept(listen_socket, tasks, target)
  end

  defp serve(socket, target) do
    with {:ok, {:call, path, metadata, timeout}} <- Wire.read(socket, 5_000),
         {:ok, request} <- request(socket, GRPC.Server.method(target, path)),
         {:ok, peer} <- :inet.peername(socket) do
      context = %GRPC.Server.Context{
        transport: __MODULE__,
        state: %{socket: socket, packet: nil, reader: nil},
        metadata: metadata,
        peer: peer,
        deadline: deadline(timeout)
      }

      # From here on a closed connection reaches `handle_info/2`.
      activate(socket)
      GRPC.Server.invoke(target, path, request, context)
    end
  end

  defp deadline(:infinity), do: nil
  defp deadline(timeout), do: System.monotonic_time(:millisecond) + timeout

  # An unknown path: `invoke/4` answers it.
  defp request(_socket, :error), do: {:ok, nil}

  defp request(socket, {:ok, %{grpc_type: type} = method})
       when type in [:unary, :server_stream] do
    with {:ok, {:message, bytes}} <- Wire.read(socket, 5_000),
         {:ok, :end} <- Wire.read(socket, 5_000) do
      {:ok, method.request.decode(bytes)}
    end
  end

  defp request(_socket, {:ok, method}), do: {:ok, requests(self(), method.request)}

  # The handler runs in another process than the socket's owner, so it asks the
  # owner for each message. The owner reads the next one only when it is asked,
  # and TCP holds the client back meanwhile.
  defp requests(owner, module) do
    Stream.resource(
      fn -> :open end,
      fn :open ->
        ref = make_ref()
        send(owner, {:read, self(), ref})

        receive do
          {^ref, {:message, bytes}} -> {[module.decode(bytes)], :open}
          {^ref, :end} -> {:halt, :open}
        end
      end,
      fn _ -> :ok end
    )
  end

  @impl GRPC.Server.Transport
  def send_headers(state, headers), do: write(state, {:headers, headers}, :infinity)

  @impl GRPC.Server.Transport
  def send_message(state, message, opts) do
    case opts[:compressor] do
      nil ->
        bytes = message.__struct__.encode(message)
        write(state, {:message, bytes}, opts[:timeout])

      _compressor ->
        {:error, GRPC.RPCError.exception(:unimplemented, "Compression is not supported"), state}
    end
  end

  @impl GRPC.Server.Transport
  def finish(%{socket: socket} = state, status, trailers) do
    {code, message, details} = status_fields(status)
    Wire.write(socket, {:status, code, message, details, trailers}, 1_000)

    # Closing with unread requests would reset the connection, and the client
    # could lose the status. Stop writing and read until the client closes.
    :gen_tcp.shutdown(socket, :write)
    :inet.setopts(socket, active: false)
    drain(socket, System.monotonic_time(:millisecond) + 1_000)
    :gen_tcp.close(socket)
    state
  end

  @impl GRPC.Server.Transport
  def handle_info({:tcp, socket, data}, %{socket: socket} = state),
    do: {:ok, deliver(%{state | packet: Wire.decode(data)})}

  def handle_info({:tcp_closed, socket}, %{socket: socket} = state), do: {:cancel, state}
  def handle_info({:tcp_error, socket, _}, %{socket: socket} = state), do: {:cancel, state}

  def handle_info({:read, from, ref}, state),
    do: {:ok, deliver(%{state | reader: {from, ref}})}

  def handle_info(_message, state), do: {:ok, state}

  # Holds at most one packet, and arms the socket again only once it is taken.
  defp deliver(%{packet: packet, reader: {from, ref}} = state) when packet != nil do
    send(from, {ref, packet})
    activate(state.socket)
    %{state | packet: nil, reader: nil}
  end

  defp deliver(state), do: state

  defp activate(socket), do: :inet.setopts(socket, active: :once)

  defp write(%{socket: socket} = state, term, timeout) do
    case Wire.write(socket, term, timeout) do
      :ok -> {:ok, state}
      {:error, reason} -> {:error, reason, state}
    end
  end

  defp status_fields(:ok), do: {0, "", []}

  defp status_fields({:error, error}) do
    details = Enum.map(error.details || [], &Google.Protobuf.Any.encode/1)
    {error.status, error.message, details}
  end

  defp drain(socket, deadline) do
    left = deadline - System.monotonic_time(:millisecond)

    if left > 0 do
      case :gen_tcp.recv(socket, 0, left) do
        {:ok, _} -> drain(socket, deadline)
        {:error, _} -> :ok
      end
    end
  end
end
