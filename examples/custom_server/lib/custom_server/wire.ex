defmodule CustomServer.Wire do
  @moduledoc """
  The example's own protocol: one TCP connection per call, carrying Erlang terms
  behind a 4-byte length.

  The client sends `{:call, path, metadata, timeout}`, `{:message, bytes}` for
  each request and `:end`. Closing the connection cancels the call. The server
  sends `{:headers, headers}`, `{:message, bytes}` for each reply and
  `{:status, code, message, details, trailers}`.

  It has no authentication of its own and no TLS; it is not meant for production.
  """

  @options [:binary, packet: 4, packet_size: 4_000_000, active: false]
  # Bounds a write of a call without a deadline.
  @write_timeout 30_000

  def options, do: @options

  def write(socket, term, timeout \\ :infinity) do
    timeout = if timeout == :infinity, do: @write_timeout, else: timeout
    :ok = ignore_closed(:inet.setopts(socket, send_timeout: timeout, send_timeout_close: true))
    :gen_tcp.send(socket, :erlang.term_to_binary(term))
  end

  def read(socket, timeout \\ :infinity) do
    with {:ok, data} <- :gen_tcp.recv(socket, 0, timeout) do
      {:ok, decode(data)}
    end
  end

  def decode(data), do: :erlang.binary_to_term(data, [:safe])

  # A closed socket is reported by the send that follows.
  defp ignore_closed(_result), do: :ok
end
