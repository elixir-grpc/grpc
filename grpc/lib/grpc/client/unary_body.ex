defmodule GRPC.Client.UnaryBody do
  @moduledoc false
  # A unary or client-streaming reply is one message, which gRPC-web may follow with
  # one trailers frame. The adapters buffer the whole reply before they return, so
  # they check each chunk here: `:max_message_length` alone would let a server send
  # any number of messages under the limit.

  @multiple_messages "Received more than one message in the reply to a unary or client-streaming call"
  @min_trailers_limit 65_536

  @type t :: {:prefix, binary} | {:message, non_neg_integer} | {:trailers, binary}

  @spec new() :: t
  def new, do: {:prefix, <<>>}

  @spec scan(t, binary) :: {:ok, t} | {:error, Exception.t()}
  def scan({:prefix, buffer}, data) do
    case buffer <> data do
      <<_flag::8, length::32, rest::binary>> -> scan({:message, length}, rest)
      partial -> {:ok, {:prefix, partial}}
    end
  end

  def scan({:message, remaining}, data) when byte_size(data) <= remaining,
    do: {:ok, {:message, remaining - byte_size(data)}}

  def scan({:message, remaining}, data) do
    <<_message::binary-size(^remaining), rest::binary>> = data
    scan({:trailers, <<>>}, rest)
  end

  def scan({:trailers, <<>>}, <<0::1, _::7, _::binary>>) do
    {:error, GRPC.RPCError.exception(:unimplemented, @multiple_messages)}
  end

  def scan({:trailers, buffer}, data) do
    buffer = buffer <> data

    if trailers_frame?(buffer),
      do: {:ok, {:trailers, buffer}},
      else: {:error, error()}
  end

  @doc "The most a reply can hold when the codec hides its frames until it is unpacked."
  def max_packed_size do
    2 * (GRPC.Client.MessageLimit.max_message_length() + trailers_limit() + 10)
  end

  def missing_message do
    {:error, GRPC.RPCError.exception(:unimplemented, "Missing reply message")}
  end

  def error do
    GRPC.RPCError.exception(
      status: :internal,
      message: @multiple_messages
    )
  end

  defp trailers_frame?(<<>>), do: true

  defp trailers_frame?(<<_flag::8, length::32, rest::binary>>),
    do: length <= trailers_limit() and byte_size(rest) <= length

  defp trailers_frame?(_partial_prefix), do: true

  defp trailers_limit,
    do: max(GRPC.Client.MessageLimit.max_message_length(), @min_trailers_limit)
end
