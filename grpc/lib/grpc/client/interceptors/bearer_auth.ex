defmodule GRPC.Client.Interceptors.BearerAuth do
  @moduledoc """
  Sends a bearer token with each RPC, fetched when the RPC starts.

      {:ok, channel} =
        GRPC.Stub.connect("api.example.com:443",
          cred: GRPC.Credential.new(ssl: ssl_opts),
          interceptors: [
            {GRPC.Client.Interceptors.BearerAuth, token: &MyApp.Token.fetch/0}
          ]
        )

  A bearer token gives access to whoever holds it, so use it only over TLS.

  ## Options

    * `:token` (required) - a zero-arity function that returns `{:ok, token}` or
      `{:error, reason}`. `token` is a `b64token` as
      [RFC 6750](https://www.rfc-editor.org/rfc/rfc6750#section-2.1) defines it,
      without the `Bearer` prefix: letters, digits and `-._~+/`, then optional
      `=` padding.

  The function runs once for each RPC. A client-streaming or bidirectional RPC
  calls it when the stream opens, not for each message. It runs in the process
  that makes the call, on every call, so cache the token if fetching it is slow.
  Getting, caching and refreshing tokens is up to the application.

  ## Failures

  If the provider returns an error or an invalid token, raises, exits or throws,
  the interceptor stops the request with an `UNAUTHENTICATED` `GRPC.RPCError`.
  Unary and server-streaming calls return `{:error, error}`. Client-streaming
  and bidirectional calls raise it, because they return a stream. The reason
  for the failure is neither logged nor put in the error, because it can hold
  secrets.

  ## Existing `authorization` metadata

  The token replaces any `authorization` entry, in any letter case, in the
  channel `:headers`, in the headers of the stream and in the `:metadata` option
  of a call.

  ## Order

  The last interceptor in the `:interceptors` list runs first. Interceptors
  listed before this one therefore run after it and see the token in the stream
  headers. Keep them from logging it.
  """

  @behaviour GRPC.Client.Interceptor

  alias GRPC.Client.Stream

  @impl GRPC.Client.Interceptor
  def init(opts) do
    case Keyword.get(opts, :token) do
      provider when is_function(provider, 0) ->
        provider

      _ ->
        # The value is left out of the message: it can be a token.
        raise ArgumentError, "the :token option must be a zero-arity function"
    end
  end

  @impl GRPC.Client.Interceptor
  def call(stream, request, next, provider) do
    case fetch_token(provider) do
      {:ok, token} ->
        stream
        |> put_authorization("Bearer " <> token)
        |> next.(request)
        |> clear_credentials()

      :error ->
        fail(stream)
    end
  end

  # Open request streams are also included in RPC stop telemetry.
  defp clear_credentials(%Stream{} = stream) do
    %{
      stream
      | headers: Map.delete(stream.headers, "authorization"),
        payload: Map.delete(stream.payload, :replace_authorization)
    }
  end

  defp clear_credentials(result), do: result

  defp fail(%{grpc_type: type}) when type in [:client_stream, :bidirectional_stream] do
    raise GRPC.RPCError, status: :unauthenticated
  end

  defp fail(_stream), do: {:error, GRPC.RPCError.new(:unauthenticated)}

  # Only the provider is guarded. Errors from the rest of the call pass through.
  defp fetch_token(provider) do
    with {:ok, token} when is_binary(token) <- provider.(),
         true <- Regex.match?(~r/\A[A-Za-z0-9\-._~+\/]+=*\z/, token) do
      {:ok, token}
    else
      _ -> :error
    end
  catch
    _kind, _reason -> :error
  end

  defp put_authorization(%{channel: channel} = stream, value) do
    channel = %{channel | headers: Stream.drop_authorization(channel.headers)}
    headers = Stream.drop_authorization(stream.headers || %{})

    %{stream | channel: channel, headers: headers}
    |> Stream.put_headers(%{"authorization" => value})
    |> Stream.put_payload(:replace_authorization, true)
  end
end
