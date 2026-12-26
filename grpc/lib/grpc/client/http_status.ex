defmodule GRPC.Client.HTTPStatus do
  @moduledoc false

  def check(200, headers, codec) do
    if Enum.any?(headers, fn
         {"content-type", content_type} -> supported_content_type?(content_type, codec)
         _ -> false
       end) do
      :ok
    else
      {:error, GRPC.RPCError.exception(GRPC.Status.unknown(), "unexpected non-gRPC content-type")}
    end
  end

  def check(status, headers, _codec) do
    if List.keymember?(headers, "grpc-status", 0) do
      :ok
    else
      {:error,
       GRPC.RPCError.exception(fallback(status), "status got is #{status} instead of 200")}
    end
  end

  # https://github.com/grpc/grpc/blob/master/doc/http-grpc-status-mapping.md
  defp fallback(400), do: :internal
  defp fallback(401), do: :unauthenticated
  defp fallback(403), do: :permission_denied
  defp fallback(404), do: :unimplemented
  defp fallback(status) when status in [429, 502, 503, 504], do: :unavailable
  defp fallback(_status), do: :unknown

  defp supported_content_type?("application/json", GRPC.Codec.JSON), do: true
  defp supported_content_type?("application/grpc-web-text", GRPC.Codec.WebText), do: true
  defp supported_content_type?(content_type, _codec), do: grpc_content_type?(content_type)

  defp grpc_content_type?("application/grpc"), do: true
  defp grpc_content_type?("application/grpc+" <> _subtype), do: true
  defp grpc_content_type?("application/grpc;" <> _parameters), do: true
  defp grpc_content_type?(_content_type), do: false
end
