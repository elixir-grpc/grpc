defmodule GRPC.Client.HTTPStatus do
  @moduledoc false

  def check(200, _headers), do: :ok

  def check(status, headers) do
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
end
