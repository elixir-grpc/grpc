defmodule GRPC.Client.HTTPStatusTest do
  use ExUnit.Case, async: true

  alias GRPC.Client.HTTPStatus
  alias GRPC.Status

  test "maps HTTP errors without grpc-status" do
    for {http, expected} <- [
          {400, Status.internal()},
          {401, Status.unauthenticated()},
          {403, Status.permission_denied()},
          {404, Status.unimplemented()},
          {429, Status.unavailable()},
          {502, Status.unavailable()},
          {503, Status.unavailable()},
          {504, Status.unavailable()},
          {418, Status.unknown()}
        ] do
      assert {:error, %GRPC.RPCError{status: ^expected}} =
               HTTPStatus.check(http, [], GRPC.Codec.Proto)
    end
  end
end
