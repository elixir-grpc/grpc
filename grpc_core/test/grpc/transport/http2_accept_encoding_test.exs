defmodule GRPC.Transport.HTTP2AcceptEncodingTest do
  use ExUnit.Case, async: true

  alias GRPC.Transport.HTTP2

  @stream %{
    codec: GRPC.Codec.Proto,
    compressor: nil,
    accepted_compressors: [],
    channel: %{headers: %{}},
    headers: %{}
  }

  defp accept_encoding_header(accepted_compressors) do
    %{@stream | accepted_compressors: accepted_compressors}
    |> HTTP2.client_headers_without_reserved()
    |> Enum.find(fn {k, _v} -> k == "grpc-accept-encoding" end)
  end

  describe "grpc-accept-encoding header" do
    test "no accepted compressors sends no header" do
      assert accept_encoding_header([]) == nil
    end

    test "one accepted compressor is sent" do
      assert accept_encoding_header([GRPC.Compressor.Gzip]) == {"grpc-accept-encoding", "gzip"}
    end

    test "every accepted compressor is sent" do
      assert accept_encoding_header([GRPC.Compressor.Gzip, %{name: "deflate"}]) ==
               {"grpc-accept-encoding", "gzip,deflate"}
    end
  end
end
