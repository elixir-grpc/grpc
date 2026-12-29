defmodule GRPC.Client.UnaryBodyTest do
  use ExUnit.Case, async: true

  alias GRPC.Client.UnaryBody

  @message <<0, 3::32, "abc">>
  @trailers <<128, 14::32, "grpc-status: 0">>

  test "accepts one message and a trailers frame, split anywhere" do
    body = @message <> @trailers

    for at <- 0..byte_size(body) do
      <<head::binary-size(^at), tail::binary>> = body
      assert {:ok, frames} = UnaryBody.scan(UnaryBody.new(), head)
      assert {:ok, _} = UnaryBody.scan(frames, tail)
    end
  end

  test "refuses a second message as soon as its flag arrives" do
    for extra <- [@message, <<0>>, <<1>>] do
      assert {:error, %GRPC.RPCError{status: 12}} =
               UnaryBody.scan(UnaryBody.new(), @message <> extra)
    end
  end

  test "refuses oversized trailers and anything after the trailers" do
    for extra <- [@trailers <> "x", <<128, 0xFFFFFFFF::32>>] do
      assert {:error, %GRPC.RPCError{status: 13}} =
               UnaryBody.scan(UnaryBody.new(), @message <> extra)
    end
  end
end
