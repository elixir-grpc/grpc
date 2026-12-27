defmodule Interop.MintConnectionReuseTest do
  use ExUnit.Case, async: false

  alias GRPC.Client.Adapters.Mint
  alias Interop.Client

  test "Mint completes new calls after repeated expired streams" do
    {:ok, _pid} =
      case DynamicSupervisor.start_link(strategy: :one_for_one, name: GRPC.Client.Supervisor) do
        {:ok, pid} -> {:ok, pid}
        {:error, {:already_started, pid}} -> {:ok, pid}
      end

    {:ok, _pid, port} = GRPC.Server.start_endpoint(Interop.Endpoint, 0)

    try do
      results =
        1..4
        |> Task.async_stream(
          fn _ ->
            channel = Client.connect("127.0.0.1:#{port}", adapter: Mint)

            try do
              for _round <- 1..40 do
                Client.empty_unary!(channel)
                Client.timeout_on_sleeping_server!(channel)
                Client.empty_unary!(channel)
              end

              :ok
            after
              GRPC.Stub.disconnect(channel)
            end
          end,
          max_concurrency: 4,
          ordered: false,
          timeout: :infinity
        )
        |> Enum.to_list()

      assert results == List.duplicate({:ok, :ok}, 4)
    after
      GRPC.Server.stop_endpoint(Interop.Endpoint)
    end
  end
end
