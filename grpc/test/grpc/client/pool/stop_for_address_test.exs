defmodule GRPC.Client.Pool.StopForAddressTest do
  use ExUnit.Case, async: true

  @subject GRPC.Client.Pool

  describe "stop_for_address/1" do
    test "returns :ok when no pool is registered" do
      assert :ok = @subject.stop_for_address(make_ref())
    end

    test "returns :ok when the supervisor stops with another reason" do
      pool_ref = make_ref()

      # Stands in for a pool supervisor that its parent is already shutting
      # down: it ends with :shutdown, not with the :normal that was asked for.
      pid =
        register_fake_supervisor(pool_ref, fn ->
          receive do
            {:system, _from, {:terminate, :normal}} -> exit(:shutdown)
          end
        end)

      ref = Process.monitor(pid)

      assert :ok = @subject.stop_for_address(pool_ref)
      assert_receive {:DOWN, ^ref, :process, ^pid, :shutdown}
    end
  end

  defp register_fake_supervisor(pool_ref, fun) do
    test_pid = self()

    pid =
      spawn(fn ->
        {:ok, _} =
          Registry.register(
            GRPC.Client.Pool.Registry,
            {GRPC.Client.Pool.Supervisor, pool_ref},
            nil
          )

        send(test_pid, :registered)
        fun.()
      end)

    assert_receive :registered
    pid
  end
end
