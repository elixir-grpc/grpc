defmodule GRPC.Integration.ClientFailoverTest do
  # async: false, because it toggles `:pool_enabled`.
  use ExUnit.Case, async: false

  alias GRPC.Client.Adapters.Gun
  alias GRPC.Client.Adapters.Mint

  defmodule One do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(_request, _stream), do: %Helloworld.HelloReply{message: "one"}
  end

  defmodule Two do
    use GRPC.Server, service: Helloworld.Greeter.Service

    def say_hello(_request, _stream), do: %Helloworld.HelloReply{message: "two"}
  end

  setup do
    previous = Application.get_env(:grpc, :pool_enabled)
    on_exit(fn -> Application.put_env(:grpc, :pool_enabled, previous) end)

    {:ok, _, one} = GRPC.Server.start(One, 0)
    {:ok, _, two} = GRPC.Server.start(Two, 0)

    on_exit(fn ->
      GRPC.Server.stop(One)
      GRPC.Server.stop(Two)
    end)

    %{one: one, two: two}
  end

  # Gun reconnects by itself. Mint does so only with `:retry`, and without it the
  # client redials the address.
  modes = [
    {"Gun", Gun, [await_timeout: 1_000]},
    {"Mint", Mint, []},
    {"Mint with :retry", Mint, [retry: :infinity]}
  ]

  for {name, adapter, adapter_opts} <- modes, pool? <- [false, true] do
    describe "#{name}, pool_enabled: #{pool?}" do
      setup do
        Application.put_env(:grpc, :pool_enabled, unquote(pool?))
        %{opts: [adapter: unquote(adapter), adapter_opts: unquote(adapter_opts)]}
      end

      test "pick_first follows the resolver order at startup and on updates", context do
        %{one: one, two: two, opts: opts} = context

        forward = connect([one, two], :pick_first, opts)
        reverse = connect([two, one], :pick_first, opts)
        assert replies(forward, 3) == %{"one" => 3}
        assert replies(reverse, 3) == %{"two" => 3}

        update(reverse, [one, two])
        assert replies(reverse, 3) == %{"one" => 3}
      end

      test "a lost backend leaves the picks and returns when it is back", context do
        %{one: one, two: two, opts: opts} = context

        first = connect([one, two], :pick_first, opts)
        balanced = connect([one, two], :round_robin, opts)
        assert replies(balanced, 4) == %{"one" => 2, "two" => 2}

        GRPC.Server.stop(One)

        eventually(fn ->
          replies(first, 4) == %{"two" => 4} and replies(balanced, 4) == %{"two" => 4}
        end)

        cold = connect([one, two], :pick_first, opts)
        assert replies(cold, 4) == %{"two" => 4}

        {:ok, _, ^one} = GRPC.Server.start(One, one)

        eventually(fn ->
          replies(balanced, 4) == %{"one" => 2, "two" => 2} and
            replies(first, 2) == %{"one" => 2}
        end)
      end

      test "with every backend lost, calls fail until one is back", context do
        %{one: one, opts: opts} = context

        channel = connect([one], :round_robin, opts)
        # A lone pooled address connects after `connect/2` returns.
        assert replies(channel, 1) == %{"one" => 1}
        GRPC.Server.stop(One)
        eventually(fn -> replies(channel, 1) == %{unavailable: 1} end)

        {:ok, _, ^one} = GRPC.Server.start(One, one)
        eventually(fn -> replies(channel, 1) == %{"one" => 1} end)
      end
    end
  end

  test "adding a backend skips an empty pool on the first call", %{one: one, two: two} do
    Application.put_env(:grpc, :pool_enabled, true)
    channel = connect([one], :pick_first, adapter: Mint)
    assert replies(channel, 1) == %{"one" => 1}
    GRPC.Server.stop(One)
    eventually(fn -> replies(channel, 1) == %{unavailable: 1} end)

    update(channel, [one, two])
    assert replies(channel, 3) == %{"two" => 3}
  end

  test "a multi-slot pool dials a dead address once", %{one: one} do
    Application.put_env(:grpc, :pool_enabled, true)
    test = self()

    # Called once for each dial.
    failing_hosts = fn ->
      send(test, :dial)
      ["127.0.0.2"]
    end

    {:ok, channel} =
      GRPC.Client.Connection.connect("ipv4:127.0.0.2:#{one},127.0.0.1:#{one}",
        adapter: GRPC.Test.FailingClientAdapter,
        adapter_opts: [failing_hosts: failing_hosts],
        pool: %{size: 3},
        name: make_ref()
      )

    on_exit(fn -> GRPC.Client.Connection.disconnect(channel) end)

    # One for the dead address, three for the live one.
    for _ <- 1..4 do
      assert_received :dial
    end

    refute_received :dial
  end

  test "a reused Gun connection reports transport loss to its new owner", %{one: one} do
    channel = %GRPC.Channel{host: "127.0.0.1", port: one, ref: make_ref(), adapter: Gun}
    {:ok, original} = Task.async(fn -> Gun.connect(channel, []) end) |> Task.await()
    on_exit(fn -> Gun.disconnect(original) end)
    %{conn_pid: pid} = original.adapter_payload

    assert {:ok, %{adapter_payload: %{conn_pid: ^pid}}} = Gun.connect(channel, [])
    GRPC.Server.stop(One)
    assert_receive {:elixir_grpc, :transport, ^pid, :down}, 5_000
    assert {:error, :not_connected} = Gun.connect(channel, [])

    {:ok, _, ^one} = GRPC.Server.start(One, one)
    assert_receive {:elixir_grpc, :transport, ^pid, :up}, 5_000
  end

  defp connect(ports, policy, opts) do
    target = "ipv4:" <> Enum.map_join(ports, ",", &"127.0.0.1:#{&1}")
    opts = Keyword.merge([lb_policy: policy, name: make_ref()], opts)
    {:ok, channel} = GRPC.Stub.connect(target, opts)
    on_exit(fn -> GRPC.Stub.disconnect(channel) end)
    channel
  end

  # Sends the update a background resolver would send.
  defp update(channel, ports) do
    [{pid, _}] =
      Registry.lookup(GRPC.Client.Registry, {GRPC.Client.Connection, channel.ref})

    addresses = Enum.map(ports, &%{address: "127.0.0.1", port: &1})
    send(pid, {:resolver_update, {:ok, %{addresses: addresses, service_config: nil}}})
    :sys.get_state(pid)
  end

  defp replies(channel, count) do
    Enum.frequencies_by(1..count, fn _ ->
      request = %Helloworld.HelloRequest{name: "x"}

      case Helloworld.Greeter.Stub.say_hello(channel, request, timeout: 800) do
        {:ok, reply} -> reply.message
        {:error, error} -> error_name(error)
      end
    end)
  end

  defp error_name(%GRPC.RPCError{status: status}) do
    if status == GRPC.Status.unavailable() do
      :unavailable
    else
      status
    end
  end

  defp eventually(fun), do: eventually(fun, 200)

  defp eventually(fun, attempts) do
    cond do
      fun.() ->
        :ok

      attempts == 0 ->
        flunk("condition not met")

      true ->
        Process.sleep(50)
        eventually(fun, attempts - 1)
    end
  end
end
