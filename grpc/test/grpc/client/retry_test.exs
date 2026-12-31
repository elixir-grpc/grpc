defmodule GRPC.Client.RetryTest do
  use ExUnit.Case, async: true

  alias GRPC.Client.Retry
  alias GRPC.Client.Retry.Config
  alias GRPC.Client.Retry.Throttle
  alias GRPC.Client.ServiceConfig

  @policy %{
    "maxAttempts" => 3,
    "initialBackoff" => "0.1s",
    "maxBackoff" => "0.5s",
    "backoffMultiplier" => 2,
    "retryableStatusCodes" => ["UNAVAILABLE"]
  }

  defp config(entries, extra \\ %{}), do: Map.merge(%{"methodConfig" => entries}, extra)

  defp entry(name, overrides),
    do: %{"name" => [name], "retryPolicy" => Map.merge(@policy, overrides)}

  test "the most specific entry wins without merging" do
    {:ok, parsed} =
      Config.parse(
        config([
          entry(%{}, %{"maxAttempts" => 2}),
          entry(%{"service" => "a.S"}, %{"maxAttempts" => 3}),
          entry(%{"service" => "a.S", "method" => "M"}, %{"maxAttempts" => 4}),
          %{"name" => [%{"service" => "a.S", "method" => "NoRetry"}]}
        ])
      )

    assert Config.policy(parsed, "a.S", "M").max_attempts == 4
    assert Config.policy(parsed, "a.S", "Other").max_attempts == 3
    assert Config.policy(parsed, "b.S", "M").max_attempts == 2
    assert Config.policy(parsed, "a.S", "NoRetry") == nil
  end

  test "rejects invalid policies" do
    for {field, value} <- [
          {"maxAttempts", 1},
          {"maxAttempts", 2.5},
          {"maxAttempts", nil},
          {"initialBackoff", "0s"},
          {"initialBackoff", "-1s"},
          {"initialBackoff", 1},
          {"maxBackoff", "1"},
          {"backoffMultiplier", 0},
          {"retryableStatusCodes", []},
          {"retryableStatusCodes", ["OK"]},
          {"retryableStatusCodes", ["NOPE"]}
        ] do
      assert {:error, _} = Config.parse(config([entry(%{}, %{field => value})])),
             "#{field}=#{inspect(value)} was accepted"
    end

    assert {:error, _} = Config.parse(config([entry(%{"method" => "M"}, %{})]))
    assert {:error, _} = Config.parse(config([entry(%{}, %{}), entry(%{}, %{})]))
    assert {:error, _} = Config.parse(%{"retryThrottling" => %{"maxTokens" => 0}})

    assert_raise ArgumentError, fn -> Retry.new_settings("{", 5, 10) end
    assert_raise ArgumentError, fn -> Retry.new_settings(nil, 0, 10) end
  end

  test "a resolved config replaces the default, and an invalid one changes nothing" do
    default = config([entry(%{}, %{"maxAttempts" => 2})])
    settings = Retry.new_settings(default, 5, 100)

    resolved = ServiceConfig.parse(Jason.encode!(config([entry(%{}, %{"maxAttempts" => 4})])))

    max = fn settings -> Config.policy(settings.config, "s", "m").max_attempts end

    for none <- [nil, %ServiceConfig{}, {:ok, %ServiceConfig{}}] do
      assert max.(Retry.update_settings(settings, none)) == 2
    end

    for shape <- [resolved, {:ok, resolved}] do
      assert max.(Retry.update_settings(settings, shape)) == 4
    end

    updated = Retry.update_settings(settings, resolved)

    invalid = ServiceConfig.parse(Jason.encode!(config([entry(%{}, %{"maxAttempts" => 1})])))

    assert ExUnit.CaptureLog.capture_log(fn ->
             assert Retry.update_settings(updated, invalid) == updated
           end) =~ "invalid service config"

    assert Retry.update_settings(updated, nil).config == settings.config
  end

  test "an unchanged throttling config keeps its tokens" do
    throttled = %{"retryThrottling" => %{"maxTokens" => 10, "tokenRatio" => 0.1}}
    settings = Retry.new_settings(throttled, 5, 100)
    resolved = ServiceConfig.parse(Jason.encode!(throttled))

    assert Retry.update_settings(settings, resolved).throttle == settings.throttle
  end

  test "backoff grows to the cap and jitter stays within 20%" do
    {:ok, parsed} = Config.parse(config([entry(%{}, %{})]))
    policy = Config.policy(parsed, "s", "m")

    assert Enum.map(0..4, &Retry.backoff(policy, &1, 1.0)) == [100, 200, 400, 500, 500]
    assert Retry.backoff(policy, 0, 0.8) == 80
    assert Retry.backoff(policy, 0, 1.2) == 120
    assert Retry.backoff(policy, 100_000, 1.0) == 500
  end

  test "concurrent failures deplete the bucket and successes refill it" do
    throttle = Throttle.new({100, 0.5})

    results =
      1..200
      |> Task.async_stream(fn _ -> Throttle.failure(throttle) end, max_concurrency: 50)
      |> Enum.map(fn {:ok, result} -> result end)

    assert Enum.count(results, &(&1 == :ok)) == 49
    assert :atomics.get(throttle.tokens, 1) == 0

    1..104 |> Task.async_stream(fn _ -> Throttle.success(throttle) end) |> Stream.run()
    assert Throttle.failure(throttle) == :ok
    assert Throttle.failure(throttle) == :throttled

    1..1000 |> Enum.each(fn _ -> Throttle.success(throttle) end)
    assert :atomics.get(throttle.tokens, 1) == 100_000
  end
end
