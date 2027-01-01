defmodule GRPC.Client.Retry.Config do
  @moduledoc false
  # Reads `methodConfig[].retryPolicy` and `retryThrottling` from a service config.
  # https://github.com/grpc/proposal/blob/master/A6-client-retries.md

  defstruct methods: %{}, throttling: nil

  @type t :: %__MODULE__{}

  defmodule Policy do
    @moduledoc false
    @enforce_keys [:max_attempts, :initial_backoff, :max_backoff, :multiplier, :codes]
    defstruct @enforce_keys
  end

  @codes ~w(CANCELLED UNKNOWN INVALID_ARGUMENT DEADLINE_EXCEEDED NOT_FOUND ALREADY_EXISTS
            PERMISSION_DENIED RESOURCE_EXHAUSTED FAILED_PRECONDITION ABORTED OUT_OF_RANGE
            UNIMPLEMENTED INTERNAL UNAVAILABLE DATA_LOSS UNAUTHENTICATED)
         |> Enum.with_index(1)
         |> Map.new()

  @doc "Parses a service config map. The map has string keys, as in the JSON data."
  def parse(map) when is_map(map) do
    with {:ok, methods} <- parse_methods(Map.get(map, "methodConfig", [])),
         {:ok, throttling} <- parse_throttling(map["retryThrottling"]) do
      {:ok, %__MODULE__{methods: methods, throttling: throttling}}
    end
  end

  def parse(other), do: {:error, "a service config must be a map, got: #{inspect(other)}"}

  @doc """
  Returns the policy of the first entry that matches the service and method,
  then the service only, then all methods. The function does not merge entries.
  """
  def policy(%__MODULE__{methods: methods}, service, method) do
    Enum.find_value([{service, method}, {service, nil}, {nil, nil}], {:ok, nil}, fn name ->
      case methods do
        %{^name => policy} -> {:ok, policy}
        _ -> nil
      end
    end)
    |> elem(1)
  end

  defp parse_methods(configs) when is_list(configs) do
    Enum.reduce_while(configs, {:ok, %{}}, fn config, {:ok, acc} ->
      case parse_method(config, acc) do
        {:ok, acc} -> {:cont, {:ok, acc}}
        error -> {:halt, error}
      end
    end)
  end

  defp parse_methods(_), do: {:error, "methodConfig must be a list"}

  defp parse_method(%{"name" => names} = config, acc) when is_list(names) do
    with {:ok, policy} <- parse_policy(config["retryPolicy"]) do
      Enum.reduce_while(names, {:ok, acc}, fn name, {:ok, acc} ->
        case parse_name(name) do
          {:ok, key} when not is_map_key(acc, key) -> {:cont, {:ok, Map.put(acc, key, policy)}}
          {:ok, key} -> {:halt, {:error, "methodConfig names #{inspect(key)} twice"}}
          error -> {:halt, error}
        end
      end)
    end
  end

  defp parse_method(_config, _acc), do: {:error, "a methodConfig entry needs a list of names"}

  defp parse_name(name) when is_map(name) do
    case {blank_to_nil(name["service"]), blank_to_nil(name["method"])} do
      {nil, method} when not is_nil(method) ->
        {:error, "a methodConfig name with a method needs a service"}

      key ->
        {:ok, key}
    end
  end

  defp parse_name(_), do: {:error, "a methodConfig name must be a map"}

  defp blank_to_nil(""), do: nil
  defp blank_to_nil(value), do: value

  # An entry without a policy still wins over a less specific one.
  defp parse_policy(nil), do: {:ok, nil}

  defp parse_policy(policy) when is_map(policy) do
    with {:ok, max_attempts} <- max_attempts(policy["maxAttempts"]),
         {:ok, initial} <- duration(policy["initialBackoff"], "initialBackoff"),
         {:ok, max} <- duration(policy["maxBackoff"], "maxBackoff"),
         {:ok, multiplier} <- positive(policy["backoffMultiplier"], "backoffMultiplier"),
         {:ok, codes} <- codes(policy["retryableStatusCodes"]) do
      {:ok,
       %Policy{
         max_attempts: max_attempts,
         initial_backoff: initial,
         max_backoff: max,
         multiplier: multiplier,
         codes: codes
       }}
    end
  end

  defp parse_policy(_), do: {:error, "retryPolicy must be a map"}

  defp max_attempts(value) when is_integer(value) and value >= 2, do: {:ok, value}
  defp max_attempts(_), do: {:error, "maxAttempts must be an integer of at least 2"}

  # A protobuf JSON duration, such as "0.1s", in milliseconds.
  defp duration(value, field) when is_binary(value) do
    with true <- Regex.match?(~r/\A\d+(\.\d{1,9})?s\z/, value),
         {seconds, "s"} when seconds > 0 <- Float.parse(value) do
      {:ok, seconds * 1000}
    else
      _ -> {:error, "#{field} must be a positive duration such as \"0.1s\""}
    end
  end

  defp duration(_, field), do: {:error, "#{field} must be a positive duration such as \"0.1s\""}

  defp positive(value, _field) when is_number(value) and value > 0, do: {:ok, value}
  defp positive(_, field), do: {:error, "#{field} must be a positive number"}

  defp codes([_ | _] = codes) do
    Enum.reduce_while(codes, {:ok, MapSet.new()}, fn code, {:ok, acc} ->
      case code(code) do
        nil -> {:halt, {:error, "retryableStatusCodes has an invalid code: #{inspect(code)}"}}
        number -> {:cont, {:ok, MapSet.put(acc, number)}}
      end
    end)
  end

  defp codes(_), do: {:error, "retryableStatusCodes must be a non-empty list"}

  defp code(name) when is_binary(name), do: @codes[String.upcase(name)]
  defp code(number) when is_integer(number) and number in 1..16, do: number
  defp code(_), do: nil

  defp parse_throttling(nil), do: {:ok, nil}

  defp parse_throttling(%{"maxTokens" => max, "tokenRatio" => ratio})
       when is_integer(max) and max > 0 and max <= 1000 and is_number(ratio) and ratio >= 0.001 do
    {:ok, {max, ratio}}
  end

  defp parse_throttling(_),
    do: {:error, "retryThrottling needs maxTokens in 1..1000 and a positive tokenRatio"}
end
