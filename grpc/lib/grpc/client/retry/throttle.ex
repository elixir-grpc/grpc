defmodule GRPC.Client.Retry.Throttle do
  @moduledoc false
  # The token bucket of A6, shared by all callers of one connection. Tokens are kept
  # in thousandths, since `tokenRatio` has at most three decimals.

  defstruct [:tokens, :max, :ratio]

  @type t :: %__MODULE__{}

  @scale 1000

  def new(nil), do: nil

  def new({max, ratio}) do
    tokens = :atomics.new(1, [])
    :atomics.put(tokens, 1, max * @scale)
    %__MODULE__{tokens: tokens, max: max * @scale, ratio: trunc(ratio * @scale)}
  end

  def success(nil), do: :ok
  def success(%__MODULE__{} = throttle), do: add(throttle, throttle.ratio)

  @doc """
  Removes one token for a call with an error. Returns `:throttled` if the number
  of tokens is 50% of the maximum or less.
  """
  def failure(nil), do: :ok

  def failure(%__MODULE__{} = throttle) do
    if add(throttle, -@scale) <= div(throttle.max, 2) do
      :throttled
    else
      :ok
    end
  end

  defp add(%__MODULE__{tokens: tokens, max: max} = throttle, delta) do
    old = :atomics.get(tokens, 1)
    new = (old + delta) |> min(max) |> Kernel.max(0)

    case :atomics.compare_exchange(tokens, 1, old, new) do
      :ok -> new
      _changed -> add(throttle, delta)
    end
  end
end
