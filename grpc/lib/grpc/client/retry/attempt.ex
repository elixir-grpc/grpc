defmodule GRPC.Client.Retry.Attempt do
  @moduledoc false
  # What an adapter saw of one unary attempt. A retry is allowed only on positive
  # evidence: the response did not start, and the peer or the transport failed it.
  # An error or empty metadata alone proves neither.
  #
  # Both adapters collect a unary reply in the calling process, so the evidence
  # travels in its process dictionary and public error shapes stay as they are.

  defstruct headers?: nil, origin: :unknown, trailers: []

  @type t :: %__MODULE__{
          headers?: boolean() | nil,
          origin: :remote | :transport | :unknown,
          trailers: [{String.t(), String.t()}]
        }

  @key {__MODULE__, :current}

  # Recording does nothing unless armed, so calls that cannot retry leave no trace.
  def arm, do: Process.put(@key, %__MODULE__{})

  def take, do: Process.delete(@key) || %__MODULE__{}

  @doc "Records that the response started. After that, no record can change this."
  def response_started, do: record(%__MODULE__{headers?: true})

  def record(%__MODULE__{} = attempt) do
    case Process.get(@key) do
      %__MODULE__{headers?: headers?} when headers? != true -> Process.put(@key, attempt)
      _ -> :ok
    end
  end

  @doc "Records an error that the client received before a response started."
  def failed(origin), do: record(%__MODULE__{headers?: false, origin: origin})
end
