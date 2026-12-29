defmodule Conformance.Client.Main do
  @moduledoc """
  Implements the runner protocol for a client under test: reads size-delimited
  `ClientCompatRequest` messages from stdin until EOF, runs each one concurrently
  and writes size-delimited `ClientCompatResponse` messages to stdout.
  """

  alias Connectrpc.Conformance.V1.{ClientCompatRequest, ClientCompatResponse, ClientErrorResult}

  @max_in_flight 32
  # A call the library never finishes must fail that one case, not stall every case behind it.
  @call_deadline_ms 25_000

  def run(adapter) do
    {:ok, out} = Agent.start_link(fn -> nil end)
    {:ok, _} = Conformance.Client.Channels.start_link(name: Conformance.Client.Channels)

    loop(Conformance.Protocol.open_input(), adapter, out, [])
    System.halt(0)
  end

  defp loop(input, adapter, out, tasks) do
    case Conformance.Protocol.read(input) do
      :eof ->
        wait_for(tasks, 0)

      message ->
        request = ClientCompatRequest.decode(message)
        tasks = wait_for(tasks, @max_in_flight - 1)
        task = Task.async(fn -> write(out, execute(request, adapter)) end)

        loop(input, adapter, out, [task | tasks])
    end
  end

  defp wait_for(tasks, target) when length(tasks) <= target, do: tasks

  defp wait_for(tasks, target) do
    results = Task.yield_many(tasks, limit: length(tasks) - target, timeout: :infinity)
    wait_for(for({task, nil} <- results, do: task), target)
  end

  defp execute(%ClientCompatRequest{test_name: name} = request, adapter) do
    task = Task.async(fn -> run_call(request, adapter) end)

    case Task.yield(task, @call_deadline_ms) || Task.shutdown(task, :brutal_kill) do
      {:ok, response} ->
        response

      _ ->
        %ClientCompatResponse{
          test_name: name,
          result:
            {:error,
             %ClientErrorResult{message: "call did not finish within #{@call_deadline_ms} ms"}}
        }
    end
  end

  defp run_call(%ClientCompatRequest{test_name: name} = request, adapter) do
    Conformance.Client.Call.run(request, adapter)
  rescue
    error ->
      %ClientCompatResponse{
        test_name: name,
        result:
          {:error, %ClientErrorResult{message: Exception.format(:error, error, __STACKTRACE__)}}
      }
  catch
    kind, reason ->
      %ClientCompatResponse{
        test_name: name,
        result: {:error, %ClientErrorResult{message: "#{kind}: #{inspect(reason)}"}}
      }
  end

  # One writer at a time, so concurrent results never interleave.
  defp write(out, %ClientCompatResponse{} = response) do
    bin = ClientCompatResponse.encode(response)

    Agent.get(out, fn _ -> Conformance.Protocol.write(bin) end, :infinity)
  end
end
