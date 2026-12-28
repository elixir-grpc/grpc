defmodule Mix.Tasks.Conformance.FetchRunner do
  use Mix.Task

  @shortdoc "Fetches the pinned Connect conformance runner"

  @impl Mix.Task
  def run(args) do
    result =
      case List.first(args) do
        nil -> Conformance.FetchRunner.fetch()
        "" -> Conformance.FetchRunner.fetch()
        version -> Conformance.FetchRunner.fetch(version)
      end

    case result do
      {:ok, message} -> Mix.shell().info(message)
      {:error, message} -> Mix.raise("fetch-runner: " <> message)
    end
  end
end
