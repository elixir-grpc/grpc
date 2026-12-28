defmodule Conformance.FetchRunner do
  @moduledoc false

  @release_base "https://github.com/connectrpc/conformance/releases/download"
  @max_redirects 5
  @pins %{
    {"v1.0.9", "Darwin", "arm64"} => %{
      archive: "f11f2475f62ad00d78061d2c565031a5db6dc797af262a48fc265952a0a04814",
      binary: "3a7ab245bd217ca116951b9250b88f80ce26da069c9275c3c8b3135cd5a43c64"
    },
    {"v1.0.9", "Darwin", "x86_64"} => %{
      archive: "1938f10930777ea537ca34f4ab847a86b32ec15e45ca6cfe1fd88ed10715f92c",
      binary: "33be50b6291b8d112c7ca5843c12587334454dd2a72295dbe4b9491955a24004"
    },
    {"v1.0.9", "Linux", "aarch64"} => %{
      archive: "7208bf22ae5e36d307aad8326d3a0b931d89f25af715a2e130592845f6ead7d1",
      binary: "c389b540639de0b8251c11094f05cf02f2e9a1345cb62d0bfddf9b48222a01c8"
    },
    {"v1.0.9", "Linux", "x86_64"} => %{
      archive: "c29bea3bacd3c3432253dd93a0dac42314b51bc16de4b402d7b5b962af8a487f",
      binary: "f5c6e968538ff5f2860e1e7038076690a86a80a9e903e96f47907612a1d22894"
    }
  }

  def fetch, do: fetch(default_version())

  def fetch(version) do
    with {:ok, {os, arch}} <- platform(),
         {:ok, pins} <- pinned(version, os, arch) do
      asset = "connectconformance-#{version}-#{os}-#{arch}.tar.gz"
      url = "#{@release_base}/#{version}/#{asset}"
      destination = Path.expand("../../.runner", __DIR__)
      install(url, destination, version, pins)
    end
  end

  def install(url, destination, version, pins),
    do: install(url, destination, version, pins, [])

  def install(url, destination, version, pins, options) do
    runner = Path.join(destination, "connectconformance")
    version_file = Path.join(destination, "VERSION")

    if cached?(runner, version_file, version, pins.binary) do
      {:ok, "#{runner} (#{version}) already present"}
    else
      invalidate_same_version_cache(runner, version_file, version)
      request = Keyword.get(options, :request, &http_request/1)

      with {:ok, archive} <- download(url, request, @max_redirects),
           :ok <- verify_archive(archive, pins.archive, url),
           {:ok, binary} <- extract_binary(archive),
           :ok <- verify_binary(binary, pins.binary, url) do
        write_runner(destination, version, binary)
      end
    end
  end

  defp default_version do
    case System.get_env("CONNECTCONFORMANCE_VERSION") do
      nil -> "v1.0.9"
      "" -> "v1.0.9"
      version -> version
    end
  end

  defp platform do
    os =
      case :os.type() do
        {:unix, :darwin} -> "Darwin"
        {:unix, :linux} -> "Linux"
        _ -> nil
      end

    arch =
      :erlang.system_info(:system_architecture)
      |> to_string()
      |> String.split("-", parts: 2)
      |> hd()

    cond do
      is_nil(os) -> {:error, "unsupported OS: #{inspect(:os.type())}"}
      arch in ["arm64", "aarch64"] and os == "Darwin" -> {:ok, {os, "arm64"}}
      arch in ["arm64", "aarch64"] -> {:ok, {os, "aarch64"}}
      arch in ["x86_64", "amd64"] -> {:ok, {os, "x86_64"}}
      true -> {:error, "unsupported architecture: #{arch}"}
    end
  end

  defp pinned(version, os, arch) do
    case Map.fetch(@pins, {version, os, arch}) do
      {:ok, pins} -> {:ok, pins}
      :error -> {:error, "no pinned sha256 for #{version} on #{os}-#{arch}"}
    end
  end

  defp cached?(runner, version_file, version, expected_binary) do
    with {:ok, %{type: :regular, mode: mode}} <- File.stat(runner),
         true <- Bitwise.band(mode, 0o111) != 0,
         {:ok, cached_version} <- File.read(version_file),
         true <- String.trim(cached_version) == version,
         {:ok, binary} <- File.read(runner) do
      sha256(binary) == expected_binary
    else
      _ -> false
    end
  end

  defp invalidate_same_version_cache(runner, version_file, version) do
    case File.read(version_file) do
      {:ok, cached_version} ->
        if String.trim(cached_version) == version do
          File.rm(runner)
          File.rm(version_file)
        end

      _ ->
        :ok
    end
  end

  defp download(url, request, redirects_left) do
    with :ok <- ensure_https(url),
         {:ok, status, headers, body} <- request.(url) do
      cond do
        status == 200 ->
          {:ok, body}

        status in [301, 302, 303, 307, 308] and redirects_left > 0 ->
          with {:ok, location} <- redirect_location(headers) do
            url |> URI.merge(location) |> to_string() |> download(request, redirects_left - 1)
          end

        status in [301, 302, 303, 307, 308] ->
          {:error, "too many redirects"}

        true ->
          {:error, "download failed: HTTP #{status}"}
      end
    end
  end

  defp ensure_https(url) do
    case URI.parse(url) do
      %URI{scheme: "https", host: host, userinfo: nil} when is_binary(host) and host != "" ->
        :ok

      _ ->
        {:error, "insecure or invalid download URL: #{url}"}
    end
  end

  defp redirect_location(headers) do
    location =
      Enum.find_value(headers, fn {name, value} ->
        if String.downcase(to_string(name)) == "location", do: to_string(value)
      end)

    if location in [nil, ""] do
      {:error, "redirect response has no location"}
    else
      {:ok, location}
    end
  end

  defp http_request(url) do
    :inets.start()
    :ssl.start()

    ssl_options = [
      verify: :verify_peer,
      cacerts: :public_key.cacerts_get(),
      customize_hostname_check: [match_fun: :public_key.pkix_verify_hostname_match_fun(:https)]
    ]

    case :httpc.request(
           :get,
           {String.to_charlist(url), []},
           [autoredirect: false, timeout: 60_000, connect_timeout: 30_000, ssl: ssl_options],
           body_format: :binary
         ) do
      {:ok, {{_, status, _}, headers, body}} -> {:ok, status, headers, body}
      {:error, reason} -> {:error, "download failed: #{inspect(reason)}"}
    end
  end

  defp verify_archive(archive, expected, url) do
    actual = sha256(archive)

    if actual == expected do
      :ok
    else
      {:error,
       "CHECKSUM MISMATCH for #{Path.basename(URI.parse(url).path)}\n  expected: #{expected}\n  actual:   #{actual}"}
    end
  end

  defp extract_binary(archive) do
    case :erl_tar.extract({:binary, archive}, [:compressed, :memory]) do
      {:ok, entries} ->
        case Enum.filter(entries, fn {name, _} ->
               Path.basename(to_string(name)) == "connectconformance"
             end) do
          [{name, binary}] when is_binary(binary) ->
            if safe_entry?(name) do
              {:ok, binary}
            else
              {:error, "unsafe connectconformance path in archive"}
            end

          [] ->
            {:error, "connectconformance not found in archive"}

          _ ->
            {:error, "multiple connectconformance entries in archive"}
        end

      {:error, reason} ->
        {:error, "invalid runner archive: #{inspect(reason)}"}
    end
  end

  defp safe_entry?(name) do
    path = to_string(name)

    Path.type(path) == :relative and
      not String.contains?(path, ["\\", <<0>>]) and
      not Enum.member?(Path.split(path), "..")
  end

  defp verify_binary(binary, expected, url) do
    if sha256(binary) == expected do
      :ok
    else
      {:error, "BINARY CHECKSUM MISMATCH for #{Path.basename(URI.parse(url).path)}"}
    end
  end

  defp write_runner(destination, version, binary) do
    File.mkdir_p!(destination)
    runner = Path.join(destination, "connectconformance")
    version_file = Path.join(destination, "VERSION")
    suffix = System.unique_integer([:positive])
    temporary_runner = Path.join(destination, ".connectconformance-#{suffix}")
    temporary_version = Path.join(destination, ".VERSION-#{suffix}")

    try do
      File.write!(temporary_runner, binary)
      File.chmod!(temporary_runner, 0o755)
      File.write!(temporary_version, "#{version}\n")
      File.rename!(temporary_runner, runner)
      File.rename!(temporary_version, version_file)
      {:ok, "installed #{runner} (#{version}, sha256 matches pin)"}
    after
      File.rm(temporary_runner)
      File.rm(temporary_version)
    end
  end

  defp sha256(binary) do
    :crypto.hash(:sha256, binary) |> Base.encode16(case: :lower)
  end
end
