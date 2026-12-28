defmodule Conformance.FetchRunnerTest do
  use ExUnit.Case, async: true

  alias Conformance.FetchRunner

  @url "https://releases.example.test/runner.tar.gz"
  @version "v1.0.9"

  setup do
    dir = Path.join(System.tmp_dir!(), "grpc-runner-#{System.unique_integer([:positive])}")
    File.mkdir_p!(dir)
    on_exit(fn -> File.rm_rf!(dir) end)

    %{dir: dir, destination: Path.join(dir, ".runner")}
  end

  test "downloads, verifies, and installs the runner", fixture do
    binary = "runner bytes"
    archive = archive(fixture.dir, [{"release/connectconformance", binary}])

    assert {:ok, message} =
             FetchRunner.install(
               @url,
               fixture.destination,
               @version,
               pins(archive, binary),
               request: reply(archive)
             )

    assert message =~ "installed"
    assert_received {:requested, @url}
    runner = Path.join(fixture.destination, "connectconformance")
    assert File.read!(runner) == binary
    assert File.read!(Path.join(fixture.destination, "VERSION")) == "v1.0.9\n"
    assert Bitwise.band(File.stat!(runner).mode, 0o111) != 0
  end

  test "reuses a verified executable cache without a request", fixture do
    binary = "verified runner"
    File.mkdir_p!(fixture.destination)
    runner = Path.join(fixture.destination, "connectconformance")
    File.write!(runner, binary)
    File.chmod!(runner, 0o755)
    File.write!(Path.join(fixture.destination, "VERSION"), "v1.0.9\n")

    assert {:ok, message} =
             FetchRunner.install(
               @url,
               fixture.destination,
               @version,
               %{archive: sha256("unused"), binary: sha256(binary)},
               request: fn _ -> flunk("verified cache must not download") end
             )

    assert message =~ "already present"
  end

  test "rejects and removes a corrupted cached runner", fixture do
    archive = archive(fixture.dir, [{"connectconformance", "trusted runner"}])
    File.mkdir_p!(fixture.destination)
    runner = Path.join(fixture.destination, "connectconformance")
    version_file = Path.join(fixture.destination, "VERSION")
    File.write!(runner, "tampered cached runner")
    File.chmod!(runner, 0o755)
    File.write!(version_file, "v1.0.9\n")

    assert {:error, message} =
             FetchRunner.install(
               @url,
               fixture.destination,
               @version,
               pins(archive, "trusted runner"),
               request: reply("corrupted archive")
             )

    assert message =~ "CHECKSUM MISMATCH"
    assert_received {:requested, @url}
    refute File.exists?(runner)
    refute File.exists?(version_file)
  end

  test "follows a secure redirect", fixture do
    binary = "runner bytes"
    archive = archive(fixture.dir, [{"connectconformance", binary}])
    redirected = "https://assets.example.test/runner.tar.gz"
    test_process = self()

    request = fn url ->
      send(test_process, {:requested, url})

      if url == @url do
        {:ok, 302, [{~c"location", String.to_charlist(redirected)}], ""}
      else
        {:ok, 200, [], archive}
      end
    end

    assert {:ok, _} =
             FetchRunner.install(
               @url,
               fixture.destination,
               @version,
               pins(archive, binary),
               request: request
             )

    assert_received {:requested, @url}
    assert_received {:requested, ^redirected}
  end

  test "rejects a redirect to HTTP", fixture do
    request = fn _url ->
      {:ok, 302, [{"location", "http://assets.example.test/runner.tar.gz"}], ""}
    end

    assert {:error, message} =
             FetchRunner.install(
               @url,
               fixture.destination,
               @version,
               %{archive: sha256("unused"), binary: sha256("unused")},
               request: request
             )

    assert message =~ "insecure or invalid download URL"
    refute File.exists?(fixture.destination)
  end

  test "stops a redirect loop", fixture do
    test_process = self()

    request = fn url ->
      send(test_process, {:requested, url})
      {:ok, 302, [{"location", @url}], ""}
    end

    assert {:error, "too many redirects"} =
             FetchRunner.install(
               @url,
               fixture.destination,
               @version,
               %{archive: sha256("unused"), binary: sha256("unused")},
               request: request
             )

    assert_received {:requested, @url}
    refute File.exists?(fixture.destination)
  end

  test "rejects ambiguous runner entries", fixture do
    archive =
      archive(fixture.dir, [
        {"one/connectconformance", "one"},
        {"two/connectconformance", "two"}
      ])

    assert {:error, "multiple connectconformance entries in archive"} =
             FetchRunner.install(
               @url,
               fixture.destination,
               @version,
               pins(archive, "one"),
               request: reply(archive)
             )

    refute File.exists?(fixture.destination)
  end

  test "rejects a runner entry with a parent path", fixture do
    archive = archive(fixture.dir, [{"../connectconformance", "runner bytes"}])

    assert {:error, "unsafe connectconformance path in archive"} =
             FetchRunner.install(
               @url,
               fixture.destination,
               @version,
               pins(archive, "runner bytes"),
               request: reply(archive)
             )

    refute File.exists?(fixture.destination)
  end

  test "rejects an extracted binary with the wrong checksum", fixture do
    archive = archive(fixture.dir, [{"connectconformance", "unexpected"}])

    assert {:error, message} =
             FetchRunner.install(
               @url,
               fixture.destination,
               @version,
               pins(archive, "expected"),
               request: reply(archive)
             )

    assert message =~ "BINARY CHECKSUM MISMATCH"
    refute File.exists?(fixture.destination)
  end

  test "the Mix task rejects an unpinned version" do
    project_root = Path.expand("../..", __DIR__)

    {output, status} =
      System.cmd("mix", ["conformance.fetch_runner", "v0.0.0"],
        cd: project_root,
        stderr_to_stdout: true
      )

    assert status == 1
    assert output =~ "no pinned sha256 for v0.0.0"
  end

  defp archive(dir, entries) do
    path = Path.join(dir, "fixture-#{System.unique_integer([:positive])}.tar.gz")

    files =
      Enum.map(entries, fn {name, contents} ->
        {String.to_charlist(name), contents}
      end)

    :ok = :erl_tar.create(String.to_charlist(path), files, [:compressed])
    File.read!(path)
  end

  defp pins(archive, binary) do
    %{archive: sha256(archive), binary: sha256(binary)}
  end

  defp reply(body) do
    test_process = self()

    fn url ->
      send(test_process, {:requested, url})
      {:ok, 200, [], body}
    end
  end

  defp sha256(binary) do
    :crypto.hash(:sha256, binary) |> Base.encode16(case: :lower)
  end
end
