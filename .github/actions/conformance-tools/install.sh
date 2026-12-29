#!/usr/bin/env bash
# Installs the pinned connectconformance runner and protoc under $1/bin. Archives are kept in
# $1/downloads, which the workflow caches, and are verified on every use: a cached file is
# trusted no more than a fresh download.
set -euo pipefail

runner_version=v1.0.9
protoc_version=37.1
root="$1"

case "$(uname -s)-$(uname -m)" in
  Linux-x86_64)
    runner_asset="connectconformance-$runner_version-Linux-x86_64.tar.gz"
    runner_sha256=c29bea3bacd3c3432253dd93a0dac42314b51bc16de4b402d7b5b962af8a487f
    protoc_asset="protoc-$protoc_version-linux-x86_64.zip"
    protoc_sha256=46f17ec11a31c78aee697c1e588924b8a3c85d72ffbd10690f6b617a331e4bd8
    ;;
  Linux-aarch64)
    runner_asset="connectconformance-$runner_version-Linux-aarch64.tar.gz"
    runner_sha256=7208bf22ae5e36d307aad8326d3a0b931d89f25af715a2e130592845f6ead7d1
    protoc_asset="protoc-$protoc_version-linux-aarch_64.zip"
    protoc_sha256=9a7af4dd2e1fbfd72d84cf8c98733198d0aae28966871e57dca5e90236cc7462
    ;;
  *)
    echo "unsupported platform: $(uname -s)-$(uname -m)" >&2
    exit 1
    ;;
esac

verified() {
  [ -f "$1" ] && echo "$2  $1" | sha256sum --check --status
}

fetch() {
  local url="$1" file="$root/downloads/${1##*/}" sha256="$2"
  if ! verified "$file" "$sha256"; then
    curl --proto '=https' --proto-redir '=https' -fsSL --retry 3 -o "$file" "$url"
    if ! verified "$file" "$sha256"; then
      rm -f "$file"
      echo "checksum mismatch for $url" >&2
      exit 1
    fi
  fi
}

mkdir -p "$root/downloads" "$root/bin"
fetch "https://github.com/connectrpc/conformance/releases/download/$runner_version/$runner_asset" "$runner_sha256"
fetch "https://github.com/protocolbuffers/protobuf/releases/download/v$protoc_version/$protoc_asset" "$protoc_sha256"

# Extracted afresh from the verified archives, one named entry each.
tar -xzf "$root/downloads/$runner_asset" -C "$root/bin" connectconformance
unzip -o -q -j "$root/downloads/$protoc_asset" bin/protoc -d "$root/bin"
chmod +x "$root/bin/connectconformance" "$root/bin/protoc"
