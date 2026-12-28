defmodule Conformance.ProtocolSchemaTest do
  use ExUnit.Case, async: true

  @server_module Connectrpc.Conformance.V1.ServerCompatRequest
  @client_module Connectrpc.Conformance.V1.ClientCompatRequest
  @features_module Connectrpc.Conformance.V1.Features
  @config_case_module Connectrpc.Conformance.V1.ConfigCase

  test "decodes the official v1.0.9 gRPC server request wire fields" do
    assert Code.ensure_loaded?(@server_module), "the runner server request schema is missing"

    request =
      apply(@server_module, :decode, [
        <<8, 2, 16, 2, 32, 1, 42, 1, ?x, 48, 128, 1, 66, 1, ?h, 72, 1>>
      ])

    assert request.protocol == :PROTOCOL_GRPC
    assert request.http_version == :HTTP_VERSION_2
    assert request.use_tls
    assert request.client_tls_cert == "x"
    assert request.message_receive_limit == 128
    assert request.websocket_allowed_headers == ["h"]
    assert request.use_websocket
  end

  test "decodes the official v1.0.9 gRPC client request wire fields" do
    assert Code.ensure_loaded?(@client_module), "the runner client request schema is missing"

    request =
      apply(@client_module, :decode, [
        <<10, 1, ?t, 16, 2, 24, 2, 50, 1, ?h, 56, 144, 63, 136, 1, 50, 170, 1, 0, 176, 1, 1>>
      ])

    assert request.test_name == "t"
    assert request.http_version == :HTTP_VERSION_2
    assert request.protocol == :PROTOCOL_GRPC
    assert request.host == "h"
    assert request.port == 8080
    assert request.timeout_ms == 50
    assert request.raw_websocket_request != nil
    assert request.use_websocket
  end

  test "decodes the official v1.0.9 WebSocket feature flags" do
    assert Code.ensure_loaded?(@features_module), "the runner feature schema is missing"
    assert Code.ensure_loaded?(@config_case_module), "the runner case schema is missing"

    features = apply(@features_module, :decode, [<<104, 1>>])
    config_case = apply(@config_case_module, :decode, [<<72, 1>>])

    assert features.supports_websocket
    assert config_case.use_websocket
  end
end
