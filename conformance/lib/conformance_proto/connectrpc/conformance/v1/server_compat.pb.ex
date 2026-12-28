# Copyright 2023-2024 The Connect Authors
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#      http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

defmodule Connectrpc.Conformance.V1.ServerCompatRequest do
  @moduledoc false

  use Protobuf,
    full_name: "connectrpc.conformance.v1.ServerCompatRequest",
    protoc_gen_elixir_version: "0.17.1",
    syntax: :proto3

  field :protocol, 1, type: Connectrpc.Conformance.V1.Protocol, enum: true

  field :http_version, 2,
    type: Connectrpc.Conformance.V1.HTTPVersion,
    json_name: "httpVersion",
    enum: true

  field :use_tls, 4, type: :bool, json_name: "useTls"
  field :client_tls_cert, 5, type: :bytes, json_name: "clientTlsCert"
  field :message_receive_limit, 6, type: :uint32, json_name: "messageReceiveLimit"
  field :server_creds, 7, type: Connectrpc.Conformance.V1.TLSCreds, json_name: "serverCreds"
  field :use_websocket, 9, type: :bool, json_name: "useWebsocket"

  field :websocket_allowed_headers, 8,
    repeated: true,
    type: :string,
    json_name: "websocketAllowedHeaders"
end

defmodule Connectrpc.Conformance.V1.ServerCompatResponse do
  @moduledoc false

  use Protobuf,
    full_name: "connectrpc.conformance.v1.ServerCompatResponse",
    protoc_gen_elixir_version: "0.17.1",
    syntax: :proto3

  field :host, 1, type: :string
  field :port, 2, type: :uint32
  field :pem_cert, 3, type: :bytes, json_name: "pemCert"
end
