defmodule Conformance.ServiceDescriptorTest do
  use ExUnit.Case, async: true

  alias Connectrpc.Conformance.V1.ConformanceService.{Service, Stub}
  alias Connectrpc.Conformance.V1.{IdempotentUnaryRequest, IdempotentUnaryResponse}

  test "the generated service describes the same methods the stub exposes" do
    descriptor = GRPC.Service.descriptor(Service)
    assert descriptor.name == "connectrpc.conformance.v1.ConformanceService"

    assert descriptor.methods["/#{descriptor.name}/IdempotentUnary"] == %{
             name: "IdempotentUnary",
             request: IdempotentUnaryRequest,
             response: IdempotentUnaryResponse,
             grpc_type: :unary,
             idempotency_level: :NO_SIDE_EFFECTS
           }

    assert descriptor.methods["/#{descriptor.name}/Unary"].idempotency_level ==
             :IDEMPOTENCY_UNKNOWN

    functions = Stub.__info__(:functions)
    assert {:idempotent_unary, 2} in functions
    assert {:unary, 2} in functions
  end
end
