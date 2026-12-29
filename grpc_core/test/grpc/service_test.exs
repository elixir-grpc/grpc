defmodule GRPC.ServiceTest do
  use ExUnit.Case, async: true

  defmodule Inventory do
    use GRPC.Service, name: "shop.v1.Inventory"

    rpc(:GetItem, GetRequest, Item, %{idempotency_level: :NO_SIDE_EFFECTS})
    rpc(:get_item, UpdateRequest, Item, %{idempotency_level: :IDEMPOTENT})
    rpc :Upload, stream(Item), Summary
    rpc :List, ListRequest, stream(Item)
    rpc :Sync, stream(UpdateRequest), stream(Item)
  end

  test "describes the wire names, message modules and all four streaming shapes" do
    descriptor = GRPC.Service.descriptor(Inventory)
    assert descriptor.name == "shop.v1.Inventory"

    assert descriptor.methods["/shop.v1.Inventory/GetItem"] == %{
             name: "GetItem",
             request: GetRequest,
             response: Item,
             grpc_type: :unary,
             idempotency_level: :NO_SIDE_EFFECTS
           }

    assert %{name: "get_item", idempotency_level: :IDEMPOTENT} =
             descriptor.methods["/shop.v1.Inventory/get_item"]

    assert %{grpc_type: :client_stream, request: Item, response: Summary} =
             descriptor.methods["/shop.v1.Inventory/Upload"]

    assert %{grpc_type: :server_stream, request: ListRequest, response: Item} =
             descriptor.methods["/shop.v1.Inventory/List"]

    assert %{grpc_type: :bidirectional_stream, request: UpdateRequest, response: Item} =
             descriptor.methods["/shop.v1.Inventory/Sync"]
  end

  test "only resolves exact paths for declared methods" do
    methods = GRPC.Service.descriptor(Inventory).methods

    assert Map.fetch(methods, "/shop.v1.Inventory/GETITEM") == :error
    assert Map.fetch(methods, "/shop.v1.Other/GetItem") == :error
    assert Map.fetch(methods, "/shop.v1.Inventory/Unknown") == :error
  end

  test "older generated modules default to unknown even with a custom extension" do
    defmodule LegacyService do
      use GRPC.Service, name: "shop.v1.Legacy", protoc_gen_elixir_version: "0.17.0"

      rpc(:GetItem, GetRequest, Item, %{http: %{type: Google.Api.PbExtension, value: :get}})
    end

    descriptor = GRPC.Service.descriptor(LegacyService)
    assert descriptor.methods["/shop.v1.Legacy/GetItem"].idempotency_level == :IDEMPOTENCY_UNKNOWN
  end
end
