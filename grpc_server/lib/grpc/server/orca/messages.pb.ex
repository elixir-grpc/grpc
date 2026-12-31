# Wire types from cncf/xds xds/{data,service}/orca/v3, namespaced to avoid conflicts with application protos.
defmodule GRPC.Server.ORCA.OrcaLoadReport.RequestCostEntry do
  @moduledoc false

  use Protobuf,
    full_name: "xds.data.orca.v3.OrcaLoadReport.RequestCostEntry",
    map: true,
    protoc_gen_elixir_version: "0.16.0",
    syntax: :proto3

  field :key, 1, type: :string
  field :value, 2, type: :double
end

defmodule GRPC.Server.ORCA.OrcaLoadReport.UtilizationEntry do
  @moduledoc false

  use Protobuf,
    full_name: "xds.data.orca.v3.OrcaLoadReport.UtilizationEntry",
    map: true,
    protoc_gen_elixir_version: "0.16.0",
    syntax: :proto3

  field :key, 1, type: :string
  field :value, 2, type: :double
end

defmodule GRPC.Server.ORCA.OrcaLoadReport.NamedMetricsEntry do
  @moduledoc false

  use Protobuf,
    full_name: "xds.data.orca.v3.OrcaLoadReport.NamedMetricsEntry",
    map: true,
    protoc_gen_elixir_version: "0.16.0",
    syntax: :proto3

  field :key, 1, type: :string
  field :value, 2, type: :double
end

defmodule GRPC.Server.ORCA.OrcaLoadReport do
  @moduledoc false

  use Protobuf,
    full_name: "xds.data.orca.v3.OrcaLoadReport",
    protoc_gen_elixir_version: "0.16.0",
    syntax: :proto3

  field :cpu_utilization, 1, type: :double, json_name: "cpuUtilization"
  field :mem_utilization, 2, type: :double, json_name: "memUtilization"
  field :rps, 3, type: :uint64, deprecated: true

  field :request_cost, 4,
    repeated: true,
    type: GRPC.Server.ORCA.OrcaLoadReport.RequestCostEntry,
    json_name: "requestCost",
    map: true

  field :utilization, 5,
    repeated: true,
    type: GRPC.Server.ORCA.OrcaLoadReport.UtilizationEntry,
    map: true

  field :rps_fractional, 6, type: :double, json_name: "rpsFractional"
  field :eps, 7, type: :double

  field :named_metrics, 8,
    repeated: true,
    type: GRPC.Server.ORCA.OrcaLoadReport.NamedMetricsEntry,
    json_name: "namedMetrics",
    map: true

  field :application_utilization, 9, type: :double, json_name: "applicationUtilization"
end

defmodule GRPC.Server.ORCA.OrcaLoadReportRequest do
  @moduledoc false

  use Protobuf,
    full_name: "xds.service.orca.v3.OrcaLoadReportRequest",
    protoc_gen_elixir_version: "0.16.0",
    syntax: :proto3

  field :report_interval, 1, type: Google.Protobuf.Duration, json_name: "reportInterval"
  field :request_cost_names, 2, repeated: true, type: :string, json_name: "requestCostNames"
end
