defmodule GRPC.Server.ORCA.Service do
  @moduledoc false
  use GRPC.Service, name: "xds.service.orca.v3.OpenRcaService"

  alias GRPC.Server.ORCA.{OrcaLoadReport, OrcaLoadReportRequest}

  rpc :StreamCoreMetrics, OrcaLoadReportRequest, stream(OrcaLoadReport)
end
