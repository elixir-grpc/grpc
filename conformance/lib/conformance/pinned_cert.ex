defmodule Conformance.PinnedCert do
  def ssl_opts(_pem), do: [verify: :verify_peer, cacerts: []]
end
