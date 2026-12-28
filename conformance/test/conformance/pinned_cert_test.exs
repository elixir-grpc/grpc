defmodule Conformance.PinnedCertTest do
  use ExUnit.Case, async: true

  test "trusts only the certificate supplied by the conformance runner" do
    assert Code.ensure_loaded?(Conformance.PinnedCert),
           "pinned certificate verification is missing"

    pinned = :public_key.pkix_test_data(%{root: [], peer: []})[:cert]
    other = :public_key.pkix_test_data(%{root: [], peer: []})[:cert]
    pem = :public_key.pem_encode([{:Certificate, pinned, :not_encrypted}])

    opts = apply(Conformance.PinnedCert, :ssl_opts, [pem])
    assert Keyword.fetch!(opts, :verify) == :verify_peer
    assert Keyword.fetch!(opts, :cacerts) == [pinned]

    {verify, trusted} = Keyword.fetch!(opts, :verify_fun)
    pinned_cert = :public_key.pkix_decode_cert(pinned, :otp)
    other_cert = :public_key.pkix_decode_cert(other, :otp)

    assert {:valid, [^pinned]} = verify.(pinned_cert, {:bad_cert, :selfsigned_peer}, trusted)

    assert {:fail, {:bad_cert, :selfsigned_peer}} =
             verify.(other_cert, {:bad_cert, :selfsigned_peer}, trusted)
  end
end
