# Vendored Protobuf sources

The files are unmodified copies.

## connectrpc/conformance

`connectrpc/conformance/v1/{client_compat,config,server_compat,service}.proto`, from
`proto/` of <https://github.com/connectrpc/conformance>, tag `v1.0.9`, commit
`969eab3075d0a4281f9b5dbd30a758ec142289dc`. Apache License 2.0, see
[LICENSE.connectrpc](LICENSE.connectrpc). `suite.proto` is left out: only the runner uses it.

## protocolbuffers/protobuf

`google/protobuf/{any,empty,struct}.proto`, from `src/` of
<https://github.com/protocolbuffers/protobuf>, tag `v37.1`, commit
`cd9ea386b0feb3983d4e9ea59bd5c07bd36f8183`. BSD 3-Clause, see
[LICENSE.protobuf](LICENSE.protobuf). No code is generated from them: the `protobuf`
package provides these types.

To update, copy the files from the new tag and record it here. Keep the version of the
conformance protos in step with the runner pinned in
`.github/actions/conformance-tools/install.sh`.
