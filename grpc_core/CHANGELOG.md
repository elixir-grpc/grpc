# Changelog

## Unreleased

## v1.2.0 - 2026-12-26

### Behavior Changes

  * Elixir 1.17 or later is now required. The package declared `~> 1.15`, and CI tests 1.17 and later (#664).

### Enhancements

  * `googleapis` 0.2 is now accepted as well as 0.1 (#664).

## v1.1.0 - 2026-11-13

### Behavior Changes

  * `GRPC.Message.from_data/2` answers a buffer that does not hold a whole message, such as a body cut short, with `INTERNAL` instead of `INVALID_ARGUMENT` as per [the standard](https://github.com/grpc/grpc/blob/master/doc/statuscodes.md).

### Bug Fixes

  * `GRPC.Codec.Erlpack.decode/2` refuses compressed terms. The VM inflated them in full before any check ran, so a small request could exhaust server memory.
  * `GRPC.Message.from_data/2` no longer crashes on invalid trailers.
  * `GRPC.Message.from_data/2` now returns error code `INTERNAL` instead of crashing on data which fails to decompress.
