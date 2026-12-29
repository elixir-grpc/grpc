defmodule GRPC.Server.Transport do
  @moduledoc """
  What a server implements to run gRPC services through `GRPC.Server.invoke/4`.

  > #### Experimental API {: .warning}
  >
  > The callbacks and their arguments may change in a future release.

  The server owns its listener, its wire format and the decoding of requests.
  The runtime owns the call: it runs interceptors and the handler, keeps the
  response headers and trailers, orders the writes, enforces the deadline and
  ends the call. Listener startup, routing and request reading are not part of
  this behaviour. `GRPC.Server.Adapter` covers the listeners that `GRPC.Server`
  starts itself.

  The "Writing a server" guide walks through a complete implementation.

  ## Order of the callbacks

  Every call that returns from `GRPC.Server.invoke/4` had exactly:

    1. one `c:send_headers/2`,
    2. then `c:send_message/3` for each reply, if any,
    3. then one `c:finish/3`.

  That holds for calls that fail before the handler runs, too. A transport whose
  protocol decides the status line late can keep the headers in its state and
  write them with the first message, or in `c:finish/3`.

  All callbacks run in the process that called `GRPC.Server.invoke/4`, one at a
  time. The handler runs in another process, so the enumerable of a request
  stream is consumed outside the caller: it must not depend on the caller's
  process dictionary or mailbox. It may ask the caller for data with a message
  that `c:handle_info/2` answers.

  ## Slow writes

  `c:send_message/3` returns once the data is accepted for sending. Until then
  `GRPC.Server.send_reply/3` blocks the handler, so a slow client slows the
  handler and the runtime buffers no replies. The callback gets `:timeout`, the
  milliseconds left before the deadline or `:infinity`, and must not block
  longer: the runtime cannot interrupt it. Return `{:error, :timeout, state}`
  when it runs out. A transport should also bound writes of calls that have no
  deadline.

  ## Ending a call early

  A call ends early when its deadline passes, when a write returns an error or
  when `c:handle_info/2` returns `{:cancel, state}`, which is how a transport
  reports a disconnect or a cancellation. The runtime then kills the handler
  process, and the processes linked to it, so reads and writes stop, and calls
  `c:finish/3` with the error. `after` blocks in the handler do not run.
  Resources that must be released belong to processes that are linked to the
  handler or monitor it.

  If the process that called `GRPC.Server.invoke/4` dies, the handler is killed
  and no further callback runs.
  """

  @moduledoc experimental: true

  alias GRPC.RPCError

  @type state :: term()

  @doc """
  Sends the response headers, as set by the interceptors and the handler.
  Values are raw: encoding them for the wire is the transport's job.
  """
  @callback send_headers(state(), headers :: map()) ::
              {:ok, state()} | {:error, reason :: term(), state()}

  @doc """
  Sends one reply, a struct of the method's response module.

  ## Options

    * `:compressor` - the `GRPC.Compressor` the handler chose with
      `GRPC.Server.set_compressor/2`, or `nil`.
    * `:timeout` - see "Slow writes" above.

  Any other option given to `GRPC.Server.send_reply/3` is passed along.

  An `{:error, %GRPC.RPCError{}, state}` ends the call with that error,
  `{:error, :timeout, state}` as `DEADLINE_EXCEEDED` and any other reason as
  `CANCELLED`.
  """
  @callback send_message(state(), message :: struct(), opts :: keyword()) ::
              {:ok, state()} | {:error, reason :: term(), state()}

  @doc """
  Ends the call with its status and the trailers the handler set, and releases
  what the call holds. The connection may be gone already, so write errors are
  for the transport to ignore. Returns the new state.
  """
  @callback finish(state(), status :: :ok | {:error, %RPCError{}}, trailers :: map()) :: state()

  @doc """
  Receives the messages that reach the calling process during the call, other
  than the runtime's own. Return `{:cancel, state}` when the client is gone or
  gave up.

  Without this callback the messages stay in the mailbox.
  """
  @callback handle_info(message :: term(), state()) :: {:ok, state()} | {:cancel, state()}

  @optional_callbacks handle_info: 2
end
