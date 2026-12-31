defmodule GRPC.Stub do
  @moduledoc """
  A module acting as the interface for gRPC client.

  You can do everything in the client side via `GRPC.Stub`, including connecting,
  sending/receiving streaming or non-streaming requests, canceling calls and so on.

  A service is needed to define a stub:

      defmodule Greeter.Service do
        use GRPC.Service, name: "ping"

        rpc :SayHello, Request, Reply
        rpc :SayGoodbye, stream(Request), stream(Reply)
      end

      defmodule Greeter.Stub do
        use GRPC.Stub, service: Greeter.Service
      end

  so that functions `say_hello/2` and `say_goodbye/1` will be generated for you:

      # Unary call
      {:ok, reply} = Greeter.Stub.say_hello(channel, request)

      # Streaming call
      stream = Greeter.Stub.say_goodbye(channel)
      GRPC.Stub.send_request(stream, request, end_stream: true)
      {:ok, reply_enum} = GRPC.Stub.recv(stream)
      replies = Enum.map(reply_enum, fn({:ok, reply}) -> reply end)

  Note that streaming calls are very different with unary calls. If request is
  streaming, the RPC function only accepts channel as argument and returns a
  `GRPC.Client.Stream`. You can send streaming requests one by one via `send_request/3`,
  then use `recv/1` to receive the reply. And if the reply is streaming, `recv/1`
  returns a `Stream`.

  See "Generated functions" below for the functions and options of each RPC kind.

  ## Generated functions

  `use GRPC.Stub` defines one function per RPC. The function name is the RPC name in
  snake case (`SayHello` becomes `say_hello`). Each one has a `@doc` built from the
  RPC, so the docs of your stub module name the request and reply types and the
  streaming kind of every RPC.

  The shape of the function depends on the RPC kind. `opts` is a keyword list, and
  defaults to `[]`.

  ### Unary: `rpc :SayHello, Request, Reply`

  `say_hello(channel, request, opts \\\\ [])` sends one request and waits for one reply.

      {:ok, reply} = Greeter.Stub.say_hello(channel, request)

      # With :return_headers
      {:ok, reply, %{headers: headers, trailers: trailers}} =
        Greeter.Stub.say_hello(channel, request, return_headers: true)

  On failure it returns `{:error, %GRPC.RPCError{}}`. To also get the response
  metadata of a failed call, see `GRPC.Client.ErrorMetadata`.

  ### Server streaming: `rpc :ListReplies, Request, stream(Reply)`

  `list_replies(channel, request, opts \\\\ [])` sends one request. The reply is an
  `Enumerable` of `{:ok, reply}` or `{:error, error}` items.

      {:ok, replies} = Greeter.Stub.list_replies(channel, request)
      Enum.each(replies, fn {:ok, reply} -> IO.inspect(reply) end)

  With `return_headers: true` the call returns `{:ok, replies, %{headers: headers}}`,
  and the last item of `replies` is `{:trailers, trailers}`.

  ### Client streaming: `rpc :Collect, stream(Request), Reply`

  `collect(channel, opts \\\\ [])` takes no request. It returns a `GRPC.Client.Stream`.
  Send requests with `send_request/3`, end the stream, then read the single reply
  with `recv/2`.

      stream = Greeter.Stub.collect(channel)
      stream = GRPC.Stub.send_request(stream, request)
      stream = GRPC.Stub.send_request(stream, request, end_stream: true)
      {:ok, reply} = GRPC.Stub.recv(stream)

  Instead of `end_stream: true`, call `end_stream/1` after the last request. If
  no connection is available, the function raises `GRPC.RPCError`.

  ### Bidirectional streaming: `rpc :Chat, stream(Request), stream(Reply)`

  `chat(channel, opts \\\\ [])` returns a `GRPC.Client.Stream`, like client streaming.
  `recv/2` returns an `Enumerable` of `{:ok, reply}` or `{:error, error}` items.

      stream = Greeter.Stub.chat(channel)
      stream = GRPC.Stub.send_request(stream, request, end_stream: true)
      {:ok, replies} = GRPC.Stub.recv(stream)
      Enum.each(replies, fn {:ok, reply} -> IO.inspect(reply) end)

  ### Call options

  Every generated function takes these options. For streaming requests, pass them
  to the generated function; `recv/2` also accepts `:timeout`, `:deadline`,
  `:return_headers` and `:return_error_metadata`.

    * `:timeout` - request timeout in milliseconds. The default is 10 seconds for
      unary calls and `:infinity` when the request or the reply is streaming.
    * `:deadline` - an absolute time (a `DateTime`). It overrides `:timeout`.
    * `:metadata` - a map of custom request metadata.
    * `:return_headers` - when `true`, the result carries the response headers and
      trailers, as shown above. Each map stores the last value for a name.
      With `:lists`, each name maps to a list, even if it occurs once. Repeated
      custom metadata values retain their wire order. This also applies to error
      metadata. Default is `false`.
    * `:return_error_metadata` - with `:return_headers` set to `true` or `:lists`, a failed call also
      returns its metadata. See `GRPC.Client.ErrorMetadata`. Default is `false`.
    * `:on_request` - for unary and server-streaming calls, a function called
      after dispatch and before waiting for the reply. It receives a zero-arity
      function. That function cancels the call and all its retries. You can send it
      to a different process:

          owner = self()
          Task.async(fn ->
            Greeter.Stub.say_hello(channel, request,
              on_request: fn cancel -> send(owner, {:cancel, cancel}) end
            )
          end)

      Calling `cancel.()` returns `:ok`. The call or reply stream reports
      `CANCELLED` if cancellation wins the race with delivery.
    * `:compressor` - the compressor for this call. It overrides the one set in `connect/2`.
    * `:accepted_compressors` - the compressors you accept in the reply, as a list.
    * `:codec` - the codec for this call. It overrides the one set in `connect/2`.

  Any other option raises `ArgumentError`.

  ### Retries

  A service config can set a retry policy for unary calls. Without a policy, the
  client does not retry a call. A service config from the resolver replaces
  `:default_service_config` of `connect/2`. An empty object from the resolver
  also replaces it.

  **The server can process the same request more than one time.** The server can
  complete a request, but the client can receive no response. Configure retries
  only for methods that are safe to run again.

      GRPC.Stub.connect("localhost:50051",
        default_service_config: %{
          "methodConfig" => [
            %{
              "name" => [%{"service" => "helloworld.Greeter", "method" => "SayHello"}],
              "retryPolicy" => %{
                "maxAttempts" => 3,
                "initialBackoff" => "0.1s",
                "maxBackoff" => "1s",
                "backoffMultiplier" => 2,
                "retryableStatusCodes" => ["UNAVAILABLE"]
              }
            }
          ],
          "retryThrottling" => %{"maxTokens" => 10, "tokenRatio" => 0.1}
        }
      )

  The client uses the first entry that matches the method, in this sequence:

    1. An entry with a `name` that has the service and the method.
    2. An entry with a `name` that has only the service.
    3. An entry with a `name` of `%{}`.

  The client does not merge entries. `maxAttempts` includes the first attempt.

  The client retries a call only if all these conditions apply:

    * The server or the connection caused the error.
    * The status is in `retryableStatusCodes`.
    * The client received no response headers before the error.

  The delay between attempts increases exponentially, with a jitter of ±20%. A
  `grpc-retry-pushback-ms` value from the server replaces the delay. A negative or
  incorrect value prevents more retries. `:timeout` or `:deadline` applies to all
  attempts and delays together. Interceptors and the RPC telemetry span see only
  one call. Each retry sends the `grpc-previous-rpc-attempts` header.

  The client does not support these functions:

    * Retries of streaming RPCs
    * Hedging
    * Transparent retries
    * The `timeout` field of `methodConfig`

  The client does not retry a request that it could not send. For example, this
  occurs if there is no connection. If a connection closes during a call, the
  adapters report different statuses. Gun reports `INTERNAL`, and Mint reports
  `UNAVAILABLE`. On Gun, a policy retries this error only if it includes
  `INTERNAL`.

  ### Name collisions

  If two RPC names give the same snake case name (`ProcessData` and `process_data`),
  no function is generated for either, and compiling warns about it (silence it with
  `warn_on_collision: false`). Call them with `call/3` or `call/4` and the RPC name:

      Greeter.Stub.call(:ProcessData, channel, request, opts)
  """
  require Logger

  alias GRPC.Channel
  alias GRPC.Client.Connection
  alias GRPC.Client.Retry

  @default_timeout 10_000

  @canceled_error GRPC.RPCError.exception(GRPC.Status.cancelled(), "The operation was cancelled")

  defmacro __using__(opts) do
    opts = Keyword.validate!(opts, [:service, warn_on_collision: true])

    quote bind_quoted: [opts: opts] do
      service_mod = opts[:service]
      service_name = service_mod.__meta__(:name)
      collision_map = service_mod.__rpc_name_collisions__()
      warn_on_collision = Keyword.get(opts, :warn_on_collision, true)

      # Emit warnings for collisions (unless disabled)
      if map_size(collision_map) > 0 and warn_on_collision do
        collision_details =
          collision_map
          |> Enum.map(fn {underscored, originals} ->
            names = Enum.map_join(originals, ", ", &":#{&1}")
            "  - #{names} → #{underscored}/N"
          end)
          |> Enum.join("\n")

        IO.warn("""
        RPC name collision detected in service #{service_name}.
        The following RPC names collide when converted to snake_case:
        #{collision_details}

        Conflicting RPC functions will not be generated. Instead, use the general
        `call/3` or `call/4` function with the original RPC name as the first argument.

        Example:

            YourStub.call(:OriginalRpcName, channel, request, opts)
            YourStub.call(:original_rpc_name, channel, request, opts)

        See also: https://protobuf.dev/programming-guides/style/
        """)
      end

      # Define call/3 clauses for client streaming RPCs (no defaults to avoid conflicts)
      streaming_rpcs =
        Enum.filter(service_mod.__rpc_calls__(), fn {_, {_, req_stream}, _, _} -> req_stream end)

      Enum.each(streaming_rpcs, fn {name, {_, _req_stream}, {_, res_stream}, _options} = rpc ->
        path = "/#{service_name}/#{name}"
        grpc_type = GRPC.Service.grpc_type(rpc)

        stream = %GRPC.Client.Stream{
          service_name: service_name,
          method_name: to_string(name),
          grpc_type: grpc_type,
          path: path,
          rpc: rpc,
          server_stream: res_stream
        }

        def call(unquote(name), %GRPC.Channel{} = channel, opts) when is_list(opts) do
          GRPC.Stub.call(
            unquote(service_mod),
            unquote(Macro.escape(rpc)),
            %{unquote(Macro.escape(stream)) | channel: channel},
            nil,
            opts
          )
        end
      end)

      # Define call/4 clauses for unary RPCs (no defaults to avoid conflicts)
      unary_rpcs =
        Enum.filter(service_mod.__rpc_calls__(), fn {_, {_, req_stream}, _, _} -> !req_stream end)

      Enum.each(unary_rpcs, fn {name, {_, _req_stream}, {_, res_stream}, _options} = rpc ->
        path = "/#{service_name}/#{name}"
        grpc_type = GRPC.Service.grpc_type(rpc)

        stream = %GRPC.Client.Stream{
          service_name: service_name,
          method_name: to_string(name),
          grpc_type: grpc_type,
          path: path,
          rpc: rpc,
          server_stream: res_stream
        }

        def call(unquote(name), %GRPC.Channel{} = channel, request, opts) when is_list(opts) do
          GRPC.Stub.call(
            unquote(service_mod),
            unquote(Macro.escape(rpc)),
            %{unquote(Macro.escape(stream)) | channel: channel},
            request,
            opts
          )
        end
      end)

      # Define convenience functions for non-colliding RPCs
      Enum.each(service_mod.__rpc_calls__(), fn {name, {_, req_stream}, _, options} = rpc ->
        has_collision = Map.get(options, :__name_collision__, false)

        unless has_collision do
          func_name = name |> to_string |> Macro.underscore() |> String.to_atom()
          doc = GRPC.Stub.__rpc_doc__(rpc, service_name, __MODULE__, func_name)

          @doc doc
          if req_stream do
            def unquote(func_name)(%GRPC.Channel{} = channel, opts \\ []) do
              call(unquote(name), channel, opts)
            end
          else
            def unquote(func_name)(%GRPC.Channel{} = channel, request, opts \\ []) do
              call(unquote(name), channel, request, opts)
            end
          end
        end
      end)

      # Catch-all for unknown RPC names
      def call(rpc_name, %GRPC.Channel{} = _channel, _opts_or_request, _opts)
          when is_atom(rpc_name) do
        {:error,
         GRPC.RPCError.exception(
           GRPC.Status.unimplemented(),
           "RPC #{rpc_name} not found in service #{unquote(service_name)}"
         )}
      end
    end
  end

  # Builds the @doc of the function generated for `rpc`. Called from `__using__/1`.
  @doc false
  def __rpc_doc__({name, {req, _}, {res, _}, _} = rpc, service_name, stub_mod, func_name) do
    path = "/#{service_name}/#{name}"
    stub = inspect(stub_mod)
    req_name = inspect(req)
    res_name = inspect(res)

    {kind, signature, details} =
      case GRPC.Service.grpc_type(rpc) do
        :unary ->
          {"unary", "#{func_name}(channel, request, opts \\\\ [])",
           """
           Sends one `#{req_name}` and returns one `#{res_name}`.

           ## Returns

             * `{:ok, reply}`, where `reply` is a `#{res_name}`
             * `{:ok, reply, %{headers: headers, trailers: trailers}}` with `return_headers: true`
             * `{:error, %GRPC.RPCError{}}`

           ## Example

               {:ok, reply} = #{stub}.#{func_name}(channel, request)
           """}

        :server_stream ->
          {"server streaming", "#{func_name}(channel, request, opts \\\\ [])",
           """
           Sends one `#{req_name}` and returns a stream of `#{res_name}`.

           ## Returns

             * `{:ok, replies}`, where `replies` is an `Enumerable` of
               `{:ok, #{res_name}}` or `{:error, error}` items
             * `{:ok, replies, %{headers: headers}}` with `return_headers: true`. The
               last item of `replies` is then `{:trailers, trailers}`.
             * `{:error, %GRPC.RPCError{}}`

           ## Example

               {:ok, replies} = #{stub}.#{func_name}(channel, request)
               Enum.each(replies, fn {:ok, reply} -> IO.inspect(reply) end)
           """}

        :client_stream ->
          {"client streaming", "#{func_name}(channel, opts \\\\ [])",
           """
           Opens a stream for `#{req_name}` requests and returns a `GRPC.Client.Stream`.
           It takes no request. Send each one with `GRPC.Stub.send_request/3`, end the
           stream with `end_stream: true` on the last one or with `GRPC.Stub.end_stream/1`,
           then call `GRPC.Stub.recv/2` to get the single `#{res_name}` reply as `{:ok, reply}`.

           Raises `GRPC.RPCError` if no connection is available.

           ## Example

               stream = #{stub}.#{func_name}(channel)
               stream = GRPC.Stub.send_request(stream, request)
               stream = GRPC.Stub.send_request(stream, request, end_stream: true)
               {:ok, reply} = GRPC.Stub.recv(stream)
           """}

        :bidirectional_stream ->
          {"bidirectional streaming", "#{func_name}(channel, opts \\\\ [])",
           """
           Opens a stream for `#{req_name}` requests and returns a `GRPC.Client.Stream`.
           It takes no request. Send each one with `GRPC.Stub.send_request/3`, end the
           stream with `end_stream: true` on the last one or with `GRPC.Stub.end_stream/1`,
           then call `GRPC.Stub.recv/2`. It returns `{:ok, replies}`, an `Enumerable` of
           `{:ok, #{res_name}}` or `{:error, error}` items.

           Raises `GRPC.RPCError` if no connection is available.

           ## Example

               stream = #{stub}.#{func_name}(channel)
               stream = GRPC.Stub.send_request(stream, request, end_stream: true)
               {:ok, replies} = GRPC.Stub.recv(stream)
               Enum.each(replies, fn {:ok, reply} -> IO.inspect(reply) end)
           """}
      end

    """
    Calls the `#{name}` RPC (`#{path}`, #{kind}): `#{req_name}` to `#{res_name}`.

        #{signature}

    #{details}
    ## Options

    `:timeout`, `:deadline`, `:metadata`, `:return_headers`, `:return_error_metadata`,
    `:compressor`, `:accepted_compressors` and `:codec`. Unary and server-streaming calls
    also take `:on_request`. See "Generated functions" in `GRPC.Stub`.
    """
  end

  @doc """
  Establishes a connection with a gRPC server and returns a `GRPC.Channel` required
  for sending requests. Supports advanced connection resolution via the gRPC `GRPC.Client.Resolver`
  and various target schemes (`dns`, `unix`, `xds`, `host:port`, etc).

  This function is part of the connection orchestration layer, which manages
  connection setup, name resolution, and optional load balancing.

  ## Target Syntax

  The `target` argument to `connect/2` accepts URI-like strings that are resolved
  using the configured [Resolver](GRPC.Client.Resolver).

  Supported formats:

    * `"dns://example.com:50051"` — resolves via DNS (A/AAAA records and `_grpc_config` TXT)
    * `"ipv4:10.0.0.5:50051"` — fixed IPv4 address
    * `"unix:/tmp/my.sock"` — Unix domain socket
    * `"xds:///my-service"` — resolves via xDS control plane (Envoy/Istio/Traffic Director)
    * `"127.0.0.1:50051"` — implicit DNS (default port 50051)

  If no scheme is provided, the resolver assumes `dns` by default.

  ## Options

    * `:cred` - a `GRPC.Credential` used to indicate it's a secure connection.
      An insecure connection will be created without this option.
    * `:adapter` - custom client adapter
    * `:interceptors` - client interceptors
    * `:codec` - client will use this to encode and decode binary message
    * `:compressor` - the client will use this to compress requests and decompress responses.
      If this is set, accepted_compressors will be appended also, so this can be used safely
      without `:accepted_compressors`.
    * `:accepted_compressors` - tell servers accepted compressors, this can be used without `:compressor`
    * `:headers` - headers to attach to each request
    * `:lb_policy` - load-balancing policy (`:pick_first`, `:round_robin`)
    * `:name` - a stable identity for the connection; connecting again with
      the same name reuses the running connection
    * `:pool` - connection pool options (map):
      * `:size` - number of persistent connections (default: `1`)
      * `:max_overflow` - max extra connections when pool is saturated; `nil` for no limit (default: `0`)
      * `:max_streams` - max concurrent streams per connection; `nil` for no client-side limit (default: `nil`)
      * `:health_check_enabled` - send periodic gRPC health-check pings (default: `false`)

    The pool can be disabled entirely by setting `config :grpc, pool_enabled: false` in your
    application config, which restores the pre-pool behaviour (single direct connection per `connect/2` call).

  For long-running clients, prefer declaring the connection in your
  supervision tree with `GRPC.Client.Connection` instead of calling
  `connect/2` at runtime.

  ## Examples

  ### Basic Connection

      iex> GRPC.Stub.connect("localhost:50051")
      {:ok, channel}

      iex> GRPC.Stub.connect("localhost:50051", accepted_compressors: [GRPC.Compressor.Gzip])
      {:ok, channel}

  ### DNS Target

      iex> {:ok, ch} = GRPC.Client.Connection.connect("dns://my-service.local:50051")

  ### Unix Socket

      iex> GRPC.Stub.connect("/path/to/unix.sock")
      {:ok, channel}


  ## Notes

  * When using DNS or xDS targets, the connection layer periodically refreshes endpoints.
  """
  def connect(addr, opts \\ []) when is_binary(addr) and is_list(opts) do
    Connection.connect(addr, opts)
  end

  @deprecated "Use connect/2 instead"
  def connect(host, port, opts) when is_binary(port) do
    connect(host, String.to_integer(port), opts)
  end

  def connect(host, port, opts) when is_integer(port) do
    if Application.get_env(:grpc, :http2_client_adapter) do
      raise "the :http2_client_adapter config key has been deprecated.\
      The currently supported way is to configure it\
      through the :adapter option for GRPC.Stub.connect/3"
    end

    connect(GRPC.Client.Connection.EndpointResolver.build_target(host, port), opts)
  end

  @doc """
  Disconnects the adapter and frees any resources the adapter is consuming
  """
  def disconnect(%Channel{} = channel) do
    Connection.disconnect(channel)
  end

  @doc false
  #  #  The actual function invoked when invoking an RPC function.
  #
  #  Returns
  #
  #    * Unary calls. `{:ok, reply} | {:ok, headers_map} | {:error, error}`
  #    * Client streaming. A `GRPC.Client.Stream`
  #    * Server streaming. `{:ok, Enumerable.t} | {:ok, Enumerable.t, trailers_map} | {:error, error}`
  #
  #  Options
  #
  #    * `:timeout` - request timeout. Default is 10s for unary calls and `:infinity` for
  #      client or server streaming calls
  #    * `:deadline` - when the request is timeout, will override timeout
  #    * `:metadata` - a map, your custom metadata
  #    * `:return_headers` - default is false. When it's true, a three elem tuple will be returned
  #      with the last elem being a map of headers `%{headers: headers, trailers: trailers}`(unary) or
  #      `%{headers: headers}`(server streaming)
  def call(_service_mod, rpc, %{channel: channel} = stream, request, opts) do
    {_, {req_mod, req_stream}, {res_mod, response_stream}, _rpc_options} = rpc

    # Options are validated before the channel is resolved so a configuration
    # error raises the same ArgumentError whether or not the connection is
    # healthy, instead of being masked as a retriable UNAVAILABLE.
    opts =
      if req_stream || response_stream do
        parse_req_opts([{:timeout, :infinity} | opts])
      else
        parse_req_opts([{:timeout, @default_timeout} | opts])
      end

    if Keyword.has_key?(opts, :on_request) and
         (req_stream or not is_function(opts[:on_request], 1)) do
      raise ArgumentError,
            ":on_request expects a unary function on a unary or server-streaming RPC"
    end

    if not is_list(Keyword.get(opts, :accepted_compressors, [])) do
      raise ArgumentError, "accepted_compressors is not a list"
    end

    case acquire_channel(channel, opts) do
      {:error, %GRPC.RPCError{} = error} ->
        unavailable_result(error, stream, request, req_mod, res_mod, req_stream, opts)

      {:ok, ch, pool_lease} ->
        compressor = Keyword.get(opts, :compressor, ch.compressor)

        accepted_compressors =
          Keyword.get(opts, :accepted_compressors, ch.accepted_compressors)

        accepted_compressors =
          if compressor do
            Enum.uniq([compressor | accepted_compressors])
          else
            accepted_compressors
          end

        lease_handle =
          if pool_lease do
            %{channel: channel, lease: pool_lease, atomics: :atomics.new(1, [])}
          else
            nil
          end

        stream =
          %{
            stream
            | channel: ch,
              request_mod: req_mod,
              response_mod: res_mod,
              server_stream: response_stream,
              codec: Keyword.get(opts, :codec, ch.codec),
              compressor: compressor,
              accepted_compressors: accepted_compressors,
              cancel_flag: if(req_stream && response_stream, do: :atomics.new(1, []))
          }
          |> GRPC.Client.Stream.put_payload(:__pool_lease_handle__, lease_handle)
          |> GRPC.Client.Stream.put_payload(:__origin_channel__, channel)

        if req_stream || response_stream do
          try do
            result =
              GRPC.Client.Telemetry.client_span(stream, request, fn ->
                do_call(req_stream, stream, request, opts)
              end)

            case result do
              %GRPC.Client.Stream{} = res_stream ->
                GRPC.Client.Stream.put_payload(res_stream, :__pool_lease_handle__, lease_handle)

              {:error, _} ->
                release_stream_lease(stream)
                result

              _ ->
                result
            end
          rescue
            e ->
              release_stream_lease(stream)
              reraise e, __STACKTRACE__
          catch
            kind, reason ->
              release_stream_lease(stream)
              :erlang.raise(kind, reason, __STACKTRACE__)
          end
        else
          try do
            GRPC.Client.Telemetry.client_span(stream, request, fn ->
              do_call(req_stream, stream, request, opts)
            end)
          after
            release_stream_lease(stream)
          end
        end
    end
  end

  # A channel can still carry the pool chosen at connect time after that backend
  # has gone away. Only check out from a pool selected for this RPC.
  defp acquire_channel(%Channel{} = channel, opts) do
    case resolve_channel(channel, opts) do
      {:ok, %Channel{pool: pool_ref}} when is_reference(pool_ref) ->
        checkout_pool(channel, pool_ref)

      {:ok, ch} ->
        {:ok, ch, nil}

      {:error, error} ->
        {:error, error}
    end
  end

  defp checkout_pool(channel, pool_ref) do
    case GRPC.Client.Pool.checkout(pool_ref) do
      {wrapped, actual_channel, monitor_ref} ->
        {:ok, actual_channel, {wrapped, pool_ref, monitor_ref}}

      {:error, :no_connection} ->
        unavailable_error(channel.ref)

      nil ->
        {:error,
         GRPC.RPCError.exception(GRPC.Status.resource_exhausted(), "no pool channel available")}
    end
  end

  defp release_channel(_channel, nil), do: :ok

  defp release_channel(_channel, {wrapped_channel, pool_ref, monitor_ref}) do
    GRPC.Client.Pool.checkin(pool_ref, wrapped_channel, monitor_ref)
  end

  defp release_channel(_channel, {wrapped_channel, pool_ref}) do
    GRPC.Client.Pool.checkin(pool_ref, wrapped_channel)
  end

  # Bounded re-picks let rotating policies advance past a dead entry during
  # the window before the connection process rebalances it away.
  @resolve_attempts 3

  defp resolve_channel(channel, opts), do: resolve_channel(channel, opts, @resolve_attempts, nil)

  defp resolve_channel(channel, _opts, 0, _last_pid) do
    Logger.warning(
      "no live connection process after #{@resolve_attempts} picks for #{inspect(channel.ref)}"
    )

    fallback_channel(channel)
  end

  defp resolve_channel(channel, opts, attempts, last_pid) do
    case Connection.pick_channel(channel, opts) do
      {:ok, %Channel{adapter_payload: %{conn_pid: pid}} = ch} ->
        cond do
          local_process_alive?(pid) ->
            {:ok, ch}

          # A repeated pick means the policy is not rotating (e.g. PickFirst);
          # further picks would return the same dead entry.
          pid == last_pid ->
            fallback_channel(channel)

          true ->
            resolve_channel(channel, opts, attempts - 1, pid)
        end

      {:ok, %Channel{adapter_payload: payload} = ch} when is_map(payload) ->
        # An adapter that exposes no transport pid cannot be liveness-checked;
        # treat it as usable, matching channel_alive?/1 on the connection side.
        {:ok, ch}

      # A pooled address resolves to a channel carrying the pool ref in place
      # of an adapter payload; its connection is checked out separately.
      {:ok, %Channel{pool: pool_ref} = ch} when is_reference(pool_ref) ->
        {:ok, ch}

      _ ->
        fallback_channel(channel)
    end
  end

  defp local_process_alive?(pid) when is_pid(pid) do
    node(pid) == node() and Process.alive?(pid)
  end

  defp local_process_alive?(_pid), do: false

  # A channel built by connect/2 carries its own adapter_payload and can serve
  # the RPC directly — but only while its transport process is alive; a stale
  # snapshot of a re-establishing connection must fail with UNAVAILABLE
  # instead of handing the adapter a dead conn_pid. The virtual handle of a
  # named connection has no payload at all and always fails here.
  defp fallback_channel(%Channel{adapter_payload: %{conn_pid: pid}} = channel) do
    if local_process_alive?(pid) do
      {:ok, channel}
    else
      unavailable_error(channel.ref)
    end
  end

  defp fallback_channel(%Channel{adapter_payload: payload} = channel) when is_map(payload),
    do: {:ok, channel}

  defp fallback_channel(%Channel{ref: ref}), do: unavailable_error(ref)

  defp unavailable_error(ref) do
    {:error,
     GRPC.RPCError.exception(
       GRPC.Status.unavailable(),
       "no healthy connection available for #{inspect(ref)}"
     )}
  end

  defp unavailable_result(
         error,
         %{channel: channel} = stream,
         request,
         req_mod,
         res_mod,
         req_stream,
         opts
       ) do
    config_ch =
      case Connection.get_channel(channel.ref) do
        {:ok, %Channel{} = virtual_channel} -> virtual_channel
        _ -> channel
      end

    compressor = Keyword.get(opts, :compressor, config_ch.compressor)

    stream = %{
      stream
      | request_mod: req_mod,
        response_mod: res_mod,
        codec: Keyword.get(opts, :codec, config_ch.codec),
        compressor: compressor,
        accepted_compressors:
          Keyword.get(opts, :accepted_compressors, config_ch.accepted_compressors)
    }

    GRPC.Client.Telemetry.client_span(stream, request, fn ->
      last = fn _stream, _request -> {:error, error} end
      result = run_interceptors(config_ch, last).(stream, request)

      if result == {:error, error} do
        GRPC.Client.Telemetry.mark_rpc_failure(:local_pre_send, :connection_unavailable)
      end

      # Request-streaming calls return a stream, so an error tuple cannot
      # express failure to them and errors raise instead. An interceptor may
      # have rescued the failure into a usable result; honor it the same way
      # do_call honors the chain's return value.
      case {req_stream, result} do
        {true, {:error, %GRPC.RPCError{} = transformed}} -> raise transformed
        {true, {:error, _other}} -> raise error
        _ -> result
      end
    end)
  end

  defp run_interceptors(channel, last) do
    Enum.reduce(channel.interceptors, last, fn {interceptor, opts}, acc ->
      fn s, r -> interceptor.call(s, r, acc, opts) end
    end)
  end

  # Like `run_interceptors/2`, for a `next` that returns headers. An interceptor
  # gets the long shape only if its `return_headers?/1` says so.
  defp run_interceptors(channel, last, server_stream?) do
    Enum.reduce(channel.interceptors, last, fn {interceptor, opts} = entry, acc ->
      if return_headers?(entry) do
        fn s, r -> interceptor.call(s, r, acc, opts) end
      else
        fn s, r -> call_without_headers(interceptor, opts, s, r, acc, server_stream?) end
      end
    end)
  end

  defp return_headers?({interceptor, opts}) do
    Code.ensure_loaded?(interceptor) and function_exported?(interceptor, :return_headers?, 1) and
      interceptor.return_headers?(opts)
  end

  # Strips the headers from the result of `next` and sends them to the process
  # that runs the interceptor. `next` may run in another process, so the process
  # dictionary is not used. When the interceptor returns, that process takes the
  # last message with `receive ... after 0`. This is right only if the
  # interceptor waits for every process that calls `next`, for example with
  # `Task.await/2`. A late call finds the wrapper closed (`mode` is not 0) and
  # sends nothing, so no message stays in the mailbox. The check and the send
  # are not atomic, so this is best effort: a call in that gap can leave one
  # message. If the interceptor returns `{:ok, reply}` or `{:ok, replies}`,
  # the headers go back, so an interceptor further out still sees them.
  defp call_without_headers(interceptor, opts, stream, req, next, server_stream?) do
    owner = self()
    ref = make_ref()
    # 0: the wrapper is open, and `owner` waits for the messages. 1: the
    # wrapper is closed, and the process that reads the stream gets the
    # trailers. 2: the wrapper is closed, and nobody gets a message.
    mode = :atomics.new(1, [])

    next = fn s, r ->
      case next.(s, r) do
        {:ok, replies, %{} = headers} when server_stream? ->
          send_headers(owner, ref, mode, headers)
          {:ok, drop_trailers(replies, owner, ref, mode)}

        {:ok, reply, %{} = headers} ->
          send_headers(owner, ref, mode, headers)
          {:ok, reply}

        other ->
          other
      end
    end

    try do
      result = interceptor.call(stream, req, next, opts)
      restore_headers(result, take_last(ref, :headers), ref, mode, server_stream?)
    after
      :atomics.compare_exchange(mode, 1, 0, 2)
      flush(ref)
    end
  end

  defp send_headers(owner, ref, mode, headers) do
    if :atomics.get(mode, 1) == 0, do: send(owner, {ref, :headers, headers})
    :ok
  end

  # The trailers item is the last item of the stream. Send it aside as the
  # stream runs, so the plain interceptor never sees it. The process that reads
  # the stream must also run the last item of `restore_headers/5`. If another
  # process reads it, for example `Task.async_stream/3`, the trailers are lost
  # and a message stays in that process.
  defp drop_trailers(replies, owner, ref, mode) do
    Stream.flat_map(replies, fn
      {:trailers, trailers} ->
        case :atomics.get(mode, 1) do
          0 -> send(owner, {ref, :trailers, trailers})
          1 -> send(self(), {ref, :trailers, trailers})
          _ -> :ok
        end

        []

      reply ->
        [reply]
    end)
  end

  # Whatever the plain interceptor made of the replies stays. The trailers
  # follow it as a last item. If the interceptor already read the stream to its
  # end, the item holds them. Otherwise the item takes them from the process
  # that reads the stream, when it reaches the end.
  defp restore_headers({:ok, replies}, %{} = headers, ref, mode, true) do
    last =
      case take_last(ref, :trailers) do
        nil ->
          :atomics.put(mode, 1, 1)

          Stream.flat_map([ref], fn ref ->
            case take_last(ref, :trailers) do
              nil -> []
              trailers -> [{:trailers, trailers}]
            end
          end)

        trailers ->
          [{:trailers, trailers}]
      end

    {:ok, Stream.concat(replies, last), headers}
  end

  defp restore_headers({:ok, reply}, %{} = headers, _ref, _mode, false),
    do: {:ok, reply, headers}

  defp restore_headers(result, _headers, _ref, _mode, _server_stream?), do: result

  # The last message of `kind` for `ref`, or `nil`. It does not wait.
  defp take_last(ref, kind, last \\ nil) do
    receive do
      {^ref, ^kind, value} -> take_last(ref, kind, value)
    after
      0 -> last
    end
  end

  defp flush(ref) do
    receive do
      {^ref, _kind, _value} -> flush(ref)
    after
      0 -> :ok
    end
  end

  defp do_call(
         false,
         %{channel: channel} = stream,
         request,
         opts
       ) do
    caller_asked? = !!opts[:return_headers]
    # Ask the adapter for headers only if the caller or an interceptor wants them.
    headers? = caller_asked? or Enum.any?(channel.interceptors, &return_headers?/1)

    # Headers forced for an interceptor must not turn on the caller's error metadata.
    opts = if caller_asked?, do: opts, else: Keyword.delete(opts, :return_error_metadata)

    last = fn %{codec: codec, compressor: compressor} = s, _ ->
      message = codec.encode(request)
      opts = Keyword.put(opts, :compressor, compressor)
      opts = if headers?, do: force_return_headers(opts), else: opts

      with :ok <- GRPC.Client.Stream.check_message_length(message) do
        {callback, opts} = Keyword.pop(opts, :on_request)
        dispatch_request(s, message, opts, callback)
      end
    end

    if headers? and not caller_asked? do
      channel
      |> run_interceptors(last, stream.server_stream)
      |> then(& &1.(stream, request))
      |> strip_headers(stream.server_stream)
    else
      run_interceptors(channel, last).(stream, request)
    end
  end

  defp do_call(true, %{channel: channel} = stream, req, opts) do
    # The Mint adapter keeps a reply's headers and trailers only if the flag is
    # set when the stream opens, and `handle_recv/3` needs them at `recv/2`.
    opts =
      if recv_interceptors(channel) == [],
        do: opts,
        else: Keyword.put(opts, :return_headers, true)

    last = fn s, _ ->
      channel.adapter.send_headers(s, request_opts(s, opts))
    end

    run_interceptors(channel, last).(stream, req)
  end

  defp dispatch_request(%{server_stream: true} = stream, message, opts, callback),
    do: send_and_recv(stream, message, opts, &notify_request(&1, callback))

  defp dispatch_request(stream, message, opts, callback) do
    settings = Connection.retry_settings(stream.payload.__origin_channel__.ref)

    case Retry.plan(settings, stream.path, IO.iodata_length(message)) do
      {nil, throttle} ->
        result = send_and_recv(stream, message, opts, &notify_request(&1, callback))
        Retry.record_result(throttle, result)
        result

      {policy, throttle} ->
        retried_request(stream, message, opts, callback, {policy, throttle})
    end
  end

  defp retried_request(stream, message, opts, callback, {policy, throttle}) do
    stream = GRPC.Client.Stream.put_payload(stream, :track_attempt?, true)

    Retry.run(policy, throttle, opts, fn
      0, admit, call ->
        {:ok, opts} = admit.()
        send_and_recv(stream, message, opts, &watch_cancel(&1, callback && call, callback))

      previous, admit, call ->
        send_again(stream, message, opts, {callback && call, previous, admit})
    end)
  end

  defp send_and_recv(stream, message, opts, on_sent) do
    stream
    |> stream.channel.adapter.send_request(message, request_opts(stream, opts))
    |> on_sent.()
    |> then(fn sent ->
      # Armed after `on_sent`, which may make calls of its own.
      if sent.payload[:track_attempt?] do
        Retry.Attempt.arm()
      end

      recv(sent, opts)
    end)
  end

  # Each retry picks a connection anew. Only the transport of the pick is taken, so
  # that changes interceptors made to the channel stay.
  defp send_again(stream, message, opts, {call, previous, admit}) do
    origin = stream.payload.__origin_channel__

    case acquire_channel(origin, opts) do
      {:ok, picked, pool_lease} ->
        lease_handle =
          if pool_lease do
            %{channel: origin, lease: pool_lease, atomics: :atomics.new(1, [])}
          end

        transport = Map.take(picked, [:host, :port, :scheme, :cred, :adapter_payload, :pool])

        stream =
          %{stream | channel: struct!(stream.channel, transport)}
          |> GRPC.Client.Stream.put_payload(:__pool_lease_handle__, lease_handle)
          |> GRPC.Client.Stream.put_payload(:previous_attempts, previous)

        GRPC.Client.Telemetry.clear_rpc_failure()

        try do
          with {:ok, opts} <- admit.() do
            send_and_recv(stream, message, opts, &watch_cancel(&1, call, nil))
          end
        after
          release_stream_lease(stream)
        end

      {:error, _} ->
        :unavailable
    end
  end

  defp watch_cancel(stream, nil, _callback), do: stream

  defp watch_cancel(stream, call, callback) do
    stream = Retry.track(call, stream)

    if callback do
      cancel = Retry.cancel_fun(call)

      try do
        callback.(cancel)
      catch
        kind, reason ->
          cancel.()
          :erlang.raise(kind, reason, __STACKTRACE__)
      end
    end

    stream
  end

  # Per-call metadata is added separately from the headers seen by interceptors.
  defp request_opts(%{payload: %{replace_authorization: true}}, opts) do
    case opts[:metadata] do
      nil -> opts
      metadata -> Keyword.put(opts, :metadata, GRPC.Client.Stream.drop_authorization(metadata))
    end
  end

  defp request_opts(_stream, opts), do: opts

  defp notify_request(stream, nil), do: stream

  defp notify_request(stream, callback) do
    flag = :atomics.new(1, [])
    stream = %{stream | cancel_flag: flag}

    # Leave the pool lease to the process receiving the response. The process
    # cancelling the request need not be the owner of the lease monitor.
    cancel = fn ->
      if :atomics.compare_exchange(flag, 1, 0, 1) == :ok do
        stream.channel.adapter.cancel(stream)
      end

      :ok
    end

    try do
      callback.(cancel)
      stream
    catch
      kind, reason ->
        cancel.()
        :erlang.raise(kind, reason, __STACKTRACE__)
    end
  end

  @doc """
  Send streaming requests.

  The last request can be sent with `:end_stream` option, or you can call `end_stream/1`
  to send a frame with END_STREAM flag to end the stream.

  ## Options

    * `:end_stream` - indicates it's the last one request, then the stream will be in
      half_closed state. Default is false.
  """
  def send_request(%{__interface__: interface} = stream, request, opts \\ []) do
    interface[:send_request].(stream, request, opts)
  end

  @doc """
  Send END_STREAM frame to end the stream.

  The stream will be in half_closed state after this is called.

  ## Examples

      iex> stream = GRPC.Stub.send_request(stream, request)
      iex> GRPC.Stub.end_stream(stream)
  """
  def end_stream(%{channel: channel} = stream) do
    channel.adapter.end_stream(stream)
  end

  @doc """
  Cancel a stream in a streaming client.

  After that, callings to `recv/2` will return a CANCEL error.
  """
  def cancel(%{channel: channel} = stream) do
    if flag = Map.get(stream, :cancel_flag), do: GRPC.Client.Stream.set_flag(flag)
    release_stream_lease(stream)

    case channel.adapter.cancel(stream) do
      :ok -> %{stream | canceled: true}
      other -> other
    end
  end

  @doc """
  Receive replies when requests are streaming.

  * If the reply is not streaming, a normal reply struct will be returned
  * If the reply is streaming, a enumerable `Stream` will be returned.
    You can use `Enum` to fetch further replies or `Stream` to manipulate it.
    Each item in the `Enumerable` is a tuple `{:ok, reply}` or `{:error, error}`.
    When `:return_headers` is true, the last item in the `Enumerable` will be
    `{:trailers, map}`

  ## Examples

      # Reply is not streaming
      {:ok, reply} = GRPC.Stub.recv(stream)

      # Reply is streaming
      {:ok, ex_stream} = GRPC.Stub.recv(stream)
      replies = Enum.map(ex_stream, fn({:ok, reply}) -> reply end)

  ## Options

    * `:timeout` - how long to wait, in milliseconds. The default is 10 seconds for a
      unary call and `:infinity` for a streaming one
    * `:deadline` - when the request is timeout, will override timeout
    * `:return_headers` - `true` returns the last value per name. Use `:lists` to
      keep all values of repeated custom metadata in wire order.
    * `:return_error_metadata` - with `:return_headers`, an error from the server is
      `{:error, error, metadata}`. See `GRPC.Client.ErrorMetadata`.

  ## Stream behavior

  Read a server stream in one pass. With the Gun adapter, stopping before the end,
  as `Enum.take/2` does, cancels the call.

  A bidirectional stream stays open when you stop early, so you can read one reply,
  send the next request and read again:

      iex> Enum.at(ex_stream, 0)
      {:ok, first_reply}
      iex> Enum.at(ex_stream, 0)
      {:ok, second_reply}

  A bidirectional stream you give up on is not released. Call `cancel/1` for it.
  """
  def recv(stream, opts \\ [])

  def recv(%{canceled: true} = stream, _) do
    release_stream_lease(stream)
    {:error, @canceled_error}
  end

  def recv(%{__interface__: interface} = stream, opts) do
    opts =
      if is_list(opts) do
        default_timeout =
          if Map.get(stream, :grpc_type) in [
               :client_stream,
               :server_stream,
               :bidirectional_stream
             ] do
            :infinity
          else
            @default_timeout
          end

        parse_recv_opts(Keyword.put_new(opts, :timeout, default_timeout))
      else
        opts
      end

    # `handle_recv/3` interceptors see headers and trailers whether or not the
    # caller asked, so ask the adapter for them and strip them afterwards.
    # Unary and server-streaming calls run their interceptors in `call/5`.
    recv_interceptors = recv_interceptors(stream)
    caller_opts = opts

    opts =
      if recv_interceptors != [] and is_list(opts),
        do: force_return_headers(opts),
        else: opts

    try do
      interface[:receive_data].(stream, opts)
    rescue
      e ->
        release_stream_lease(stream)
        reraise e, __STACKTRACE__
    catch
      kind, reason ->
        release_stream_lease(stream)
        :erlang.raise(kind, reason, __STACKTRACE__)
    else
      result ->
        result = handle_recv_result(result, stream)

        if recv_interceptors == [] do
          result
        else
          recv_interceptors
          |> Enum.reduce(result, fn {interceptor, interceptor_opts}, acc ->
            interceptor.handle_recv(stream, acc, interceptor_opts)
          end)
          |> strip_headers(streaming_response?(stream), caller_opts)
        end
    end
  end

  # Error metadata needs the caller's own `return_headers`, not a forced one.
  defp force_return_headers(opts) do
    if opts[:return_headers] do
      opts
    else
      opts
      |> Keyword.delete(:return_error_metadata)
      |> Keyword.put(:return_headers, true)
    end
  end

  # Interceptors of a client-streaming or bidi stream that implement the
  # optional `handle_recv/3`, in the order they run.
  defp recv_interceptors(%{grpc_type: type, channel: channel})
       when type in [:client_stream, :bidirectional_stream],
       do: recv_interceptors(channel)

  defp recv_interceptors(%{interceptors: interceptors}) when is_list(interceptors) do
    Enum.filter(interceptors, fn {interceptor, _opts} ->
      Code.ensure_loaded?(interceptor) and function_exported?(interceptor, :handle_recv, 3)
    end)
  end

  defp recv_interceptors(_), do: []

  # Puts a result back in the shape the caller asked for. With `return_headers`
  # the caller gets the result as the adapter built it.
  defp strip_headers(result, streaming_response?, opts) do
    if opts[:return_headers] do
      result
    else
      strip_headers(result, streaming_response?)
    end
  end

  defp strip_headers({:ok, [], %{} = _headers}, true), do: {:ok, []}

  defp strip_headers({:ok, replies, %{} = _headers}, true),
    do: {:ok, Stream.reject(replies, &match?({:trailers, _}, &1))}

  defp strip_headers({:ok, reply, %{} = _headers}, false), do: {:ok, reply}
  defp strip_headers(result, _streaming_response?), do: result

  defp stream_lease_handle(%{payload: %{__pool_lease_handle__: handle}}), do: handle
  defp stream_lease_handle(_), do: nil

  defp release_stream_lease(stream) do
    stream
    |> stream_lease_handle()
    |> release_lease_handle()
  end

  defp release_lease_handle(%{atomics: atomics} = handle) when node(atomics) != node() do
    # The pool registry lives on the checkout node. It deduplicates
    # check-ins by monitor reference, including when the owner has exited.
    :erpc.call(node(atomics), fn -> release_channel(handle.channel, handle.lease) end)
  end

  defp release_lease_handle(%{channel: channel, lease: lease, atomics: atomics}) do
    if :atomics.exchange(atomics, 1, 1) == 0 do
      release_channel(channel, lease)
    end
  end

  defp release_lease_handle(_), do: :ok

  defp streaming_response?(%{server_stream: true}), do: true

  defp streaming_response?(%{grpc_type: type})
       when type in [:server_stream, :bidirectional_stream],
       do: true

  defp streaming_response?(_), do: false

  defp handle_recv_result(result, %{grpc_type: type, cancel_flag: flag} = stream)
       when type in [:unary, :server_stream] and not is_nil(flag) do
    if GRPC.Client.Stream.flag_set?(flag) do
      release_stream_lease(stream)
      GRPC.Client.Telemetry.mark_rpc_failure(:after_dispatch, :cancelled)
      {:error, @canceled_error}
    else
      finish_recv(result, stream)
    end
  end

  defp handle_recv_result(result, stream), do: finish_recv(result, stream)

  defp finish_recv(result, stream) do
    handle = stream_lease_handle(stream)

    if streaming_response?(stream) do
      case result do
        {:ok, []} ->
          release_lease_handle(handle)
          {:ok, []}

        {:ok, [], headers} ->
          release_lease_handle(handle)
          {:ok, [], headers}

        {:ok, enum_stream} ->
          {:ok, wrap_replies(enum_stream, stream, handle)}

        {:ok, enum_stream, headers} ->
          {:ok, wrap_replies(enum_stream, stream, handle), headers}

        error_or_other ->
          release_lease_handle(handle)
          error_or_other
      end
    else
      release_lease_handle(handle)
      result
    end
  end

  defp wrap_replies(enum_stream, stream, handle) do
    flag = Map.get(stream, :cancel_flag)
    server_stream? = Map.get(stream, :grpc_type) == :server_stream

    if flag == nil and handle == nil do
      enum_stream
    else
      Stream.transform(
        enum_stream,
        fn -> false end,
        fn item, cancel_reported? ->
          cond do
            cancel_reported? ->
              {:halt, true}

            GRPC.Client.Stream.flag_set?(flag) ->
              {[{:error, @canceled_error}], true}

            true ->
              {[item], false}
          end
        end,
        # Cancellation can stop the response process before it emits any more
        # items. Report the cancellation even when the underlying stream ends.
        fn reported? ->
          if not reported? and server_stream? and GRPC.Client.Stream.flag_set?(flag) do
            {[{:error, @canceled_error}], true}
          else
            {[], reported?}
          end
        end,
        fn _cancel_reported? -> release_lease_handle(handle) end
      )
    end
  end

  @valid_req_opts [
    :timeout,
    :deadline,
    :compressor,
    :accepted_compressors,
    :grpc_encoding,
    :metadata,
    :codec,
    :return_headers,
    :return_error_metadata
  ]
  defp parse_req_opts(opts) when is_list(opts) do
    # Map.new is used so we can keep the last value
    # passed for a given key
    opts
    |> Map.new(fn
      {:deadline, deadline} ->
        {:timeout, GRPC.TimeUtils.to_relative(deadline)}

      {key, value} when key in @valid_req_opts or key == :on_request ->
        {key, value}

      {key, _} ->
        raise ArgumentError, "option #{inspect(key)} is not supported"
    end)
    |> Map.to_list()
  end

  defp parse_recv_opts(list) when is_list(list) do
    # Map.new is used so we can keep the last value
    # passed for a given key

    list
    |> Map.new(fn
      {:deadline, deadline} ->
        {:deadline, GRPC.TimeUtils.to_relative(deadline)}

      {key, _} when key not in @valid_req_opts ->
        raise ArgumentError, "option #{inspect(key)} is not supported"

      kv ->
        kv
    end)
    |> Map.to_list()
  end
end
