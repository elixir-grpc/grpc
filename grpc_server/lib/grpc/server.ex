defmodule GRPC.Server do
  @moduledoc """
  A gRPC server which handles requests by calling user-defined functions.

  You should pass a `GRPC.Service` in when *use* the module:

      defmodule Greeter.Service do
        use GRPC.Service, name: "ping"

        rpc :SayHello, Request, Reply
        rpc :SayGoodbye, stream(Request), stream(Reply)
      end

      defmodule Greeter.Server do
        use GRPC.Server, service: Greeter.Service

        def say_hello(request, _stream) do
          Reply.new(message: "Hello")
        end

        def say_goodbye(request_enum, stream) do
          requests = Enum.map request_enum, &(&1)
          GRPC.Server.send_reply(stream, reply1)
          GRPC.Server.send_reply(stream, reply2)
        end
      end

  Your functions should accept a client request and a `GRPC.Server.Stream`.
  The request will be a `Enumerable.t`(created by Elixir's `Stream`) of requests
  if it's streaming. If a reply is streaming, you need to call `send_reply/2` to send
  replies one by one instead of returning reply in the end.

  ## gRPC HTTP/JSON transcoding

  Transcoding can be enabled by using the option `http_transcode: true`:

      defmodule Greeter.Service do
        use GRPC.Service, name: "ping"

        rpc :SayHello, Request, Reply
        rpc :SayGoodbye, stream(Request), stream(Reply)
      end

      defmodule Greeter.Server do
        use GRPC.Server, service: Greeter.Service, http_transcode: true

        def say_hello(request, _stream) do
          Reply.new(message: "Hello" <> request.name)
        end

        def say_goodbye(request_enum, stream) do
          requests = Enum.map request_enum, &(&1)
          GRPC.Server.send_reply(stream, reply1)
          GRPC.Server.send_reply(stream, reply2)
        end
      end

  With transcoding enabled gRPC methods can be used over HTTP/1 with JSON i.e

      POST localhost/helloworld.Greeter/SayHello`
      Content-Type: application/json
      {
        "message": "gRPC"
      }

      HTTP/1.1 200 OK
      Content-Type: application/json
      {
        "message": "Hello gRPC"
      }

  By using  `option (google.api.http)` annotations in the `.proto` file the mapping between
  HTTP/JSON to gRPC methods and parameters can be customized:

      syntax = "proto3";

      import "google/api/annotations.proto";
      import "google/protobuf/timestamp.proto";

      package helloworld;

      service Greeter {
        rpc SayHello (HelloRequest) returns (HelloReply) {
          option (google.api.http) = {
            get: "/v1/greeter/{name}"
          };
        }
      }

      message HelloRequest {
        string name = 1;
      }

      message HelloReply {
        string message = 1;
      }

  In addition to the `POST localhost/helloworld.Greeter/SayHello` route in the previous examples
  this creates an additional route: `GET localhost/v1/greeter/:name`

      GET localhost/v1/greeter/gRPC
      Accept: application/json

      HTTP/1.1 200 OK
      Content-Type: application/json
      {
        "message": "Hello gRPC"
      }

  Custom codecs do not work with HTTP/JSON transcoding.
  For more comprehensive documentation on annotation usage in `.proto` files [see](https://cloud.google.com/endpoints/docs/grpc/transcoding)
  """

  alias GRPC.RPCError
  alias GRPC.Server.RequestReader
  alias GRPC.Server.Router

  defmacro __using__(opts) do
    quote bind_quoted: [opts: opts], location: :keep do
      opts =
        Keyword.validate!(opts, [
          :service,
          codecs: [GRPC.Codec.Proto, GRPC.Codec.WebText, GRPC.Codec.JSON],
          compressors: [],
          http_transcode: false
        ])

      service_mod = opts[:service]
      service_name = service_mod.__meta__(:name)
      codecs = opts[:codecs]
      compressors = opts[:compressors]
      http_transcode = opts[:http_transcode]

      codecs = if http_transcode, do: [GRPC.Codec.JSON | codecs], else: codecs
      collision_map = service_mod.__rpc_name_collisions__()

      # Emit warnings for collisions
      if map_size(collision_map) > 0 do
        collision_summary =
          collision_map
          |> Enum.map(fn {underscored, originals} ->
            names = Enum.map_join(originals, ", ", &":#{&1}")
            "  - #{names} → #{underscored}/N"
          end)
          |> Enum.join("\n")

        IO.warn("""
        RPC name collision detected in service #{service_name}.
        The following RPC names collide when converted to snake_case:
        #{collision_summary}
        """)
      end

      routes =
        for {name, _, _, options} = rpc <- service_mod.__rpc_calls__(), reduce: [] do
          acc ->
            path = "/#{service_name}/#{name}"

            acc =
              if http_transcode and Map.has_key?(options, :http) do
                %{value: http_rule} = GRPC.Service.rpc_options(rpc, :http)
                route = Macro.escape({:http_transcode, Router.build_route(http_rule)})
                [route | acc]
              else
                acc
              end

            [{:grpc, path} | acc]
        end

      Enum.each(service_mod.__rpc_calls__(), fn {name, _, _, options} = rpc ->
        # Use underscored name for function dispatch
        # Note: Colliding RPCs will cause compilation errors, which is intentional
        func_name = name |> to_string |> Macro.underscore() |> String.to_atom()

        path = "/#{service_name}/#{name}"
        grpc_type = GRPC.Service.grpc_type(rpc)

        def __call_rpc__(unquote(path), http_method, stream)
            when http_method == :post or http_method == :options do
          GRPC.Server.call(
            unquote(service_mod),
            %{
              stream
              | service_name: unquote(service_name),
                method_name: unquote(to_string(name)),
                grpc_type: unquote(grpc_type)
            },
            unquote(Macro.escape(rpc)),
            unquote(func_name)
          )
        end

        if http_transcode and Map.has_key?(options, :http) do
          %{value: http_rule} = GRPC.Service.rpc_options(rpc, :http)
          {http_method, http_path, _matches} = Router.build_route(http_rule)

          def __call_rpc__(unquote(http_path), unquote(http_method), stream) do
            GRPC.Server.call(
              unquote(service_mod),
              %{
                stream
                | service_name: unquote(service_name),
                  method_name: unquote(to_string(name)),
                  grpc_type: unquote(grpc_type),
                  http_method: unquote(http_method)
              },
              unquote(Macro.escape(rpc)),
              unquote(func_name)
            )
          end
        end
      end)

      def __call_rpc__(_http_path, _http_method, stream) do
        raise GRPC.RPCError, status: :unimplemented
      end

      # Resolves a procedure path without creating atoms from it.
      Enum.each(service_mod.__rpc_calls__(), fn {name, _, _, _} = rpc ->
        func_name = name |> to_string() |> Macro.underscore() |> String.to_atom()

        def __rpc__(unquote("/#{service_name}/#{name}")),
          do: {:ok, unquote(Macro.escape(rpc)), unquote(func_name)}
      end)

      def __rpc__(_path), do: :error

      def service_name(_) do
        ""
      end

      def __meta__(:service), do: unquote(service_mod)
      def __meta__(:codecs), do: unquote(codecs)
      def __meta__(:compressors), do: unquote(compressors)
      def __meta__(:routes), do: unquote(routes)
    end
  end

  # The entry for a transport, reached through the generated `__call_rpc__/3`. The
  # request is read after the handler is known to exist, and outside its telemetry span.
  @doc false
  def call(_service_mod, stream, rpc, func_name) do
    stream = put_rpc(stream, rpc)

    with :ok <- ensure_implemented(stream.server, func_name),
         {:ok, request} <- RequestReader.read(stream) do
      execute(stream, func_name, request, handler(stream, func_name))
    end
  end

  @doc """
  Looks up the method a procedure path names, as `GRPC.Service.descriptor/1`
  describes it, so that a server can decode the request.

  > #### Experimental API {: .warning}
  >
  > The method lookup and the fields it returns may change in a future release.

  `target` is a `GRPC.Endpoint` or a `GRPC.Server` module, as for `invoke/4`.
  Returns `:error` for an unknown path, without creating atoms from it.

      {:ok, method} = GRPC.Server.method(MyEndpoint, "/helloworld.Greeter/SayHello")
      method.request
      #=> Helloworld.HelloRequest
  """
  @doc experimental: true
  def method(target, path) do
    with {:ok, _endpoint, server} <- resolve_server(target, path) do
      Map.fetch(GRPC.Service.descriptor(server.__meta__(:service)).methods, path)
    end
  end

  @doc """
  Runs one call for a server that has its own listener and wire format. See
  `GRPC.Server.Transport`.

  > #### Experimental API {: .warning}
  >
  > The arguments and return values of this function may change in a future release.

  `target` is a `GRPC.Endpoint`, which picks the server from `path` and runs its
  interceptors, or a `GRPC.Server` module on its own, which runs none. `path` is
  the gRPC procedure path, `/package.Service/Method`. HTTP transcoding routes are
  not resolved.

  `request` is a struct of the method's request module. For a request stream it
  is an enumerable of them, consumed only as far as the handler reads it; raising
  a `GRPC.RPCError` from it ends the call with that error.

  Blocks until the call has ended. The response goes to the transport of
  `context`. The return value repeats the status that
  `c:GRPC.Server.Transport.finish/3` got, with the transport's last state:

    * `{:ok, state}`
    * `{:error, %GRPC.RPCError{}, state}`
  """
  @doc experimental: true
  @spec invoke(module(), String.t(), term(), GRPC.Server.Context.t()) ::
          {:ok, term()} | {:error, %GRPC.RPCError{}, term()}
  def invoke(target, path, request, %GRPC.Server.Context{} = context) do
    with {:ok, endpoint, server} <- resolve_server(target, path),
         {:ok, {name, {_, request_stream?}, _, _} = rpc, func_name} <- server.__rpc__(path),
         :ok <- ensure_implemented(server, func_name) do
      stream =
        put_rpc(
          %GRPC.Server.Stream{
            server: server,
            endpoint: endpoint,
            service_name: server.__meta__(:service).__meta__(:name),
            method_name: to_string(name),
            grpc_type: GRPC.Service.grpc_type(rpc)
          },
          rpc
        )

      request = to_request(request, request_stream?)

      GRPC.Server.Invocation.run(context, stream, fn stream ->
        execute(stream, func_name, request, handler(stream, func_name))
      end)
    else
      :error ->
        GRPC.Server.Invocation.reject(context, RPCError.exception(status: :unimplemented))

      {:error, error} ->
        GRPC.Server.Invocation.reject(context, error)
    end
  end

  defp resolve_server(target, path) do
    Code.ensure_loaded!(target)

    if function_exported?(target, :__rpc__, 1) do
      {:ok, nil, target}
    else
      servers = servers_to_map(target.__meta__(:servers))

      with ["", service_name, _method] <- String.split(path, "/"),
           {:ok, server} <- Map.fetch(servers, service_name) do
        {:ok, target, server}
      else
        _ -> :error
      end
    end
  end

  # Handlers are promised an `Elixir.Stream`, and `GRPC.Stream.from/2` would take
  # any other enumerable for a single message.
  defp to_request(request, true = _request_stream?), do: Elixir.Stream.map(request, & &1)
  defp to_request(request, false = _request_stream?), do: request

  defp put_rpc(stream, {_, {req_mod, _}, {res_mod, _}, _} = rpc) do
    %{
      stream
      | request_mod: req_mod,
        request_id: generate_request_id(),
        response_mod: res_mod,
        rpc: rpc
    }
  end

  defp generate_request_id do
    binary = <<
      System.system_time(:nanosecond)::64,
      :erlang.phash2({node(), self()}, 16_777_216)::24,
      :erlang.unique_integer()::32
    >>

    Base.url_encode64(binary, padding: false)
  end

  defp ensure_implemented(server, func_name) do
    if function_exported?(server, func_name, 2) do
      :ok
    else
      {:error, GRPC.RPCError.new(:unimplemented)}
    end
  end

  # A CORS preflight runs the interceptors, which answer it, and never the handler.
  defp handler(%{is_preflight?: true}, _func_name), do: fn _request, _stream -> [] end

  defp handler(%{server: server}, func_name) do
    fn request, stream -> apply(server, func_name, [request, stream]) end
  end

  # `:max_message_length` bounds one message in either direction; see
  # `GRPC.Message.max_message_length/0`. The Cowboy handler reads it from here too.
  @doc false
  def max_message_length do
    Application.get_env(:grpc, :max_message_length, Bitwise.bsl(1, 31))
  end

  # The server setting can only tighten the limit: GRPC.Message applies
  # :max_message_length to everything it parses.
  defp max_receive_message_length do
    case Application.get_env(:grpc, :server_max_receive_message_length) do
      nil -> max_message_length()
      limit -> min(limit, max_message_length())
    end
  end

  # The error for a received message of `length` bytes, or `nil` when it is within the limit.
  @doc false
  def message_too_large(length) do
    max_length = max_receive_message_length()

    if length > max_length do
      RPCError.exception(
        status: :resource_exhausted,
        message:
          "Received message is too large (#{length} bytes, the limit is #{max_length} bytes)"
      )
    end
  end

  # The one path that runs a handler. Every call goes through it exactly once.
  defp execute(
         %{server: server, endpoint: endpoint, rpc: {_, _, {_, response_stream?}, _}} = stream,
         func_name,
         request,
         handler
       ) do
    GRPC.Telemetry.server_span(server, endpoint, func_name, stream, fn ->
      last = fn r, s ->
        reply = handler.(r, s)

        if response_stream? do
          {:ok, stream}
        else
          {:ok, stream, reply}
        end
      end

      next = build_chain(interceptors(endpoint, server), last)

      next.(request, stream)
    end)
  end

  # Wraps `last` in the interceptors, given as initialized `{module, opts}`
  # in call order. The first one runs first. Also used by `GRPC.Server.Test`.
  @doc false
  def build_chain(interceptors, last) do
    interceptors
    |> Enum.reverse()
    |> Enum.reduce(last, fn {interceptor, opts}, acc ->
      fn r, s -> interceptor.call(r, s, acc, opts) end
    end)
  end

  defp interceptors(nil, _), do: []

  defp interceptors(endpoint, server) do
    endpoint.__meta__(:interceptors) ++
      Map.get(endpoint.__meta__(:server_interceptors), server, [])
  end

  # Start the gRPC server. Only used in starting a server manually using `GRPC.Server.start(servers)`
  #
  # A generated `port` will be returned if the port is `0`.
  #
  # ## Examples
  #
  #     iex> {:ok, _, port} = GRPC.Server.start(Greeter.Server, 50051)
  #     iex> {:ok, _, port} = GRPC.Server.start(Greeter.Server, 0, ip: {:local, "path/to/unix.sock"})
  #
  # ## Options
  #
  #   * `:cred` - a credential created by functions of `GRPC.Credential`,
  #               an insecure server will be created without this option
  #   * `:adapter` - use a custom server adapter instead of default `GRPC.Server.Adapters.Cowboy`
  #   * `:adapter_opts` - configuration for the specified adapter.
  #     * `:status_handler` - adds a status handler that could be listening on HTTP/1, if necessary.
  #                           It should follow the format defined by cowboy_router:compile/3
  @doc false
  def start(servers, port, opts \\ []) do
    adapter = Keyword.get(opts, :adapter) || GRPC.Server.Adapters.Cowboy
    servers = GRPC.Server.servers_to_map(servers)
    adapter.start(nil, servers, port, opts)
  end

  @doc false
  def start_endpoint(endpoint, port, opts \\ []) do
    opts =
      Keyword.validate!(opts, [
        :max_body_size,
        adapter: GRPC.Server.Adapters.Cowboy,
        adapter_opts: [],
        exception_log_filter: nil
      ])

    adapter = opts[:adapter]
    servers = endpoint.__meta__(:servers)
    servers = GRPC.Server.servers_to_map(servers)
    adapter.start(endpoint, servers, port, opts)
  end

  # Stop the server
  #
  # ## Examples
  #
  #     iex> GRPC.Server.stop(Greeter.Server)
  #
  # ## Options
  #
  #   * `:adapter` - use a custom adapter instead of default `GRPC.Server.Adapters.Cowboy`
  @doc false
  def stop(servers, opts \\ []) do
    opts = Keyword.validate!(opts, adapter: GRPC.Server.Adapters.Cowboy)
    adapter = opts[:adapter]
    servers = GRPC.Server.servers_to_map(servers)
    adapter.stop(nil, servers)
  end

  @doc false
  def stop_endpoint(endpoint, opts \\ []) do
    opts = Keyword.validate!(opts, adapter: GRPC.Server.Adapters.Cowboy)
    adapter = opts[:adapter]
    servers = endpoint.__meta__(:servers)
    servers = GRPC.Server.servers_to_map(servers)
    adapter.stop(endpoint, servers)
  end

  @doc """
  Send streaming reply.

  ## Examples

      iex> GRPC.Server.send_reply(stream, reply)
  """
  def send_reply(
        %{__interface__: interface} = stream,
        reply,
        opts \\ []
      ) do
    interface[:send_reply].(stream, reply, opts)
  end

  @doc """
  Send custom metadata(headers).

  You can send headers only once, before that you can set headers using `set_headers/2`.
  """
  def send_headers(%{adapter: adapter} = stream, headers) do
    adapter.send_headers(stream.payload, headers)
    stream
  end

  @doc """
  Set custom metadata(headers).

  You can set headers more than once.
  """
  def set_headers(%{adapter: adapter} = stream, headers) do
    adapter.set_headers(stream.payload, headers)
    stream
  end

  @doc """
  Set custom trailers, which will be sent at the end of the call.
  Later calls replace matching keys and preserve other trailers.
  """
  def set_trailers(%{adapter: adapter} = stream, trailers) do
    adapter.set_resp_trailers(stream.payload, trailers)
    stream
  end

  @doc """
  Set compressor to compress responses. An accepted compressor will be set if clients use one,
  even if `set_compressor` is not called. But this can be called to override the chosen.
  """
  def set_compressor(%{adapter: adapter} = stream, compressor) do
    adapter.set_compressor(stream.payload, compressor)
    stream
  end

  @doc false
  def send_trailers(%{adapter: adapter} = stream, trailers) do
    adapter.send_trailers(stream.payload, trailers)
    stream
  end

  @doc false
  def servers_to_map(servers) do
    Enum.reduce(List.wrap(servers), %{}, fn s, acc ->
      Map.put(acc, s.__meta__(:service).__meta__(:name), s)
    end)
  end
end
