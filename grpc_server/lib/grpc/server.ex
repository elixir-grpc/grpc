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
  alias GRPC.Server.Router
  alias GRPC.Server.Transcode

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

      def service_name(_) do
        ""
      end

      def __meta__(:service), do: unquote(service_mod)
      def __meta__(:codecs), do: unquote(codecs)
      def __meta__(:compressors), do: unquote(compressors)
      def __meta__(:routes), do: unquote(routes)
    end
  end

  @doc false
  def call(
        _service_mod,
        stream,
        {_, {req_mod, req_stream}, {res_mod, res_stream}, _options} = rpc,
        func_name
      ) do
    request_id = generate_request_id()

    stream = %{
      stream
      | request_mod: req_mod,
        request_id: request_id,
        response_mod: res_mod,
        rpc: rpc
    }

    handle_request(req_stream, res_stream, stream, func_name)
  end

  defp generate_request_id do
    binary = <<
      System.system_time(:nanosecond)::64,
      :erlang.phash2({node(), self()}, 16_777_216)::24,
      :erlang.unique_integer()::32
    >>

    Base.url_encode64(binary, padding: false)
  end

  defp handle_request(req_s, res_s, %{server: server} = stream, func_name) do
    if function_exported?(server, func_name, 2) do
      do_handle_request(req_s, res_s, stream, func_name)
    else
      {:error, GRPC.RPCError.new(:unimplemented)}
    end
  end

  defp do_handle_request(
         false,
         res_stream,
         %{
           rpc: rpc,
           request_mod: req_mod,
           codec: codec,
           adapter: adapter,
           payload: payload,
           access_mode: :http_transcoding
         } = stream,
         func_name
       ) do
    {:ok, data} = adapter.read_body(payload)
    rule = GRPC.Service.rpc_options(rpc, :http) || %{value: %{}}
    bindings = adapter.get_bindings(payload)
    qs = adapter.get_qs(payload)

    with {:ok, request_body} <- decode_transcoded_body(codec, data, req_mod),
         {:ok, request} <- Transcode.map_request(rule.value, request_body, bindings, qs, req_mod) do
      call_with_interceptors(res_stream, func_name, stream, request)
    else
      # Only an RPCError becomes a reply; any other error would end the
      # request with an empty 204.
      {:error, %Protobuf.JSON.DecodeError{} = error} ->
        {:error, RPCError.exception(:invalid_argument, Exception.message(error))}

      resp = {:error, _} ->
        resp
    end
  end

  defp do_handle_request(false, res_stream, %{is_preflight?: true} = stream, func_name) do
    call_with_interceptors(res_stream, func_name, stream, [])
  end

  defp do_handle_request(
         false,
         res_stream,
         %{request_mod: req_mod, codec: codec, adapter: adapter, payload: payload} = stream,
         func_name
       ) do
    {:ok, data} = adapter.read_body(payload)

    with {:ok, body} <- unpack_body(codec, data),
         {:ok, message} <- validate_message(stream, body),
         {:ok, request} <- decode_request(codec, message, req_mod) do
      call_with_interceptors(res_stream, func_name, stream, request)
    end
  end

  # Transcoding maps one request message from the path, query and body. A request
  # stream has no such mapping, and decoding its frames alone would drop the path
  # bindings (GHSA-xc5v-89vq-hv5m).
  defp do_handle_request(true, _res_stream, %{access_mode: :http_transcoding}, _func_name) do
    {:error, RPCError.exception(:unimplemented, "A request stream cannot be transcoded")}
  end

  defp do_handle_request(
         true,
         res_stream,
         %{adapter: adapter, payload: payload} = stream,
         func_name
       ) do
    reading_stream =
      adapter.reading_stream(payload)
      |> Elixir.Stream.map(fn {flag, message} ->
        check_message_length!(message)
        decode_stream_message!(stream, flag, message)
      end)

    call_with_interceptors(res_stream, func_name, stream, reading_stream)
  end

  defp unpack_body(codec, data) do
    if function_exported?(codec, :unpack_from_channel, 1) do
      {:ok, codec.unpack_from_channel(data)}
    else
      {:ok, data}
    end
  rescue
    error -> {:error, internal_error("Could not decode the request body: ", error)}
  end

  defp validate_message(_stream, <<>>),
    do: {:error, RPCError.exception(:unimplemented, "A unary call takes one message, got none")}

  defp validate_message(stream, body) do
    # from_data/2 knows only :max_message_length, so the receive limit is checked around it.
    with :ok <- check_declared_length(body) do
      parse_message(stream, body)
    end
  end

  defp parse_message(stream, body) do
    case GRPC.Message.from_data(stream, body) do
      {:ok, message, <<>>} ->
        with :ok <- check_decompressed_length(message), do: {:ok, message}

      {:ok, _message, <<_flag, length::32, _::binary-size(length), _::binary>>} ->
        {:error, RPCError.exception(:unimplemented, "A unary call takes one message, got more")}

      {:ok, _message, _not_a_message} ->
        {:error, RPCError.exception(:internal, "The request has bytes after its message")}

      {:trailers, _trailers, _rest} ->
        {:error, RPCError.exception(:internal, "A request cannot carry a trailers frame")}

      {:error, _error} = error ->
        error
    end
  end

  defp decode_request(codec, data, req_mod) do
    {:ok, codec.decode(data, req_mod)}
  rescue
    error -> {:error, internal_error("Could not decode the request message: ", error)}
  end

  defp decode_stream_message!(%{codec: codec, request_mod: req_mod} = stream, flag, message) do
    case decode_request(codec, decompress!(stream, flag, message), req_mod) do
      {:ok, request} -> request
      {:error, error} -> raise error
    end
  end

  defp decompress!(_stream, 0, message), do: message

  defp decompress!(%{compressor: nil}, 1, _message),
    do: raise_internal!("The compressed flag is set, but grpc-encoding names no compressor")

  defp decompress!(%{compressor: compressor}, 1, message) do
    message = compressor.decompress(message)

    case check_decompressed_length(message) do
      :ok -> message
      {:error, error} -> raise error
    end
  rescue
    error in RPCError -> reraise error, __STACKTRACE__
    error -> raise internal_error("Could not decompress the request message: ", error)
  end

  defp decompress!(_stream, flag, _message) when flag in [:trailers, 0x80],
    do: raise_internal!("A request cannot carry a trailers frame")

  defp decompress!(_stream, flag, _message),
    do: raise_internal!("A request message cannot have flag #{flag}")

  defp raise_internal!(message), do: raise(RPCError, status: :internal, message: message)

  defp internal_error(prefix, error) do
    reason = error |> Exception.message() |> String.replace(~r/\s+/, " ") |> String.trim()
    RPCError.exception(:internal, prefix <> reason)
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

  defp check_message_length!(message) do
    if error = message_too_large(byte_size(message)), do: raise(error)
  end

  defp check_declared_length(<<_flag::8, length::32, _::binary>>) do
    case message_too_large(length) do
      nil -> :ok
      error -> {:error, error}
    end
  end

  defp check_declared_length(_body), do: :ok

  # Without the server setting a compressed message is bounded by its size on the wire
  # only, as before, and by the compressor's own limit.
  defp check_decompressed_length(message) do
    with limit when limit != nil <-
           Application.get_env(:grpc, :server_max_receive_message_length),
         %RPCError{} = error <- message_too_large(byte_size(message)) do
      {:error, error}
    else
      _within_limit -> :ok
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

  # A body the codec can't parse is the client's error, not the server's.
  defp decode_transcoded_body(codec, data, req_mod) do
    {:ok, codec.decode(data, req_mod)}
  rescue
    error -> {:error, RPCError.exception(:invalid_argument, Exception.message(error))}
  end

  defp call_with_interceptors(
         res_stream,
         func_name,
         %{server: server, endpoint: endpoint} = stream,
         req
       ) do
    GRPC.Telemetry.server_span(server, endpoint, func_name, stream, fn ->
      last = fn r, s ->
        # no response is rquired for preflight requests
        reply = if stream.is_preflight?, do: [], else: apply(server, func_name, [r, s])

        if res_stream do
          {:ok, stream}
        else
          {:ok, stream, reply}
        end
      end

      next = build_chain(interceptors(endpoint, server), last)

      next.(req, stream)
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
  Set custom trailers, which will be sent in the end.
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
