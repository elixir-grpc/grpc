defmodule GRPC.Protoc.Generator.Service do
  @moduledoc false

  alias Protobuf.Protoc.Context
  alias Protobuf.Protoc.Generator.Util

  require EEx

  EEx.function_from_file(
    :defp,
    :service_template,
    Path.expand("./templates/service.ex.eex", :code.priv_dir(:grpc_server)),
    [:assigns]
  )

  def generate(%Context{} = ctx, %Google.Protobuf.ServiceDescriptorProto{} = desc) do
    # service can't be nested
    mod_name = Util.mod_name(ctx, [Macro.camelize(desc.name)])
    name = Util.prepend_package_prefix(ctx.package, desc.name)
    methods = Enum.map(desc.method, &generate_service_method(ctx, &1))

    descriptor_fun_body =
      if ctx.gen_descriptors? do
        Util.descriptor_fun_body(desc)
      else
        nil
      end

    {mod_name,
     Util.format(
       service_template(
         module: mod_name,
         service_name: name,
         methods: methods,
         descriptor_fun_body: descriptor_fun_body,
         version: Util.version(),
         gen_stubs?: GRPC.Protoc.CLI.gen_stubs?(ctx),
         module_doc?: false
       )
     )}
  end

  defp generate_service_method(ctx, method) do
    input = service_arg(Util.type_from_type_name(ctx, method.input_type), method.client_streaming)

    output =
      service_arg(Util.type_from_type_name(ctx, method.output_type), method.server_streaming)

    options =
      method.options
      |> opts()
      |> inspect(limit: :infinity)

    {method.name, input, output, options}
  end

  defp service_arg(type, _streaming? = true), do: "stream(#{type})"
  defp service_arg(type, _streaming?), do: type

  defp opts(nil), do: %{}

  defp opts(%Google.Protobuf.MethodOptions{} = options) do
    extensions =
      for {{type, field}, value} <- options.__pb_extensions__, into: %{} do
        {field, %{type: type, value: value}}
      end

    case options.idempotency_level do
      level when level in [:NO_SIDE_EFFECTS, :IDEMPOTENT] ->
        Map.put(extensions, :__idempotency_level__, level)

      _ ->
        extensions
    end
  end
end
