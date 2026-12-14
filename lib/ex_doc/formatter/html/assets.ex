defmodule ExDoc.Formatter.HTML.Assets do
  @moduledoc false

  defmacrop embed_pattern(pattern) do
    ["formatters/html", pattern]
    |> Path.join()
    |> Path.wildcard()
    |> Enum.map(fn path ->
      Module.put_attribute(__CALLER__.module, :external_resource, path)
      {Path.basename(path), File.read!(path)}
    end)
  end

  defp dist_js(), do: embed_pattern("dist/html-*.js")
  defp dist_inline_js(), do: embed_pattern("dist/inline_html-*.js")
  defp dist_css(), do: embed_pattern("dist/html-*.css")
  defp dist_license(), do: embed_pattern("dist/*.LICENSE.txt")

  ## Assets

  def dist(proglang), do: dist_js() ++ themed_css(proglang) ++ dist_license()
  def fonts, do: embed_pattern("dist/*.woff2")

  ## Sources

  def inline_js_source(), do: dist_inline_js() |> extract_source!()

  ## Filenames

  def js_filename(), do: dist_js() |> extract_filename!()
  def css_filename(), do: dist_css() |> extract_filename!()

  ## Helpers

  @doc """
  Some assets are generated automatically, so we find the revision at runtime.
  """
  def rev(output, pattern) do
    output = Path.expand(output)

    matches =
      output
      |> Path.join(pattern)
      |> Path.wildcard()

    case matches do
      [] -> raise("could not find matching #{output}/#{pattern}")
      [asset | _] -> Path.relative_to(asset, output)
    end
  end

  defp themed_css(proglang) do
    for {location, source} <- dist_css() do
      {location, IO.iodata_to_binary([ExDoc.Formatter.theme_css(proglang), source])}
    end
  end

  defp extract_filename!([{location, _}]), do: location
  defp extract_source!([{_, source}]), do: source
end
