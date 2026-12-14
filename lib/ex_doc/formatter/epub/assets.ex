defmodule ExDoc.Formatter.EPUB.Assets do
  @moduledoc false

  defmacrop embed_pattern(pattern) do
    ["formatters/epub", pattern]
    |> Path.join()
    |> Path.wildcard()
    |> Enum.map(fn path ->
      Module.put_attribute(__CALLER__.module, :external_resource, path)
      {Path.basename(path), File.read!(path)}
    end)
  end

  defp dist_js(), do: embed_pattern("dist/*.js")
  defp dist_css(), do: embed_pattern("dist/epub-*.css")

  ## Assets

  def dist(proglang), do: dist_js() ++ themed_css(proglang)
  def metainfo, do: embed_pattern("metainfo/*")

  ## Filenames

  def js_filename(), do: dist_js() |> extract_filename!()
  def css_filename(), do: dist_css() |> extract_filename!()

  ## Helpers

  defp themed_css(proglang) do
    for {location, source} <- dist_css() do
      {location, IO.iodata_to_binary([ExDoc.Formatter.theme_css(proglang), source])}
    end
  end

  defp extract_filename!([{location, _}]), do: location
end
