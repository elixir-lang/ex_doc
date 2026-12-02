defmodule ExDoc.LanguageTest do
  use ExUnit.Case, async: true

  import ExUnit.CaptureIO

  defmodule Elixir.ExDoc.Language.TestLangWithCss do
    def css(:html), do: {"html-test_lang-1234.css", "body { color: teal; }"}
    def css(:epub), do: {"epub-test_lang-1234.css", "body { color: teal; }"}
  end

  defmodule Elixir.ExDoc.Language.TestLangNilCss do
    def css(_format), do: nil
  end

  defmodule Elixir.ExDoc.Language.TestLangNoCss do
  end

  describe "get/1" do
    test "returns built-in handlers for :elixir and :erlang" do
      assert ExDoc.Language.get(:elixir) == {:ok, ExDoc.Language.Elixir}
      assert ExDoc.Language.get(:erlang) == {:ok, ExDoc.Language.Erlang}
    end

    test "lazily resolves loaded ExDoc.Language.<CamelizedLanguage> modules" do
      assert ExDoc.Language.get(:test_lang_with_css) == {:ok, ExDoc.Language.TestLangWithCss}
      assert ExDoc.Language.get(:test_lang_no_css) == {:ok, ExDoc.Language.TestLangNoCss}
    end

    test "returns :error for unsupported languages" do
      assert ExDoc.Language.get(:nonexistent_language) == :error
    end
  end

  describe "get/2" do
    test "returns built-in handlers for :elixir and :erlang" do
      assert ExDoc.Language.get(:elixir, SomeModule) == {:ok, ExDoc.Language.Elixir}
      assert ExDoc.Language.get(:erlang, SomeModule) == {:ok, ExDoc.Language.Erlang}
    end

    test "lazily resolves loaded custom language modules without warnings" do
      stderr =
        capture_io(:stderr, fn ->
          assert ExDoc.Language.get(:test_lang_with_css, SomeModule) ==
                   {:ok, ExDoc.Language.TestLangWithCss}
        end)

      assert stderr == ""
    end

    test "warns and returns :error for unsupported languages" do
      stderr =
        capture_io(:stderr, fn ->
          assert ExDoc.Language.get(:nonexistent_language, SomeModule) == :error
        end)

      assert stderr =~
               "skipping module Elixir.SomeModule, reason: unsupported language (nonexistent_language)"
    end
  end

  describe "HTML.Assets CSS resolution" do
    alias ExDoc.Formatter.HTML.Assets

    test "uses built-in stylesheets for :elixir and :erlang" do
      assert Assets.css_filename(:elixir) =~ ~r/^html-elixir-.*\.css$/
      assert Assets.css_filename(:erlang) =~ ~r/^html-erlang-.*\.css$/
    end

    test "uses custom css/1 callback when implemented by language handler" do
      assert Assets.css_filename(:test_lang_with_css) == "html-test_lang-1234.css"

      assert {"html-test_lang-1234.css", "body { color: teal; }"} in Assets.dist(
               :test_lang_with_css
             )
    end

    test "falls back to :elixir CSS when css/1 returns nil, is not defined, or language is unknown" do
      elixir_css = Assets.css_filename(:elixir)

      assert Assets.css_filename(:test_lang_nil_css) == elixir_css
      assert Assets.css_filename(:test_lang_no_css) == elixir_css
      assert Assets.css_filename(:nonexistent_language) == elixir_css
    end
  end

  describe "EPUB.Assets CSS resolution" do
    alias ExDoc.Formatter.EPUB.Assets

    test "uses built-in stylesheets for :elixir and :erlang" do
      assert Assets.css_filename(:elixir) =~ ~r/^epub-elixir-.*\.css$/
      assert Assets.css_filename(:erlang) =~ ~r/^epub-erlang-.*\.css$/
    end

    test "uses custom css/1 callback when implemented by language handler" do
      assert Assets.css_filename(:test_lang_with_css) == "epub-test_lang-1234.css"

      assert {"epub-test_lang-1234.css", "body { color: teal; }"} in Assets.dist(
               :test_lang_with_css
             )
    end

    test "falls back to :elixir CSS when css/1 returns nil, is not defined, or language is unknown" do
      elixir_css = Assets.css_filename(:elixir)

      assert Assets.css_filename(:test_lang_nil_css) == elixir_css
      assert Assets.css_filename(:test_lang_no_css) == elixir_css
      assert Assets.css_filename(:nonexistent_language) == elixir_css
    end
  end
end
