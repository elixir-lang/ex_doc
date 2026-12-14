defmodule ExDoc.Formatter.ConfigTest do
  use ExUnit.Case, async: true

  @project "Elixir"
  @version "1"

  defp build(opts) do
    ExDoc.Formatter.Config.build(@project, @version, opts)
  end

  test "normalizes proglang" do
    assert build([]).proglang == ExDoc.Language.Elixir
    assert build(proglang: :elixir).proglang == ExDoc.Language.Elixir
    assert build(proglang: :erlang).proglang == ExDoc.Language.Erlang
    assert build(proglang: ExDoc.Language.Erlang).proglang == ExDoc.Language.Erlang

    assert_raise ArgumentError, ~r/unknown proglang :unknown/, fn ->
      build(proglang: :unknown)
    end

    assert_raise ArgumentError, ~r/unknown proglang Unknown.Language/, fn ->
      build(proglang: Unknown.Language)
    end

    assert_raise ArgumentError, ~r/unknown proglang "erlang"/, fn ->
      build(proglang: "erlang")
    end
  end

  test "normalizes output" do
    opts_with_output = &[source_beam: "beam_dir", output: &1]

    config = build(opts_with_output.("test/tmp/ex_doc"))
    assert config.output == Path.expand("test/tmp/ex_doc")

    config = build(opts_with_output.("test/tmp/ex_doc/"))
    assert config.output == Path.expand("test/tmp/ex_doc")

    config = build(opts_with_output.("test/tmp/ex_doc//"))
    assert config.output == Path.expand("test/tmp/ex_doc")
  end

  test "normalizes skip_undefined_reference_warnings_on" do
    config = build(skip_undefined_reference_warnings_on: ["Foo", "Bar.baz/0"])

    assert config.skip_undefined_reference_warnings_on.("Foo")
    assert config.skip_undefined_reference_warnings_on.("Bar.baz/0")
    refute config.skip_undefined_reference_warnings_on.("Foo.bar/1")

    config =
      build(skip_undefined_reference_warnings_on: &String.match?(&1, ~r/Foo/))

    assert config.skip_undefined_reference_warnings_on.("Foo")
    refute config.skip_undefined_reference_warnings_on.("Bar.baz/0")
    assert config.skip_undefined_reference_warnings_on.("Foo.bar/1")
  end

  test "normalizes skip_code_autolink_to" do
    config = build(skip_code_autolink_to: ["ConfigTest.Hidden", "ConfigTest.Hidden.foo/1"])

    assert config.skip_code_autolink_to.("ConfigTest.Hidden")
    assert config.skip_code_autolink_to.("ConfigTest.Hidden.foo/1")
    refute config.skip_code_autolink_to.("ConfigTest.Hidden.foo/2")
    refute config.skip_code_autolink_to.("ConfigTest.Hidden.bar/1")
    refute config.skip_code_autolink_to.("ConfigTest.NotHidden")

    config = build(skip_code_autolink_to: &String.match?(&1, ~r/\AConfigTest\.Hidden/))

    assert config.skip_code_autolink_to.("ConfigTest.Hidden")
    assert config.skip_code_autolink_to.("ConfigTest.Hidden.foo/1")
    assert config.skip_code_autolink_to.("ConfigTest.Hidden.foo/2")
    assert config.skip_code_autolink_to.("ConfigTest.Hidden.bar/1")
    refute config.skip_code_autolink_to.("ConfigTest.NotHidden")
  end

  test "normalizes search: defaults to local search" do
    config = build([])

    assert config.search == [
             %{name: "Default", help: "In-browser search", url: "search.html?q="}
           ]
  end

  test "normalizes search: accepts list of maps with name, help, and url" do
    config =
      build(
        search: [
          %{name: "Google", help: "Search using Google", url: "https://google.com/?q="},
          %{name: "Local", help: "Search locally", url: "search.html?q="}
        ]
      )

    assert config.search == [
             %{name: "Google", help: "Search using Google", url: "https://google.com/?q="},
             %{name: "Local", help: "Search locally", url: "search.html?q="}
           ]
  end

  test "normalizes search: accepts list of maps with name, help, and packages" do
    config =
      build(
        search: [
          %{name: "Local", help: "Search locally", packages: [:ex_doc, elixir: "main"]}
        ]
      )

    assert config.search == [
             %{
               name: "Local",
               help: "Search locally",
               url: "https://hexdocs.pm/?packages=ex_doc%3Alatest%2Celixir%3Amain&q="
             }
           ]
  end

  test "normalizes search: defaults url to search.html?q= when not provided" do
    config =
      build(
        search: [
          %{name: "Default", help: "In-browser search"}
        ]
      )

    assert config.search == [
             %{name: "Default", help: "In-browser search", url: "search.html?q="}
           ]
  end

  test "normalizes search: raises on invalid search config" do
    assert_raise ArgumentError, ~r/search must be a list of maps/, fn ->
      build(search: "invalid")
    end

    assert_raise ArgumentError, ~r/search entries must be a map/, fn ->
      build(search: [%{name: "Test"}])
    end

    assert_raise ArgumentError, ~r/search entries must be a map/, fn ->
      build(search: [%{name: "Test", help: "Help", url: 123}])
    end
  end

  describe "normalizes before_closing_*_tag callbacks" do
    defmodule TestModule do
      def test_callback(module, arg1, arg2) do
        "#{module}-#{arg1}-#{arg2}"
      end
    end

    test "normalizes function with arity 1" do
      callback = fn module -> "test-#{module}" end
      config = build(before_closing_head_tag: callback)

      assert config.before_closing_head_tag.(:MyModule) == "test-MyModule"
    end

    test "normalizes MFA tuple" do
      config = build(before_closing_footer_tag: {TestModule, :test_callback, ["arg1", "arg2"]})

      assert config.before_closing_footer_tag.(:MyModule) == "MyModule-arg1-arg2"
    end

    test "normalizes map" do
      callback_map = %{
        MyModule: "<script>module script</script>",
        OtherModule: "<script>other script</script>"
      }

      config = build(before_closing_body_tag: callback_map)

      assert config.before_closing_body_tag.(:MyModule) == "<script>module script</script>"
      assert config.before_closing_body_tag.(:OtherModule) == "<script>other script</script>"
      assert config.before_closing_body_tag.(:UnknownModule) == ""
    end

    test "defaults to empty string function" do
      config = build([])

      assert config.before_closing_head_tag.(:MyModule) == ""
      assert config.before_closing_body_tag.(:MyModule) == ""
      assert config.before_closing_footer_tag.(:MyModule) == ""
    end
  end
end
