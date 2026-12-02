defmodule ExDoc.ConfigTest do
  use ExUnit.Case, async: true

  defp build(opts) do
    ExDoc.Config.build(opts)
  end

  test "normalizes filter_modules" do
    config = build(filter_modules: "^Elixir\\.Foo")
    assert config.filter_modules.(Foo, %{})
    refute config.filter_modules.(Bar, %{})

    config = build(filter_modules: ~r/^Elixir.Foo/)
    assert config.filter_modules.(Foo, %{})
    refute config.filter_modules.(Bar, %{})

    config = build(filter_modules: fn _mod, m -> m[:works] end)
    assert config.filter_modules.(Foo, %{works: true})
    refute config.filter_modules.(Foo, %{works: false})
  end

  test "normalizes source_url_pattern: from a function" do
    config = build(source_url_pattern: fn path, line -> "#{path}-fun-#{line}" end)
    assert config.source_url_pattern.("foo.ex", 123) == "foo.ex-fun-123"
  end

  test "normalizes source_url_pattern: from nil" do
    config = build(source_url_pattern: nil)
    assert config.source_url_pattern.("foo.ex", 123) == nil
  end

  test "normalizes source_url_pattern: from a static string" do
    config = build(source_url_pattern: "static")
    assert config.source_url_pattern.("foo.ex", 123) == "static"
  end

  test "normalizes source_url_pattern: from a %{path} only string" do
    config = build(source_url_pattern: "file:%{path}")
    assert config.source_url_pattern.("foo.ex", 123) == "file:foo.ex"

    config = build(source_url_pattern: "%{path}:file")
    assert config.source_url_pattern.("foo.ex", 123) == "foo.ex:file"

    config = build(source_url_pattern: "-%{path}-")
    assert config.source_url_pattern.("foo.ex", 123) == "-foo.ex-"
  end

  test "normalizes source_url_pattern: from a %{line} only string" do
    config = build(source_url_pattern: "line:%{line}")
    assert config.source_url_pattern.("foo.ex", 123) == "line:123"

    config = build(source_url_pattern: "%{line}:line")
    assert config.source_url_pattern.("foo.ex", 123) == "123:line"

    config = build(source_url_pattern: "-%{line}-")
    assert config.source_url_pattern.("foo.ex", 123) == "-123-"
  end

  test "normalizes source_url_pattern: from a %{path} and %{line} string" do
    config = build(source_url_pattern: "a%{path}b%{line}c")
    assert config.source_url_pattern.("foo.ex", 123) == "afoo.exb123c"

    config = build(source_url_pattern: "a%{line}b%{path}c")
    assert config.source_url_pattern.("foo.ex", 123) == "a123bfoo.exc"
  end

  test "groups_for_docs" do
    config =
      build(groups_for_docs: [Foo: &(&1[:section] == "foo"), Bar: &(&1[:section] == "bar")])

    assert config.group_for_doc.(section: "foo") == "Foo"
    assert config.group_for_doc.(section: "bar") == "Bar"
    assert config.group_for_doc.(section: "baz") == nil
    assert config.docs_groups == ~w(Foo Bar)
  end

  test "groups_for_modules" do
    # Using real applications, since we load them to extract the corresponding list of modules
    stdlib = :stdlib
    kernel = :kernel
    custom_group = :custom_group

    groups_for_modules = fn config, key ->
      List.keyfind(config.groups_for_modules, to_string(key), 0)
    end

    # Single app, no custom grouping
    config = build(apps: [stdlib])
    assert groups_for_modules.(config, stdlib) == nil
    assert groups_for_modules.(config, custom_group) == nil

    # Single app, custom grouping
    config = build(apps: [stdlib], groups_for_modules: [{"custom_group", ["module_1"]}])
    assert groups_for_modules.(config, stdlib) == nil
    assert groups_for_modules.(config, custom_group) == {"custom_group", ["module_1"]}

    # Multiple apps, no custom grouping
    config = build(apps: [stdlib, kernel])
    stdlib_groups = groups_for_modules.(config, stdlib)
    kernel_groups = groups_for_modules.(config, kernel)
    assert match?({"stdlib", _}, stdlib_groups)
    assert match?({"kernel", _}, kernel_groups)
    {"stdlib", stdlib_modules} = stdlib_groups
    {"kernel", kernel_modules} = kernel_groups
    assert Enum.member?(stdlib_modules, :gen_server)
    assert Enum.member?(kernel_modules, :file)

    # Multiple apps, custom grouping
    config = build(apps: [stdlib, kernel], groups_for_modules: [{"custom_group", ["module_1"]}])
    assert groups_for_modules.(config, stdlib) == nil
    assert groups_for_modules.(config, kernel) == nil
    assert groups_for_modules.(config, custom_group) == {"custom_group", ["module_1"]}
  end

  describe "module matching" do
    test "by atom names" do
      patterns = [
        Group: [MyApp.SomeModule, :lists]
      ]

      assert ExDoc.Config.match_module(patterns, MyApp.SomeModule, "MyApp.SomeModule", %{}) ==
               :Group

      assert ExDoc.Config.match_module(patterns, :lists, ":lists", %{}) == :Group

      assert ExDoc.Config.match_module(
               patterns,
               MyApp.SomeOtherModule,
               "MyApp.SomeOtherModule",
               %{}
             ) ==
               nil
    end

    test "by string names" do
      patterns = [
        Group: ["MyApp.SomeModule", ":lists"]
      ]

      assert ExDoc.Config.match_module(patterns, MyApp.SomeModule, "MyApp.SomeModule", %{}) ==
               :Group

      assert ExDoc.Config.match_module(patterns, :lists, ":lists", %{}) == :Group

      assert ExDoc.Config.match_module(
               patterns,
               MyApp.SomeOtherModule,
               "MyApp.SomeOtherModule",
               %{}
             ) ==
               nil
    end

    test "by regular expressions" do
      patterns = [
        Group: ~r/MyApp\..?/
      ]

      assert ExDoc.Config.match_module(patterns, MyApp.SomeModule, "MyApp.SomeModule", %{}) ==
               :Group

      assert ExDoc.Config.match_module(
               patterns,
               MyApp.SomeOtherModule,
               "MyApp.SomeOtherModule",
               %{}
             ) ==
               :Group

      assert ExDoc.Config.match_module(
               patterns,
               MyAppWeb.SomeOtherModule,
               "MyAppWeb.SomeOtherModule",
               %{}
             ) ==
               nil
    end
  end

  describe "extras matching" do
    test "by string names" do
      patterns = [Group: ["docs/handling/testing.md"]]

      assert ExDoc.Config.match_extra(patterns, "docs/handling/testing.md") == :Group
      refute ExDoc.Config.match_extra(patterns, "docs/handling/setup.md")
    end

    test "by regular expressions" do
      patterns = [Group: ~r/docs\/handling?/]

      assert ExDoc.Config.match_extra(patterns, "docs/handling/testing.md") == :Group
      assert ExDoc.Config.match_extra(patterns, "docs/handling/setup.md") == :Group
      refute ExDoc.Config.match_extra(patterns, "docs/introduction.md")
    end

    test "for extras with a url" do
      patterns = [Group: ~r/elixir/i]

      assert ExDoc.Config.match_extra(patterns, "https://elixir-lang.org") == :Group
      refute ExDoc.Config.match_extra(patterns, "https://example.com")
    end
  end

  describe "proglang normalization" do
    defmodule Elixir.ExDoc.Language.ConfigTestLang do
    end

    test "accepts :elixir, :erlang, and their string equivalents" do
      assert build(proglang: :elixir).proglang == :elixir
      assert build(proglang: "elixir").proglang == :elixir
      assert build(proglang: :erlang).proglang == :erlang
      assert build(proglang: "erlang").proglang == :erlang
    end

    test "accepts a custom language with a loaded ExDoc.Language handler" do
      assert build(proglang: :config_test_lang).proglang == :config_test_lang
      assert build(proglang: "config_test_lang").proglang == :config_test_lang
    end

    test "raises on unsupported proglang" do
      assert_raise ArgumentError, ":unsupported_lang is not supported", fn ->
        build(proglang: :unsupported_lang)
      end

      assert_raise ArgumentError, ":unsupported_lang is not supported", fn ->
        build(proglang: "unsupported_lang")
      end
    end
  end
end
