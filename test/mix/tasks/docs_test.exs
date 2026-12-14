Mix.start()
Mix.shell(Mix.Shell.Process)

defmodule Mix.Tasks.DocsTest do
  # Cannot run concurrently due to Mix compile/deps calls
  use ExUnit.Case, async: false

  import ExUnit.CaptureIO

  @moduletag :tmp_dir

  def run(context, args, opts, generator \\ &mock_generator/4) do
    opts = Keyword.put_new(opts, :output, context[:tmp_dir])
    Mix.Tasks.Docs.run(args, opts, generator)
  end

  defp mock_generator(project, version, source_beam, options) do
    formatter = options |> Keyword.get(:formatters, ["html"]) |> hd()

    [
      %{
        entrypoint: {project, version, source_beam, options},
        warned?: false,
        formatter: Module.concat(ExDoc.Formatter, String.upcase(formatter))
      }
    ]
  end

  def run_with_io(context, args, opts, generator)
      when is_list(args) and is_list(opts) and is_function(generator, 4) do
    opts = Keyword.put_new(opts, :output, context[:tmp_dir])

    with_io(fn ->
      run(context, args, opts, generator)
    end)
  end

  test "inflects values from app and version", context do
    assert [
             {"ex_doc", "0.1.0", _,
              [
                formatters: ["html", "markdown", "epub"],
                deps: _,
                apps: _
              ]}
           ] = run(context, [], app: :ex_doc, version: "0.1.0")
  end

  test "accepts multiple formatters from CLI", context do
    assert [
             {"ex_doc", "0.1.0", _,
              [
                formatters: ["html", "epub"],
                deps: _,
                apps: _
              ]}
           ] = run(context, ["-f", "html", "-f", "epub"], app: :ex_doc, version: "0.1.0")
  end

  test "accepts multiple formatters from config", context do
    assert [
             {"ex_doc", "0.1.0", _,
              [
                formatters: ["html", "epub"],
                deps: _,
                apps: _
              ]}
           ] =
             run(context, [],
               app: :ex_doc,
               version: "0.1.0",
               docs: [formatters: ["html", "epub"]]
             )
  end

  test "uses the given name", context do
    assert [
             {"ExDoc", "0.1.0", _,
              [
                formatters: _,
                deps: _,
                apps: _
              ]}
           ] = run(context, [], app: :ex_doc, version: "0.1.0", name: "ExDoc")
  end

  test "accepts modules in :main", context do
    assert [
             {"ex_doc", "dev", _,
              [
                formatters: _,
                deps: _,
                main: "Sample",
                apps: _
              ]}
           ] = run(context, [], app: :ex_doc, docs: [main: Sample])
  end

  test "accepts files in :main", context do
    assert [
             {"ex_doc", "dev", _,
              [
                formatters: _,
                deps: _,
                apps: _,
                main: "another"
              ]}
           ] = run(context, [], app: :ex_doc, docs: [main: "another"])
  end

  test "accepts output in :output", %{tmp_dir: tmp_dir} = context do
    assert [
             {"ex_doc", "dev", _,
              [
                formatters: _,
                deps: _,
                apps: _,
                output: output
              ]}
           ] = run(context, [], app: :ex_doc, docs: [output: tmp_dir <> "/hello"])

    assert output == "#{tmp_dir}/hello"
  end

  test "parses output with lower preference than options", %{tmp_dir: tmp_dir} = context do
    output = tmp_dir <> "/world"

    assert [
             {"ex_doc", "dev", _,
              [
                formatters: _,
                deps: _,
                apps: _,
                output: result_output
              ]}
           ] = run(context, ["-o", "#{output}"], app: :ex_doc, docs: [output: output])

    assert result_output == "#{tmp_dir}/world"
  end

  test "includes dependencies", context do
    assert [
             {"ex_doc", "dev", _,
              [
                formatters: _,
                deps: deps,
                apps: _
              ]}
           ] = run(context, [], app: :ex_doc, docs: [])

    assert List.keyfind(deps, :earmark_parser, 0) ==
             {:earmark_parser,
              "https://earmark-parser.hexdocs.pm/#{Application.spec(:earmark_parser, :vsn)}/"}
  end

  test "allows custom dependency paths", context do
    assert [
             {"ex_doc", "dev", _,
              [
                formatters: _,
                deps: deps,
                apps: _
              ]}
           ] = run(context, [], app: :ex_doc, docs: [deps: [earmark_parser: "foo"]])

    assert List.keyfind(deps, :earmark_parser, 0) ==
             {:earmark_parser, "foo"}
  end

  test "includes private dependency URLs from cached deps", context do
    deps_transform = fn updates ->
      fn deps ->
        Enum.map(deps, fn %Mix.Dep{app: app, opts: opts} = dep ->
          case updates[app] do
            {scm, extra} -> %{dep | scm: scm, opts: Keyword.merge(opts, extra)}
            nil -> dep
          end
        end)
      end
    end

    private_deps =
      deps_transform.(%{
        earmark_parser: {Hex.SCM, hex: "private_parser", repo: "hexpm:my-org"},
        makeup: {Hex.SCM, hex: "private-makeup", repo: "hexpm:my-org"}
      })

    assert [{_, _, _, options}] =
             run(context, [], app: :ex_doc, deps_transform: private_deps)

    assert options[:deps][:earmark_parser] ==
             "https://my-org.hexorgs.pm/private_parser/#{Application.spec(:earmark_parser, :vsn)}/"

    assert options[:deps][:makeup] ==
             "https://my-org.hexorgs.pm/private-makeup/#{Application.spec(:makeup, :vsn)}/"

    refute Keyword.has_key?(options[:deps], :missing_docs_app)

    assert [{_, _, _, options}] =
             run(context, [],
               app: :ex_doc,
               deps_transform: private_deps,
               docs: [deps: [earmark_parser: "foo", missing_docs_app: "bar"]]
             )

    assert options[:deps][:earmark_parser] == "foo"
    refute Keyword.has_key?(options[:deps], :missing_docs_app)

    for update <- [
          {Hex.SCM, hex: "private_parser", repo: "hexpm"},
          {Hex.SCM, hex: "private_parser", repo: "custom-repo"},
          {Hex.SCM, hex: "private_parser", repo: "hexpm:"},
          {Hex.SCM, hex: "private_parser", repo: nil},
          {Mix.SCM.Git, hex: "private_parser", repo: "hexpm:my-org"}
        ] do
      assert [{_, _, _, options}] =
               run(context, [],
                 app: :ex_doc,
                 deps_transform: deps_transform.(%{earmark_parser: update})
               )

      assert options[:deps][:earmark_parser] ==
               "https://earmark-parser.hexdocs.pm/#{Application.spec(:earmark_parser, :vsn)}/"
    end
  end

  test "accepts lazy docs", context do
    assert [
             {"ex_doc", "dev", _,
              [
                formatters: _,
                deps: _,
                apps: _,
                main: "another"
              ]}
           ] = run(context, [], app: :ex_doc, docs: fn -> [main: "another"] end)
  end

  test "accepts options from root", context do
    assert [
             {"ExDoc", "1.2.3-dev", _,
              [
                formatters: _,
                deps: _,
                apps: _,
                description: "it does wonderful things",
                homepage_url: "https://elixir-lang.org",
                source_url: "https://github.com/elixir-lang/ex_doc"
              ]}
           ] =
             run(context, [],
               app: :ex_doc,
               name: "ExDoc",
               source_url: "https://github.com/elixir-lang/ex_doc",
               homepage_url: "https://elixir-lang.org",
               version: "1.2.3-dev",
               proglang: :elixir,
               description: "it does wonderful things"
             )

    assert [{"ex_doc", "dev", _, _}] = run(context, [], app: :ex_doc)
  end

  test "project source options override individual docs options", context do
    docs = fn -> [source_url: "nested", source_ref: "old", source_directory: "apps/demo"] end

    root = [
      app: :ex_doc,
      source_url: "https://github.com/acme/demo",
      source_ref: "v1",
      docs: docs
    ]

    assert [{_, _, _, opts}] = run(context, [], root)
    assert opts[:source_url] == root[:source_url]
    assert opts[:source_ref] == "v1"
    assert opts[:source_directory] == "apps/demo"

    assert [{_, _, _, opts}] =
             run(context, [],
               app: :ex_doc,
               source_directory: "apps/new",
               source_url_pattern: "custom/%{path}",
               docs: [source_ref: "v2", source_url_pattern: "nested"]
             )

    assert opts[:source_url_pattern] == "custom/%{path}"
    assert opts[:source_directory] == "apps/new"
    assert opts[:source_ref] == "v2"

    assert [{_, _, _, opts}] = run(context, [], app: :ex_doc, source_url: nil, docs: docs)
    assert opts[:source_url] == "nested"
  end

  test "supports umbrella project", context do
    Mix.Project.in_project(:umbrella, "test/fixtures/umbrella", fn _mod ->
      assert [
               {"umbrella", "dev", _,
                [
                  formatters: _,
                  deps: _,
                  apps: [:bar, :foo]
                ]}
             ] = run(context, [], app: :umbrella, apps_path: "apps/", docs: [])
    end)
  end

  test "supports umbrella project with ignore_apps", context do
    Mix.Project.in_project(:umbrella, "test/fixtures/umbrella", fn _mod ->
      assert [
               {"umbrella", "dev", _,
                [
                  formatters: _,
                  deps: _,
                  apps: [:bar],
                  ignore_apps: [:foo]
                ]}
             ] = run(context, [], app: :umbrella, apps_path: "apps/", docs: [ignore_apps: [:foo]])
    end)
  end

  test "accepts warnings_as_errors in :warnings_as_errors", context do
    assert [
             {"ex_doc", "dev", _,
              [
                formatters: ["html", "markdown", "epub"],
                deps: _,
                apps: [:ex_doc],
                warnings_as_errors: false
              ]}
           ] = run(context, [], app: :ex_doc, docs: [warnings_as_errors: false])
  end

  test "parses --proglang", context do
    assert [{_, _, _, opts}] = run(context, ["--proglang", "erlang"], app: :ex_doc)
    assert opts[:proglang] == :erlang

    assert [{_, _, _, opts}] =
             run(context, ["--proglang", "ExDoc.Language.Erlang"], app: :ex_doc)

    assert opts[:proglang] == ExDoc.Language.Erlang

    assert [{_, _, _, opts}] =
             run(context, ["--proglang", "Elixir.ExDoc.Language.Erlang"], app: :ex_doc)

    assert opts[:proglang] == ExDoc.Language.Erlang

    assert [{_, _, _, opts}] =
             run(context, ["--proglang", "elixir"], app: :ex_doc, docs: [proglang: :erlang])

    assert opts[:proglang] == :elixir
  end
end
