defmodule ExDoc.Formatter.HTMLTest do
  use ExUnit.Case, async: true

  @moduletag :tmp_dir
  import ExUnit.CaptureIO

  defp read_wildcard!(path) do
    [file] = Path.wildcard(path)
    File.read!(file)
  end

  @before_closing_head_tag_content_html "UNIQUE:<dont-escape>&copy;BEFORE-CLOSING-HEAD-TAG-EPUB</dont-escape>"
  @before_closing_body_tag_content_html "UNIQUE:<dont-escape>&copy;BEFORE-CLOSING-BODY-TAG-EPUB</dont-escape>"
  @before_closing_footer_tag_content_html "UNIQUE:<dont-escape>&copy;BEFORE-CLOSING-FOOTER-TAG-EPUB</dont-escape>"

  defp before_closing_head_tag(:html), do: @before_closing_head_tag_content_html
  defp before_closing_body_tag(:html), do: @before_closing_body_tag_content_html
  defp before_closing_footer_tag(:html), do: @before_closing_footer_tag_content_html

  def before_closing_head_tag(:html, name), do: "<meta name=#{name}>"
  def before_closing_body_tag(:html, name), do: "<p>#{name}</p>"
  def before_closing_footer_tag(:html, name), do: "<p>#{name}</p>"

  def generate(config) do
    config = Keyword.put_new(config, :skip_undefined_reference_warnings_on, ["Warnings"])
    source_beam = config[:source_beam] |> List.wrap()
    ExDoc.generate(config[:project], config[:version], source_beam, config)
  end

  def config(%{tmp_dir: tmp_dir} = _context) do
    [
      apps: [:elixir],
      project: "Elixir",
      version: "1.0.1",
      formatters: ["html"],
      assets: %{"test/tmp/html_assets" => "assets"},
      output: tmp_dir <> "/html",
      source_beam: "test/tmp/beam",
      source_url: "https://github.com/elixir-lang/elixir",
      logo: "test/fixtures/elixir.png",
      proglang: ExDoc.Language.Elixir,
      extras: []
    ]
  end

  def config(context, config) when is_map(context) and is_list(config) do
    Keyword.merge(config(context), config)
  end

  test "validates options", context do
    config = config(context, main: "index")

    assert_raise ArgumentError,
                 ~S("main" cannot be set to "index", otherwise it will recursively link to itself),
                 fn -> generate(config) end
  end

  test "allows to set the authors of the document", %{tmp_dir: tmp_dir} = context do
    generate(config(context, authors: ["John Doe", "Jane Doe"], source_beam: "unknown"))
    content_index = File.read!(tmp_dir <> "/html/api-reference.html")

    assert content_index =~ ~r{<meta name="author" content="John Doe, Jane Doe">}
  end

  test "generates in default directory with redirect index.html file",
       %{tmp_dir: tmp_dir} = context do
    generate(config(context))

    assert File.regular?(tmp_dir <> "/html/CompiledWithDocs.html")
    assert File.regular?(tmp_dir <> "/html/CompiledWithDocs.Nested.html")

    assert [_] = Path.wildcard(tmp_dir <> "/html/dist/html-*.js")
    assert [_] = Path.wildcard(tmp_dir <> "/html/dist/html-*.css")

    content = File.read!(tmp_dir <> "/html/index.html")
    assert content =~ ~r{<meta http-equiv="refresh" content="0; url=api-reference.html">}
  end

  test "generates all listing files", %{tmp_dir: tmp_dir} = context do
    generate(config(context))
    "sidebarNodes=" <> content = read_wildcard!(tmp_dir <> "/html/dist/sidebar_items-*.js")

    assert %{
             "modules" => [
               %{"id" => "CallbacksNoDocs"},
               %{"id" => "Common.Nesting.Prefix.B.A"},
               %{"id" => "Common.Nesting.Prefix.B.B.A"},
               %{"id" => "Common.Nesting.Prefix.B.C"},
               %{"id" => "Common.Nesting.Prefix.C"},
               %{"id" => "CompiledWithDocs"},
               %{"id" => "CompiledWithDocs.Nested"},
               %{"id" => "CompiledWithoutDocs"},
               %{"id" => "CustomBehaviourImpl"},
               %{"id" => "CustomBehaviourOne"},
               %{"id" => "CustomBehaviourTwo"},
               %{"id" => "CustomProtocol"},
               %{"id" => "DuplicateHeadings"},
               %{"id" => "OverlappingDefaults"},
               %{"id" => "TypesAndSpecs"},
               %{"id" => "TypesAndSpecs.Sub"},
               %{"id" => "Deprecated"},
               %{"id" => "Warnings"},
               %{"id" => "RandomError"}
             ],
             "tasks" => [
               %{"id" => "Mix.Tasks.TaskWithDocs", "title" => "mix task_with_docs"}
             ]
           } = Jason.decode!(content)
  end

  test "generates the api reference file", %{tmp_dir: tmp_dir} = context do
    generate(config(context))

    content = File.read!(tmp_dir <> "/html/api-reference.html")

    assert content =~ ~r{<a href="https://github.com/elixir-lang/elixir" title="View Source"}
    assert content =~ ~r{<a href="CompiledWithDocs.html" translate="no">CompiledWithDocs</a>}
    assert content =~ ~r{<p>moduledoc</p>}

    assert content =~
             ~r{<a href="CompiledWithDocs.Nested.html" translate="no">CompiledWithDocs.<wbr />Nested</a>}

    assert content =~
             ~r{<a href="Mix.Tasks.TaskWithDocs.html" translate="no">mix task_with_docs</a>}
  end

  test "skips api-reference file", %{tmp_dir: tmp_dir} = context do
    generate(
      config(context,
        api_reference: false,
        source_beam: "unknown",
        extras: ["test/fixtures/README.md"],
        main: "readme"
      )
    )

    refute File.exists?(tmp_dir <> "/html/api-reference.html")
    content = read_wildcard!(tmp_dir <> "/html/dist/sidebar_items-*.js")
    refute content =~ ~r{"id":"api-reference","title":"API Reference"}
  end

  test "does not add noindex to api-reference by default", %{tmp_dir: tmp_dir} = context do
    generate(config(context))

    content = File.read!(tmp_dir <> "/html/api-reference.html")
    refute content =~ ~r{<meta name="robots" content="noindex">}
  end

  test "adds noindex to api-reference when :api_reference_noindex is true",
       %{tmp_dir: tmp_dir} = context do
    generate(config(context, api_reference_noindex: true))

    content = File.read!(tmp_dir <> "/html/api-reference.html")
    assert content =~ ~r{<meta name="robots" content="noindex">}
  end

  test "generates markdown links when markdown formatter is included",
       %{tmp_dir: tmp_dir} = context do
    generate(
      config(context,
        formatters: ["html", "markdown"],
        extras: ["test/fixtures/README.md"]
      )
    )

    api_content = File.read!(tmp_dir <> "/html/api-reference.html")
    assert api_content =~ "View llms.txt"
    assert api_content =~ "Copy Markdown"
    assert api_content =~ ~s{<a href="api-reference.md" title="Copy Markdown}

    extra_content = File.read!(tmp_dir <> "/html/readme.html")
    assert extra_content =~ "View llms.txt"
    assert extra_content =~ "Copy Markdown"
    assert extra_content =~ ~s{<a href="readme.md" title="Copy Markdown}

    module_content = File.read!(tmp_dir <> "/html/CompiledWithDocs.html")
    assert module_content =~ "View llms.txt"
    assert module_content =~ "Copy Markdown"
    assert module_content =~ ~s{<a href="CompiledWithDocs.md" title="Copy Markdown}
  end

  test "groups modules by nesting", %{tmp_dir: tmp_dir} = context do
    config(context)
    |> Keyword.put(:nest_modules_by_prefix, [Common.Nesting.Prefix.B, Common.Nesting.Prefix.B.B])
    |> generate()

    "sidebarNodes=" <> content = read_wildcard!(tmp_dir <> "/html/dist/sidebar_items-*.js")
    assert {:ok, %{"modules" => modules}} = Jason.decode(content)

    assert %{"nested_context" => "Common.Nesting.Prefix.B"} =
             Enum.find(modules, fn %{"id" => id} -> id == "Common.Nesting.Prefix.B.C" end)

    assert %{"nested_context" => "Common.Nesting.Prefix.B.B"} =
             Enum.find(modules, fn %{"id" => id} -> id == "Common.Nesting.Prefix.B.B.A" end)
  end

  test "groups modules by nesting respecting groups", %{tmp_dir: tmp_dir} = context do
    groups = [
      Group1: [
        Common.Nesting.Prefix.B.A,
        Common.Nesting.Prefix.B.C
      ],
      Group2: [
        Common.Nesting.Prefix.B.B.A,
        Common.Nesting.Prefix.C
      ]
    ]

    config(context)
    |> Keyword.put(:nest_modules_by_prefix, [Common.Nesting.Prefix.B, Common.Nesting.Prefix.B.B])
    |> Keyword.put(:groups_for_modules, groups)
    |> generate()

    "sidebarNodes=" <> content = read_wildcard!(tmp_dir <> "/html/dist/sidebar_items-*.js")
    assert {:ok, %{"modules" => modules}} = Jason.decode(content)

    assert %{"Group1" => [_, _], "Group2" => [_, _]} =
             Enum.group_by(modules, &Map.get(&1, "group"))
  end

  test "generates headers for index.html and module pages", %{tmp_dir: tmp_dir} = context do
    generate(config(context, main: "RandomError"))
    content_index = File.read!(tmp_dir <> "/html/index.html")
    content_module = File.read!(tmp_dir <> "/html/RandomError.html")

    # Regular Expressions
    re = %{
      shared: %{
        charset: ~r{<meta charset="utf-8">},
        generator: ~r{<meta name="generator" content="ExDoc v#{ExDoc.version()}">}
      },
      index: %{
        title: ~r{<title>Elixir v1.0.1 — Documentation</title>},
        refresh: ~r{<meta http-equiv="refresh" content="0; url=RandomError.html">}
      },
      module: %{
        title: ~r{<title>RandomError — Elixir v1.0.1</title>},
        viewport: ~r{<meta name="viewport" content="width=device-width, initial-scale=1.0">},
        x_ua: ~r{<meta http-equiv="x-ua-compatible" content="ie=edge">}
      }
    }

    assert content_index =~ re[:shared][:charset]
    assert content_index =~ re[:shared][:generator]
    assert content_index =~ re[:index][:title]
    assert content_index =~ re[:index][:refresh]
    refute content_index =~ re[:module][:title]
    refute content_index =~ re[:module][:viewport]
    refute content_index =~ re[:module][:x_ua]

    assert content_module =~ re[:shared][:charset]
    assert content_module =~ re[:shared][:generator]
    assert content_module =~ re[:module][:title]
    assert content_module =~ re[:module][:viewport]
    assert content_module =~ re[:module][:x_ua]
    refute content_module =~ re[:index][:title]
    refute content_module =~ re[:index][:refresh]
  end

  describe "generates favicon" do
    test "overriding previous entries", %{tmp_dir: tmp_dir} = context do
      File.mkdir_p!(tmp_dir <> "/html/assets")
      File.touch!(tmp_dir <> "/html/assets/favicon.png")

      generate(config(context, favicon: "test/fixtures/elixir.png", source_beam: "unknown"))

      assert File.read!(tmp_dir <> "/html/assets/favicon.png") != ""
    end

    test "fails when favicon is not an allowed format", context do
      config = config(context, favicon: "README.md", source_beam: "unknown")

      assert_raise ArgumentError,
                   "image format not recognized, allowed formats are: .png, .jpg, .svg",
                   fn -> generate(config) end
    end
  end

  describe "generates logo" do
    test "overriding previous entries", %{tmp_dir: tmp_dir} = context do
      File.mkdir_p!(tmp_dir <> "/html/assets")
      File.touch!(tmp_dir <> "/html/assets/logo.png")
      generate(config(context, logo: "test/fixtures/elixir.png", source_beam: "unknown"))
      assert File.read!(tmp_dir <> "/html/assets/logo.png") != ""
    end

    test "fails when logo is not an allowed format", context do
      config = config(context, logo: "README.md", source_beam: "unknown")

      assert_raise ArgumentError,
                   "image format not recognized, allowed formats are: .png, .jpg, .svg",
                   fn -> generate(config) end
    end
  end

  describe "generates assets" do
    test "assets required by the user end up in the right place", %{tmp_dir: tmp_dir} = context do
      File.mkdir_p!("test/tmp/html_assets/hello")
      File.touch!("test/tmp/html_assets/hello/world")

      generate(
        config(context,
          source_beam: "unknown",
          assets: %{"test/tmp/html_assets" => "assets"},
          logo: "test/fixtures/elixir.png"
        )
      )

      assert File.regular?(tmp_dir <> "/html/assets/logo.png")
      assert File.regular?(tmp_dir <> "/html/assets/hello/world")
    after
      File.rm_rf!("test/tmp/html_assets")
    end

    test "symbolic links in the assets should be resolved and copied as actual files",
         %{tmp_dir: tmp_dir} = context do
      File.mkdir_p!("test/tmp/html_assets/hello")
      File.touch!("test/tmp/html_assets/hello/world")
      File.ln_s("world", "test/tmp/html_assets/hello/symlink_world")

      generate(
        config(context,
          source_beam: "unknown",
          assets: %{"test/tmp/html_assets" => "assets"}
        )
      )

      assert File.regular?(tmp_dir <> "/html/assets/hello/world")
      assert File.exists?(tmp_dir <> "/html/assets/hello/symlink_world")
      assert File.read_link(tmp_dir <> "/html/assets/hello/symlink_world") == {:error, :einval}
    after
      File.rm_rf!("test/tmp/html_assets")
    end
  end

  describe "canonical URL" do
    test "is included when canonical options is specified", %{tmp_dir: tmp_dir} = context do
      config =
        config(context,
          source_beam: "unknown",
          extras: ["test/fixtures/README.md"],
          canonical: "https://example.com"
        )

      generate(config)
      content = File.read!(tmp_dir <> "/html/api-reference.html")
      assert content =~ ~r{<link rel="canonical" href="https://example.com/}

      content = File.read!(tmp_dir <> "/html/readme.html")
      assert content =~ ~r{<link rel="canonical" href="https://example.com/}
    end

    test "is not included when canonical is nil", %{tmp_dir: tmp_dir} = context do
      config = config(context, canonical: nil, source_beam: "unknown")
      generate(config)
      content = File.read!(tmp_dir <> "/html/api-reference.html")
      refute content =~ ~r{<link rel="canonical" href="}
    end
  end

  describe "generates redirects" do
    test "redirects are generated based on the configuration", %{tmp_dir: tmp_dir} = context do
      generate(
        config(context,
          source_beam: "unknown",
          extras: ["test/fixtures/LICENSE"],
          redirects: %{
            "/old-license" => "license"
          }
        )
      )

      assert File.read!(tmp_dir <> "/html/old-license.html") =~ """
             <!DOCTYPE html>
             <html>
               <head>
                 <meta charset="utf-8">
                 <title>Elixir v1.0.1 — Documentation</title>
                 <meta http-equiv="refresh" content="0; url=license.html">
             """
    end

    test "redirects accept a list", %{tmp_dir: tmp_dir} = context do
      generate(
        config(context,
          source_beam: "unknown",
          extras: ["test/fixtures/LICENSE"],
          redirects: [
            {"/old-license", "license"}
          ]
        )
      )

      assert File.read!(tmp_dir <> "/html/old-license.html") =~ """
             <!DOCTYPE html>
             <html>
               <head>
                 <meta charset="utf-8">
                 <title>Elixir v1.0.1 — Documentation</title>
                 <meta http-equiv="refresh" content="0; url=license.html">
             """
    end

    test "redirects with anchors", %{tmp_dir: tmp_dir} = context do
      generate(
        config(context,
          source_beam: "unknown",
          extras: ["test/fixtures/LICENSE"],
          redirects: %{
            "/old-license" => "license#some-section"
          }
        )
      )

      assert File.read!(tmp_dir <> "/html/old-license.html") =~ """
             <!DOCTYPE html>
             <html>
               <head>
                 <meta charset="utf-8">
                 <title>Elixir v1.0.1 — Documentation</title>
                 <meta http-equiv="refresh" content="0; url=license.html#some-section">
             """
    end
  end

  describe "generates extras" do
    @extras [
      "test/fixtures/LICENSE",
      "test/fixtures/PlainText.txt",
      "test/fixtures/PlainTextFiles.md",
      "test/fixtures/README.md",
      "test/fixtures/LivebookFile.livemd",
      "test/fixtures/cheatsheets.cheatmd"
    ]

    test "includes source `.livemd` files", %{tmp_dir: tmp_dir} = context do
      generate(config(context, extras: @extras, source_beam: "unknown"))

      refute File.exists?(tmp_dir <> "/html/LICENSE")
      refute File.exists?(tmp_dir <> "/html/license")
      refute File.exists?(tmp_dir <> "/html/PlainText.txt")
      refute File.exists?(tmp_dir <> "/html/plaintext.txt")
      refute File.exists?(tmp_dir <> "/html/PlainTextFiles.md")
      refute File.exists?(tmp_dir <> "/html/plaintextfiles.md")
      refute File.exists?(tmp_dir <> "/html/README.md")
      refute File.exists?(tmp_dir <> "/html/readme.md")

      assert File.read!("test/fixtures/LivebookFile.livemd") ==
               File.read!(tmp_dir <> "/html/livebookfile.livemd")
    end

    for source <- ["guides/notebook.md", "guides/notebook.livemd"] do
      test "exports the Livebook input when :source points to #{source}",
           %{tmp_dir: tmp_dir} = context do
        input = "test/fixtures/LivebookFile.livemd"
        source = unquote(source)

        generate(
          config(context,
            source_beam: "unknown",
            source_url: "https://github.com/example/project",
            extras: [{input, filename: "notebook", source: source}]
          )
        )

        assert File.read!(tmp_dir <> "/html/notebook.livemd") == File.read!(input)
        assert File.read!(tmp_dir <> "/html/notebook.html") =~ "/blob/main/#{source}#L1"
      end
    end

    test "does not export a Markdown extra as Livebook based on its :source",
         %{tmp_dir: tmp_dir} = context do
      generate(
        config(context,
          source_beam: "unknown",
          extras: [{"test/fixtures/README.md", source: "test/fixtures/LivebookFile.livemd"}]
        )
      )

      assert File.regular?(tmp_dir <> "/html/readme.html")
      refute File.exists?(tmp_dir <> "/html/readme.livemd")
    end

    test "removes generated Livebook files when their extras are removed",
         %{tmp_dir: tmp_dir} = context do
      generate(config(context, source_beam: "unknown", extras: @extras))
      assert File.regular?(tmp_dir <> "/html/livebookfile.livemd")

      generate(config(context, source_beam: "unknown"))
      refute File.exists?(tmp_dir <> "/html/livebookfile.livemd")
    end

    test "generates sidebarNodes (even without modules)", %{tmp_dir: tmp_dir} = context do
      generate(config(context, source_beam: "unknown", extras: @extras))
      "sidebarNodes=" <> content = read_wildcard!(tmp_dir <> "/html/dist/sidebar_items-*.js")

      assert [
               %{"id" => "api-reference"},
               %{"id" => "license"},
               %{"id" => "plaintext"},
               %{"id" => "plaintextfiles"},
               %{
                 "id" => "readme",
                 "headers" => [
                   %{"anchor" => "heading-without-content", "id" => "Heading without content"},
                   %{"anchor" => "header-sample", "id" => "Header sample"},
                   %{"anchor" => "more-than", "id" => "more > than"}
                 ]
               },
               %{"id" => "livebookfile"},
               %{"id" => "cheatsheets"}
             ] = Jason.decode!(content)["extras"]
    end

    test "with autolinks", %{tmp_dir: tmp_dir} = context do
      config =
        config(context,
          extras: [
            "test/fixtures/README.md",
            "test/fixtures/LivebookFile.livemd",
            "test/fixtures/cheatsheets.cheatmd"
          ]
        )

      generate(config)

      # Markdown extras render with autolinks
      content = File.read!(tmp_dir <> "/html/readme.html")
      assert content =~ ~r{<a href="RandomError.html"><code(\sclass="inline")?>RandomError</code>}

      # Livebook extras show Livebook badge
      content = File.read!(tmp_dir <> "/html/livebookfile.html")

      assert content =~
               ~s{<img src="https://livebook.dev/badge/v1/blue.svg" alt="Run in Livebook" width="150" />}

      # Cheatmd extras use section wrappers for headers
      content = File.read!(tmp_dir <> "/html/cheatsheets.html")
      assert content =~ ~s{<section class="h2"><h2 id="getting-started" class="section-heading">}
      assert content =~ ~s{<section class="h3"><h3 id="hello-world" class="section-heading">}
    end

    test "supports settext headers while discarding links on header",
         %{tmp_dir: tmp_dir} = context do
      generate(
        config(context,
          source_beam: "unknown",
          extras: ["test/fixtures/ExtraPageWithSettextHeader.md"]
        )
      )

      "sidebarNodes=" <> content = read_wildcard!(tmp_dir <> "/html/dist/sidebar_items-*.js")

      assert [
               %{"id" => "api-reference"},
               %{
                 "id" => "extrapagewithsettextheader",
                 "title" => "Extra Page Title",
                 "headers" => [
                   %{"anchor" => "section-one", "id" => "Section One"},
                   %{"anchor" => "section-two", "id" => "Section Two"}
                 ]
               }
             ] = Jason.decode!(content)["extras"]
    end

    test "includes links to the previous/next page if applicable",
         %{tmp_dir: tmp_dir} = context do
      generate(
        config(context,
          source_beam: "unknown",
          extras: [
            "test/fixtures/ExtraPage.md",
            "test/fixtures/LICENSE",
            "test/fixtures/README.md"
          ]
        )
      )

      # We have three extras: Extra Page, LICENSE and README
      content_first = File.read!(tmp_dir <> "/html/extrapage.html")

      refute content_first =~ ~r{Previous Page}

      assert content_first =~
               ~r{<a href="license.html" class="bottom-actions-button" rel="next">\s*<span class="subheader">\s*Next Page →\s*</span>\s*<span class="title">\s*LICENSE\s*</span>\s*</a>}

      content_middle = File.read!(tmp_dir <> "/html/license.html")

      assert content_middle =~
               ~r{<a href="extrapage.html" class="bottom-actions-button" rel="prev">\s*<span class="subheader">\s*← Previous Page\s*</span>\s*<span class="title">\s*Extra Page Title\s*</span>\s*</a>}

      assert content_middle =~
               ~r{<a href="readme.html" class="bottom-actions-button" rel="next">\s*<span class="subheader">\s*Next Page →\s*</span>\s*<span class="title">\s*README\s*</span>\s*</a>}

      content_last = File.read!(tmp_dir <> "/html/readme.html")

      assert content_last =~
               ~r{<a href="license.html" class="bottom-actions-button" rel="prev">\s*<span class="subheader">\s*← Previous Page\s*</span>\s*<span class="title">\s*LICENSE\s*</span>\s*</a>}

      refute content_last =~ ~r{Next Page}
    end
  end

  describe "before_closing_*_tags" do
    test "generates tags correctly", %{tmp_dir: tmp_dir} = context do
      generate(
        config(context,
          before_closing_head_tag: &before_closing_head_tag/1,
          before_closing_body_tag: &before_closing_body_tag/1,
          before_closing_footer_tag: &before_closing_footer_tag/1,
          extras: ["test/fixtures/README.md"]
        )
      )

      content = File.read!(tmp_dir <> "/html/api-reference.html")
      assert content =~ ~r[#{@before_closing_head_tag_content_html}\s*</head>]
      assert content =~ ~r[#{@before_closing_body_tag_content_html}\s*</body>]
      assert content =~ ~r[#{@before_closing_footer_tag_content_html}\s*</footer>]

      content = File.read!(tmp_dir <> "/html/readme.html")
      assert content =~ ~r[#{@before_closing_head_tag_content_html}\s*</head>]
      assert content =~ ~r[#{@before_closing_body_tag_content_html}\s*</body>]
      assert content =~ ~r[#{@before_closing_footer_tag_content_html}\s*</footer>]
    end
  end

  test "stores generated content in .build", %{tmp_dir: tmp_dir} = context do
    config =
      config(context, extras: ["test/fixtures/README.md"], logo: "test/fixtures/elixir.png")

    generate(config)

    # Verify necessary files in .build
    content = File.read!(tmp_dir <> "/html/.build")
    assert content =~ ~r(^readme\.html$)m
    assert content =~ ~r(^api-reference\.html$)m
    assert content =~ ~r(^dist/sidebar_items-[\w]{8}\.js$)m
    assert content =~ ~r(^dist/html-[\w]{8}\.js$)m
    assert content =~ ~r(^dist/html-[\w]{8}\.css$)m
    assert content =~ ~r(^assets/logo\.png$)m
    assert content =~ ~r(^index\.html$)m
    assert content =~ ~r(^404\.html$)m

    # Verify the files listed in .build actually exist
    files =
      content
      |> String.split("\n", trim: true)
      |> Enum.map(&Path.join(tmp_dir <> "/html", &1))

    for file <- files do
      assert File.exists?(file)
    end
  end
end

defmodule ExDoc.Formatter.HTML.WarningsTest do
  use ExUnit.Case, async: false

  @moduletag :tmp_dir
  import ExUnit.CaptureIO

  test "when generating an index.html file with an invalid redirect",
       %{tmp_dir: tmp_dir} = context do
    output =
      capture_io(:stderr, fn ->
        result =
          ExDoc.Formatter.HTMLTest.generate(
            ExDoc.Formatter.HTMLTest.config(context, main: "Randomerror")
          )

        assert [%{warned?: true}] = result
      end)

    assert output =~
             ~r"warning:(\e\[0m)? .*index.html redirects to Randomerror.html, which does not exist\n"

    assert File.regular?(tmp_dir <> "/html/index.html")
    assert File.regular?(tmp_dir <> "/html/RandomError.html")
  end

  test "when there are undefined references", context do
    out =
      capture_io(:stderr, fn ->
        result =
          ExDoc.Formatter.HTMLTest.generate(
            ExDoc.Formatter.HTMLTest.config(context, skip_undefined_reference_warnings_on: [])
          )

        assert [%{warned?: true}] = result
      end)

    assert out =~
             ~s|documentation references function "Warnings.bar/0" but it is undefined or private|

    # TODO: remove check when we require Elixir v1.16
    if Version.match?(System.version(), ">= 1.16.0-rc") do
      assert out =~ ~s|moduledoc `Warnings.bar/0`|
      assert out =~ ~s|typedoc `Warnings.bar/0`|
      assert out =~ ~s|doc callback `Warnings.bar/0`|
      assert out =~ ~s|doc `Warnings.bar/0`|
    end
  end
end
