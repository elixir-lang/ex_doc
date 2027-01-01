defmodule ExDoc.Language do
  @moduledoc false

  @typedoc """
  The map has the following keys:

    * `:module` - the module

    * `:default_groups` - the default groups used by this module

    * `:docs` - the docs chunk

    * `:language` - the language callback

    * `:id` - module page name

    * `:title` - module display title

    * `:type` - module type

    * `:source_line` - the line where the module code is located, defmodule in Elixir, or -module in Erlang

    * `:source_file` - the source file the module code is located, defmodule in Elixir, or -module in Erlang

    * `:source_basedir` - the absolute directory where the Elixir/Erlang compiler was run.

    * `:nesting_info` - a `{nested_title, nested_context}` tuple or `nil`.
      For example, `"A.B.C"` becomes `{"C", "A.B."}`.

    * `:private` - a map with language-specific data
  """
  @type module_data() :: %{
          module: module(),
          default_groups: [binary()],
          docs: tuple(),
          language: module(),
          id: String.t(),
          title: String.t(),
          type: atom() | nil,
          source_basedir: String.t(),
          source_file: String.t() | nil,
          source_line: non_neg_integer(),
          nesting_info: {String.t(), String.t()} | nil,
          private: map()
        }

  @doc """
  Returns a map with module information.
  """
  @callback module_data(module(), tuple(), ExDoc.Config.t()) :: module_data() | false

  @doc """
  Returns a map with documentation information about a given node or `false`.

  The map has the following keys:

    * `:id_key` - the key used to namespace this entry

    * `:default_group` - the default group this definition falls under

    * `:doc_fallback` - if set, a 0-arity function that returns DocAST which
       will be used as fallback to empty docs on the function node

    * `:extra_annotations` - additional annotations

    * `:signature` - the function signature

    * `:source_file` - the source file where the code in located

    * `:source_line` - the line where the code is located, def/defp in Elixir, foo(...) in Erlang

    * `:specs` - a list of specs that will be later formatted by `c:typespec/2`

    * `:type` - the type of the doc (`:function`, `:macro`, `:type`, etc)

  """
  @callback doc_data(entry :: tuple(), module_data()) ::
              %{
                id_key: binary(),
                default_group: binary(),
                doc_fallback: (-> ExDoc.DocAST.t()),
                extra_annotations: [String.t()],
                signature: [binary()],
                source_file: String.t() | nil,
                source_line: non_neg_integer() | nil,
                specs: [ExDoc.DocNode.spec_ast()],
                type: atom()
              }
              | false

  @doc """
  Autolinks docs.
  """
  @callback autolink_doc(doc :: ExDoc.DocAST.t(), config :: ExDoc.Autolink.t()) ::
              ExDoc.DocAST.t()

  @doc """
  Autolinks deprecation messages.
  """
  @callback autolink_deprecated(message :: String.t(), config :: ExDoc.Autolink.t()) :: iodata()

  @doc """
  Autolinks typespecs.
  """
  @callback autolink_spec(spec :: term(), config :: ExDoc.Autolink.t()) :: iodata()

  @doc """
  Formats typespecs (without autolinking).
  """
  @callback format_spec(spec :: term()) :: iodata()

  @doc """
  Returns information about the language.

    * `:id` - the language identifier, used to tag code blocks
      and in the search data

    * `:name` - the display name of the language

    * `:url` - the language website

    * `:lexer` - a `{module, opts}` tuple with the Makeup lexer
      used to highlight code blocks without an explicit language

    * `:light_theme` - a map of CSS custom properties to their values,
      applied to the light theme. Keys are atoms without the leading
      `--` and with underscores in place of dashes, so `main_dark`
      sets `--main-dark`

    * `:dark_theme` - a map in the same format as `:light_theme`,
      applied on top of it when the dark theme is enabled

  The light theme must define at least the following properties:
  `main`, `main_dark`, `main_darkest`, `main_light`, `main_lightest`,
  `search_bar_focus_color`, `search_bar_border_color`, `link_color`,
  and `link_visited_color`.
  """
  @callback info() :: %{
              id: String.t(),
              name: String.t(),
              url: String.t(),
              lexer: {module(), keyword()},
              light_theme: %{atom() => String.t()},
              dark_theme: %{atom() => String.t()}
            }

  @doc """
  Return an attribute in the canonical representation.
  """
  @callback format_spec_attribute(%ExDoc.DocNode{}) :: String.t()

  @doc """
  Parse a module.function string and return it.
  """
  @callback parse_module_function(String.t()) ::
              {:local, function :: atom()}
              | {:remote, module :: module(), function :: atom()}
              | :error

  @doc """
  Parse a module string and return it.
  """
  @callback parse_module(String.t(), mode :: :regular_link | :custom_link) ::
              {:module, atom()} | :error

  @doc """
  Return a URL to autoimported function if atom+arity are autoimported
  """
  @callback try_autoimported_function(
              name :: atom(),
              arity :: non_neg_integer(),
              mode :: :regular_link | :custom_link,
              config :: ExDoc.Autolink.t(),
              original_text :: String.t()
            ) ::
              nil | String.t()

  @doc """
  Return a URL to built-in type if atom+arity are built-in
  """
  @callback try_builtin_type(
              name :: atom(),
              arity :: non_neg_integer(),
              mode :: :regular_link | :custom_link,
              config :: ExDoc.Autolink.t(),
              original_text :: String.t()
            ) ::
              nil | String.t()

  @doc """
  Returns the language implementation for the given `language`.

  Custom languages can be registered via the `:languages`
  application environment of `:ex_doc`. Raises if the language
  is not supported.
  """
  def fetch!(language, module) when is_atom(language) and is_atom(module) do
    Application.get_env(:ex_doc, :languages)[language] || default_for!(language, module)
  end

  defp default_for!(:elixir, _module), do: ExDoc.Language.Elixir
  defp default_for!(:erlang, _module), do: ExDoc.Language.Erlang

  defp default_for!(language, module) do
    raise ArgumentError,
          "cannot generate docs for module #{inspect(module)}, reason: unsupported language (#{inspect(language)})"
  end
end
