defmodule ExDoc.ShellLexerTest do
  use ExUnit.Case, async: true

  alias ExDoc.ShellLexer

  test "lex/2 preserves the input exactly" do
    for text <- ["", "$ hello", "$ hello\n", "$ hello\nworld\n", "a\n\nb"] do
      assert text
             |> ShellLexer.lex([])
             |> Enum.map_join(&elem(&1, 2)) == text
    end
  end

  test "lex/2 marks the prompt as not selectable" do
    assert ShellLexer.lex("$ hello\n", []) == [
             {:generic_prompt, %{selectable: false}, "$ "},
             {:text, %{}, "hello\n"}
           ]
  end
end
