# `chat-rosetta`

This is meant to be a Haskell project that parses JSON representation
of various LLM chat formats (Google AI Studio, Open WebUI) and
converts between them.

## Toolchain

Use `ghc` and `cabal` in the current `PATH`.

## Coding style

Use `GHC2024` as `default-language` of the project. Add extra
`LANGUAGE` pragmas to the top of a module if the used extension is not
covered by `GHC2024`.

When you write Haskell code, avoid explicit import lists. Use
unqualified import first, if you encounter ambiguous imports when
typechecking/compiling later, change the import to a qualified one.

Favor using `$` over `()` for function calls, but only when you can
avoid adding `()`.

## Source code and example data

`/workspace/open-webui` is a checkout of Open WebUI.

`/workspace/open-webui-data` contains exported JSON chat data of Open WebUI.

`/workspace/aistudio-data` contains JSON chat data of Google AI Studio.
