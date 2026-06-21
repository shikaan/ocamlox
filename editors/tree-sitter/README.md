# tree-sitter-lox

A [tree-sitter](https://tree-sitter.github.io/) grammar for the ocamlox dialect
of Lox. One grammar gives you syntax highlighting across every editor that
speaks tree-sitter: Neovim, Helix, Zed, Emacs (29+), and GitHub.

The grammar mirrors the language defined in `../../lib/scanner.ml`,
`../../lib/token.ml`, and the BNF in `../../README.md`.

> *Note*
> This implementation is fully vibed. 

## Layout

```
grammar.js              the grammar (the only hand-written source of truth)
queries/highlights.scm  node -> highlight-group mapping, read by every editor
test/corpus/            parse tests (`tree-sitter test`)
src/                    generated C parser — committed so no CLI is needed to build
```

## Developing

Requires Node (for the CLI). Everything goes through `tree-sitter-cli`:

```sh
npx tree-sitter-cli generate    # regenerate src/ from grammar.js
npx tree-sitter-cli test        # run test/corpus
npx tree-sitter-cli parse FILE  # dump the parse tree for a .lox file
```

After editing `grammar.js`, always re-run `generate` and commit the updated
`src/`.

## Editor setup

All editors read the same `grammar.js` (compiled) plus `queries/highlights.scm`.

### Neovim (nvim-treesitter)

```lua
local parsers = require("nvim-treesitter.parsers").get_parser_configs()
parsers.lox = {
  install_info = {
    url = "https://github.com/shikaan/ocamlox", -- or a file:// path
    location = "editors/tree-sitter",
    files = { "src/parser.c" },
    branch = "main",
  },
  filetype = "lox",
}
vim.filetype.add({ extension = { lox = "lox" } })
```

Then `:TSInstall lox`. Copy `queries/highlights.scm` to
`~/.config/nvim/queries/lox/highlights.scm`.

### Helix

In `languages.toml`:

```toml
[[language]]
name = "lox"
scope = "source.lox"
file-types = ["lox"]
roots = []
comment-token = "//"

[[grammar]]
name = "lox"
source = { git = "https://github.com/shikaan/ocamlox", subpath = "editors/tree-sitter" }
```

Then `hx --grammar fetch && hx --grammar build`, and copy
`queries/highlights.scm` to `~/.config/helix/runtime/queries/lox/highlights.scm`.

### Zed

Create a small extension whose `extension.toml` references this repo as a
grammar (`path`/`commit` under `[grammars.lox]`) and drop `highlights.scm` into
the extension's `languages/lox/` directory.

### Emacs (29+)

```elisp
(add-to-list 'treesit-language-source-alist
             '(lox "https://github.com/shikaan/ocamlox" "main" "editors/tree-sitter/src"))
(treesit-install-language-grammar 'lox)
```

Then define a `lox-ts-mode` that calls `treesit-major-mode-setup`, using the
captures in `highlights.scm` as the font-lock settings.

## Known deviations from the OCaml implementation

Both are deliberate trade-offs that keep the grammar to a single file with no
external scanner. They affect only edge cases and never normal code:

1. **Bare trailing-dot numbers** (`123.`) are not recognised as a single number
   literal — write `123.0`. This is required so that `2..5` lexes as
   `2 .. 5` (range) rather than `2.` `.5`, matching the scanner's lookahead.
   Tree-sitter's lexer has no regex lookahead, so the number rule simply stops
   before a `.`.

2. The grammar is slightly **more permissive than the parser** around
   comma/assignment precedence (e.g. it accepts an assignment inside a ternary
   branch). Over-accepting is harmless for highlighting.
