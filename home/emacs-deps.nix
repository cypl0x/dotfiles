{pkgs, ...}: let
  easel = pkgs.callPackage ./doom/lisp/easel/package.nix {emacs = pkgs.emacs-git-pgtk;};
  # cape-dict (lisp/+completion.el): plain word lists, en_US, en_GB and de,
  # from the hunspell dictionaries jinx uses, with every inflected form:
  # unmunch applies each .aff's rules to the .dic stems ("gehst",
  # "Mädchens", "colour" were missing; de grew from 72k to 355k words).
  # Converted from the .aff's SET encoding (de_DE is ISO-8859-1); lines
  # unmunch can't expand (German compound flags: "-M/co|...") are dropped:
  # words only.  Linked to ~/.local/share/dict: the per-user profile
  # doesn't link share/dict.
  dictWords = pkgs.runCommand "dict-words" {nativeBuildInputs = [pkgs.hunspell pkgs.glibc.bin];} ''
    mkdir -p $out
    words() {
      local base=$1 enc
      enc=$(sed -n 's/^SET[[:space:]]*\([^[:space:]]*\).*/\1/p' "$base.aff" | head -n 1)
      unmunch "$base.dic" "$base.aff" 2>/dev/null \
        | iconv -f "''${enc:-UTF-8}" -t UTF-8 -c \
        | LC_ALL=C.UTF-8 grep -xE "[[:alpha:]][[:alpha:]'-]*[[:alpha:]]" \
        | LC_ALL=C sort -u
    }
    words ${pkgs.hunspellDicts.en_US}/share/hunspell/en_US > $out/words-en
    words ${pkgs.hunspellDicts.en_GB-ise}/share/hunspell/en_GB > $out/words-en-gb
    words ${pkgs.hunspellDicts.de_DE}/share/hunspell/de_DE > $out/words-de
    for f in $out/*; do test -s "$f" || { echo "empty: $f" >&2; exit 1; }; done
  '';
in {
  xdg.dataFile = {
    "dict/words-en".source = "${dictWords}/words-en";
    "dict/words-en-gb".source = "${dictWords}/words-en-gb";
    "dict/words-de".source = "${dictWords}/words-de";
    # The painter of lisp/easel/ (the graph of the notes); without it Emacs
    # draws the same as SVG, several times slower.
    "easel/easel-module.so".source = "${easel}/lib/easel-module.so";
  };

  # Binary dependencies for Doom Emacs modules.
  # These are tools that Doom packages shell out to at runtime.
  # The Doom config itself lives in home/doom/ and is linked via home/doom.nix.
  home.packages = with pkgs; [
    # strata (lisp/strata/): what holds a password is not sent to a model;
    # an encrypted copy of the projects
    gitleaks
    restic

    # well-formed (lisp/well-formed/): offline synonyms at point (SPC P s), `wn`
    wordnet

    # mu4e (email/mu4e +org +gmail module)
    mu # maildir indexer and mu4e backend
    isync # mbsync: IMAP sync daemon

    # LSP servers (tools/lsp +eglot module)
    rust-analyzer # lang/rust +lsp
    zls # lang/zig +lsp (Zig language server, same version as zig)
    zig # lang/zig: compiler, zig fmt, zig build (flycheck, formatting)
    lua-language-server # lang/lua +lsp (the Hyprland config: lisp/+lua.el adds its API stubs)
    stylua # lang/lua: formatter (apheleia)
    selene # lang/lua: linter (flycheck checker in lisp/+lua.el)
    lua5_4 # lang/lua: luac -p syntax check (flycheck `lua`)
    typescript-language-server # lang/javascript +lsp
    bash-language-server # lang/sh +lsp
    copilot-language-server
    marksman # markdown language server
    # nil (Nix LSP) is installed system-wide in hosts/thinkpad
    # dart LSP is bundled with the dart SDK in hosts/thinkpad

    # treesitter (:tools tree-sitter module — required by lang/dart, lang/nix,
    # lang/rust's +tree-sitter flags; doom doctor errors without it)
    tree-sitter-grammars.tree-sitter-nix
    # tree-sitter-grammars.tree-sitter-dart # conflicts with tree-sitter-nix (queries/tags.scm)
    # tree-sitter-grammars.tree-sitter-rust # conflicts with tree-sitter nix
    # tree-sitter-grammars.tree-sitter-elisp
    # tree-sitter-grammars.tree-sitter-elisp
    # tree-sitter-grammars.tree-sitter-yaml
    # tree-sitter-grammars.tree-sitter-vim
    # tree-sitter-grammars.tree-sitter-tsx
    # tree-sitter-grammars.tree-sitter-toml
    # tree-sitter-grammars.tree-sitter-regex
    # tree-sitter-grammars.tree-sitter-python
    # tree-sitter-grammars.tree-sitter-markdown
    # tree-sitter-grammars.tree-sitter-make
    # tree-sitter-grammars.tree-sitter-latex
    # tree-sitter-grammars.tree-sitter-kotlin
    # tree-sitter-grammars.tree-sitter-json
    # tree-sitter-grammars.tree-sitter-javascript
    # tree-sitter-grammars.tree-sitter-typescript
    # tree-sitter-grammars.tree-sitter-html
    # tree-sitter-grammars.tree-sitter-css
    # tree-sitter-grammars.tree-sitter-haskell
    # tree-sitter-grammars.tree-sitter-dockerfile
    # tree-sitter-grammars.tree-sitter-cpp
    # tree-sitter-grammars.tree-sitter-commonlisp
    # tree-sitter-grammars.tree-sitter-c
    # tree-sitter-grammars.tree-sitter-bash
    # tree-sitter-grammars.tree-sitter-yaml

    # direnv integration (tools/direnv module)
    direnv

    # doom doctor: linters/formatters/screenshot tool it looks for on PATH
    nixfmt # lang/nix nix-format-buffer
    shellcheck # lang/sh script linting
    html-tidy # lang/web HTML formatting
    stylelint # lang/web CSS linting
    js-beautify # lang/web JS/CSS/HTML formatting
    ktlint # lang/kotlin flycheck-kotlin
    gnuplot # lang/org +gnuplot, org-plot/gnuplot
    maim # lang/org org-download-clipboard

    # app-launcher.el: window focus and .desktop file launching
    wmctrl # window switching via wmctrl -a
    xdg-utils # provides gtk-launch for .desktop app launching

    # vterm (term/vterm module) compiles a native module on first use via
    # SPC o T — it needs the full C toolchain, not just cmake.
    cmake
    libtool
    gnumake
    gcc

    # jinx spell-checker (lisp/+prose.el) — runtime + build deps for jinx-mod.so
    enchant_2
    pkg-config # jinx build finds enchant via pkg-config

    # org-roam-graph needs `dot` from graphviz
    graphviz

    # difftastic.el (config.el: magit diff menu D/S) runs the difft binary
    difftastic
  ];

  # A package list puts no .pc files on pkg-config's path, so jinx (which runs
  # `pkg-config --cflags --libs enchant-2' from Emacs) found nothing, and a fake
  # ~/.local/bin/pkg-config that printed enchant's flags for every query stood in.
  home.sessionVariables.PKG_CONFIG_PATH = "${pkgs.enchant_2.dev}/lib/pkgconfig";
}
