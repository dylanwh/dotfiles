{
  config,
  pkgs,
  lib,
  ...
}:

let
  emacsPackages = (
    ps: [
      ps.mu4e
      (ps.treesit-grammars.with-grammars (
        g:
        builtins.attrValues (
          builtins.removeAttrs g [
            "tree-sitter-quint"
          ]
        )
      ))
    ]
  );
  emacs = (pkgs.emacsPackagesFor pkgs.emacs-nox).emacsWithPackages emacsPackages;
  # A zero timeout is documented as "wait forever", but read_from_emacs passed a
  # zeroed timeval to select(), making it poll and time out immediately.
  pinentry-emacs = pkgs.pinentry-emacs.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ../patches/pinentry-emacs-timeout.patch ];
  });
in
{
  home.sessionVariables.DOOMLOCALDIR = "$HOME/.local/doom";
  home.sessionVariables.EDITOR = "$HOME/.local/bin/emacsedit";
  home.sessionVariables.VISUAL = "$HOME/.local/bin/emacsedit";
  home.sessionPath = [
    "$HOME/.emacs.d/bin"
  ];
  home.packages = [
    emacs
    pinentry-emacs
    pkgs.emacs-lsp-booster
  ];
  home.file.".doom.d".source =
    config.lib.file.mkOutOfStoreSymlink "${config.home.homeDirectory}/Git/dylanwh/dotfiles/doom";
  # Hold doomemacs/core pin until modules submodule is bumped past
  # doomemacs/modules@04349d0 (kkp on Emacs < 32, #109) and
  # doomemacs/core#8915 (evil-snipe breaking magit overwrites) is resolved.
  home.file.".emacs.d".source = pkgs.fetchFromGitHub {
    owner = "doomemacs";
    repo = "core";
    rev = "59cdaa32ae933469bb6a1fb3cadee8a988c15968";
    fetchSubmodules = true;
    hash = "sha256-Wu2Tztg+QibAewCBeI3UKxN2mheSU2aoXEtb19RuIPM=";
  };
}
