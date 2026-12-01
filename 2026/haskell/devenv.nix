{
  pkgs,
  lib,
  config,
  ...
}:
{
  # devenv.sh/languages/
  languages.haskell = {
    enable = true;
    package = pkgs.ghc;
    lsp.enable = true;
  };

  # See full reference at https://devenv.sh/reference/options/
}
