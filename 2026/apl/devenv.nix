{
  pkgs,
  lib,
  config,
  ...
}:
{
  # devenv.sh/packages/
  packages = [
    (pkgs.dyalog.overrideAttrs (old: {
      version = "21.0.55109";
      src = pkgs.fetchurl {
        url = "https://dyalog.com/uploads/php/download.dyalog.com/download.php?file=21.0/linux_64_21.0.55109_unicode.x86_64.deb";
        hash = "sha256-A9ncL6IvpDTqkaYKbTr0dnS5B7ui24wPMLknbIr+UJo=";
      };
    }))
  ];

  # Replace lib.fakeHash with the actual hash reported on the first build.

  # See full reference at https://devenv.sh/reference/options/
}
