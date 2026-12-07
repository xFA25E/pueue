{
  lib,
  src,
  emacsOverlay,
}: let
  l = lib // builtins;

  parse = import "${emacsOverlay}/parse.nix" {
    inherit lib;
    pkgs = {inherit lib;};
  };

  names =
    l.filter
    (l.hasSuffix ".el")
    (l.attrNames (l.readDir src));

  name = l.removeSuffix ".el" (l.foldl' (acc: elm:
    if (l.stringLength elm) < (l.stringLength acc)
    then elm
    else acc) (l.head names) (l.tail names));

  mainFile = l.readFile "${src}/${name}.el";
in {
  inherit name;
  deps = parse.parsePackagesFromPackageRequires mainFile;
  url = l.elemAt (l.match ".*\n;; URL: ([^\n]+).*" mainFile) 0;
  version = l.elemAt (l.match ".*\n;; Version: ([^\n]+).*" mainFile) 0;
}
