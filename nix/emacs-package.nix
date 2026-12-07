{
  lib,
  melpaBuild,
  writeText,
  meta,
  src,
  rev,
  emacsPkgs,
}:
melpaBuild {
  inherit src;
  inherit (meta) version;
  pname = meta.name;
  commit = rev;
  recipe = writeText "recipe" ''
    (${meta.name} :fetcher git :url "${meta.url}")
  '';
  packageRequires = lib.attrVals meta.deps emacsPkgs;
}
