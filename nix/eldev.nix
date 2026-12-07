{
  stdenv,
  emacs,
  src,
}:
stdenv.mkDerivation {
  name = "eldev";
  inherit src;
  dontUnpack = true;
  dontPatch = true;
  dontConfigure = true;
  dontBuild = true;
  nativeBuildInputs = [emacs];
  installPhase = ''
    mkdir -p $out/bin
    cp $src/bin/eldev $out/bin/
  '';
}
