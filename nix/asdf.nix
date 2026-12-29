{
  stdenvNoCC,
  gnumake,
  miser,
  asdfSrc,
  lib,
  ...
}:
stdenvNoCC.mkDerivation {
  name = "asdf";
  src = asdfSrc;
  nativeBuildInputs = [
    gnumake
    miser
  ];

  buildPhase = ''
    make
    patch -p1 -d "build" < ${../tests/bench/deps/asdf/miser.patch}
    ${lib.getExe miser} --eval '(compile-file "build/asdf.lisp" :output-file (merge-pathnames "build/asdf.tape"))'
  '';

  installPhase = ''
    mkdir -p $out/modules/
    cp build/asdf.tape $out/modules/
  '';
}
