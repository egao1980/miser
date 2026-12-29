{
  stdenv,
  lib,
  runCommand,
  pkg-config,
  sbcl,
  libffi,
  ...
}:

let
  readEnv =
    file:
    lib.pipe file [
      builtins.readFile
      (lib.splitString "\n")
      (map (builtins.match "([A-Za-z_][A-Za-z0-9_]*)=([^\r]*)\r?"))
      (builtins.filter (m: m != null))
      (map (m: lib.nameValuePair (builtins.elemAt m 0) (builtins.elemAt m 1)))
      builtins.listToAttrs
    ];

  jit = readEnv ../tools/sljit.mk;
  sljit = builtins.fetchurl {
    url = "https://github.com/zherczeg/sljit/archive/${jit.SLJIT_REV}.tar.gz";
    sha256 = jit.SLJIT_SHA256;
  };
in
stdenv.mkDerivation (finalAttrs: {
  name = "miser";
  src = lib.cleanSource ../.;
  nativeBuildInputs = [
    pkg-config
    sbcl
  ]
  ++ lib.optionals (!stdenv.hostPlatform.isStatic) [ libffi ];

  preBuild = ''
    mkdir -p build
    tar -xzf ${sljit} -C build sljit-${jit.SLJIT_REV}/sljit_src sljit-${jit.SLJIT_REV}/LICENSE
  '';

  makeFlags = [ "release" ] ++ lib.optionals stdenv.hostPlatform.isStatic [ "LDFLAGS=-static" ];

  installPhase = ''
    runHook preInstall
    mkdir -p $out/bin/
    cp -R build/* $out/bin
    runHook postInstall
  '';

  meta = {
    description = "An economical implementation of Common Lisp.";
    homepage = "https://github.com/coalton-lang/miser";
    platforms = [
      "i686-linux"
      "x86_64-linux"
      "aarch64-linux"
      "x86_64-darwin"
      "aarch64-darwin"
      "x86_64-windows"
      "aarch64-windows"
    ];
    mainProgram = "miser";
  };

  passthru = {
    withTapes =
      tapes:
      let
        deps = [ finalAttrs.finalPackage ] ++ tapes;
        name = (lib.concatMapStringsSep "_" (x: x.name) deps);
      in
      runCommand name { } ''
        mkdir -p $out
        cp -r ${finalAttrs.finalPackage}/* $out/
        chmod +w $out/bin/modules
        ${lib.concatMapStringsSep "\n" (tape: "cp ${tape}/modules/* $out/bin/modules/") (
          builtins.tail deps
        )}
      ''
      // {
        meta.mainProgram = "miser";
      };
  };
})
