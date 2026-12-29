{ libffiReal, ... }:
libffiReal.overrideAttrs (old: rec {
  version = "3.4.8";
  src = builtins.fetchurl {
    url = "https://github.com/libffi/libffi/releases/download/v${version}/libffi-${version}.tar.gz";
    sha256 = "bc9842a18898bfacb0ed1252c4febcc7e78fa139fd27fdc7a3e30d9d9356119b";
  };

  patches = [ ];
  outputs = [
    "out"
    "dev"
  ];
  # Checks take forever.
  doCheck = false;

  configureFlags = old.configureFlags ++ [
    "--disable-shared"
    "--enable-static"
    "--disable-docs"
    "--disable-multi-os-directory"
    "--enable-portable-binary"
    "--with-pic"
  ];
})
