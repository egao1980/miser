# A temporary measure until the packages are all supported properly.
final: prev: {
  asdf = prev.asdf.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/asdf/master.patch ];
    src = builtins.fetchGit {
      url = "https://gitlab.common-lisp.net/asdf/asdf.git";
      rev = "91dacfd325022892be7e7dd9499bf1ccfa69cd25";
      #    #  hash = "sha256-XonV/7z2Gv/Oi6x26p1oPL5F019bdWa9YJjeZTiCTDg=";
    };
  });

  bordeaux-threads = prev.bordeaux-threads.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/bordeaux-threads/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/sionescu/bordeaux-threads.git";
      rev = "a44d59ee2452b360369750a675d673abb2175e0f";
      #    #  hash = "sha256-HTvoSkDyQC0xCrZd50nAdhIqApSo5p8NYX39TNPmZjc=";
    };
  });

  cffi = prev.cffi.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/cffi/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/cffi/cffi.git";
      rev = "c7433c073e0c29826a52b98778441b2947b0c314";
      #      hash = "sha256-iIN5gVjuV2wrSwX+AXR1eTLsqa8RHsXBPBFN0GD6J28=";
    };
  });

  closer-mop = prev.closer-mop.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/closer-mop/miser.patch ];
    src = builtins.fetchGit {
      url = "https://codeberg.org/pcostanza/closer-mop.git";
      rev = "497c94b0a269a94cf1251f3cd3e9b3b51859e170";
      #      hash = "sha256-FUsbRCYdVaSnmdyjehM93/VvKHspY8boYtdKBXleCXA=";
    };
  });

  dexador = prev.dexador.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/dexador/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/fukamachi/dexador.git";
      rev = "87b03f5b8625611874cc1506b0abf1462142232f";
      #      hash = "sha256-4tkoAvqTK72wu5Xxi/qCeWoioP/Wll715A6cSl6TlKE=";
    };
  });

  fast-io = prev.fast-io.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/fast-io/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/rpav/fast-io.git";
      rev = "a4c5ad600425842e8b6233b1fa22610ffcd874c3";
      #      hash = "sha256-YBTROnJyB8w3H+GDhlHI+6n7XvnyoGN+8lDh9ZQXAHI=";
    };
  });

  float-features = prev.float-features.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/float-features/miser.patch ];
    src = builtins.fetchGit {
      url = "https://codeberg.org/shinmera/float-features.git";
      rev = "ee189527ac587756c231ed3ddb1cb0a7238dc2eb";
      #      hash = "sha256-0e/YxEkyPDTLDTFRaWvL+UM8+B8eqwEpQG6SX49Jyn0=";
    };
  });

  global-vars = prev.global-vars.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/global-vars/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/lmj/global-vars.git";
      rev = "c749f32c9b606a1457daa47d59630708ac0c266e";
      #      hash = "sha256-bXxeNNnFsGbgP/any8rR3xBvHE9Rb4foVfrdQRHroxo=";
    };
  });

  introspect-environment = prev.introspect-environment.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/introspect-environment/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/Bike/introspect-environment.git";
      rev = "69a50ac84b4c23447521dfab008cc20e4bfbee82";
      #      hash = "sha256-jv7BCzLLQqFAMusL4Wn9DhWkhYEZDjmmRTG56gJElMo=";
    };
  });

  ironclad = prev.ironclad.overrideAttrs (old: {
    src = builtins.fetchGit {
      url = "https://github.com/sharplispers/ironclad.git";
      rev = "d48f111853f1c8fa7361672bd56204c1ca624f65";
    };
  });

  named-readtables = prev.named-readtables.overrideAttrs (old: {
    src = builtins.fetchGit {
      url = "https://github.com/melisgl/named-readtables.git";
      rev = "f33f09a4a49e40bc5f5944bdd1dd8d5a4cf4cdf3";
    };
  });

  serapeum = prev.serapeum.overrideAttrs (old: {
    src = builtins.fetchGit {
      url = "https://github.com/ruricolist/serapeum.git";
      rev = "e0ea9db336c23750bf90d8e755a19ad97865a74f";
    };
  });

  static-vectors = prev.static-vectors.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/static-vectors/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/sionescu/static-vectors.git";
      rev = "3d9d89b4950b72e0e5bdacfcdfd366bde72386d2";
      #      hash = "sha256-sPTv2de1vx6FZLwzI0myQ3GNmQ2FYSxsjqZ04zw8w+o=";
    };
  });

  trivia = prev.trivia.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/trivia/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/guicho271828/trivia.git";
      rev = "4383dd894f7c9861673aad78d8f09e5587bc9616";
      #      hash = "sha256-K5j/vi03Oa2jXePraYzu3GvqFUmEGMs3ceRBEF+V2s8=";
    };
  });

  trivial-backtrace = prev.trivial-backtrace.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/trivial-backtrace/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/gwkkwg/trivial-backtrace.git";
      rev = "7f90b4a4144775cca0728791e4b92ac2557b07a1";
      #      hash = "sha256-dg5xWOdR1NuRjgJq6KBwbrNxS2ZKH94JwsXa+va4QIY=";
    };
  });

  trivial-garbage = prev.trivial-garbage.overrideAttrs (old: {
    src = builtins.fetchGit {
      url = "https://github.com/trivial-garbage/trivial-garbage.git";
      rev = "888b2d64a1c615b3e8dcaee0de244374641a0357";
    };
  });

  trivial-gray-streams = prev.trivial-gray-streams.overrideAttrs (old: {
    src = builtins.fetchGit {
      url = "https://github.com/trivial-gray-streams/trivial-gray-streams.git";
      rev = "f72f374cefce2fbbf2fb4184b617e8eb939f8f45";
    };
  });

  usocket = prev.usocket.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/usocket/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/usocket/usocket.git";
      rev = "0dde0e8b9086efb1c399606323892f1e88d71a96";
      #      hash = "sha256-5+u6IsmI6SUrbbRoTuqC4WDo6mtoXB1d8tldl7usxHg=";
    };
  });

  with-user-abort = prev.with-user-abort.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./tests/bench/deps/with-user-abort/miser.patch ];
    src = builtins.fetchGit {
      url = "https://github.com/compufox/with-user-abort.git";
      rev = "a3db02eff122aa12c6e9c46eee5633fcb1022667";
      #      hash = "sha256-EqUG51tWky6yjZPrdvGrE6XQgBOV/jPC3xPNJlKlLXo=";
    };
  });
}
