{ pkgs, version }:

let
  inherit (pkgs) lib stdenv;
in stdenv.mkDerivation {
  pname = "pshash";
  inherit version;

  buildInputs = with pkgs; [
    glibc.static
  ];

  src = ../src;

  # Build a fully static executable against the musl libc provided by `pkgs`.
  hardeningDisable = [ "pie" ];

  enableParallelBuilding = true;

  buildPhase = ''
    runHook preBuild

    $CC -O2 -std=c11 -static \
      -I. -Iinteger -Icryptography \
      -o pshash \
      ./*.c ./integer/*.c ./cryptography/*.c

    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall

    install -Dm755 pshash $out/bin/pshash

    runHook postInstall
  '';

  meta = with lib; {
    description = "Password generation and management utility (static build)";
    homepage = "https://github.com/thornoar/pshash";
    license = licenses.mit;
    mainProgram = "pshash";
    platforms = platforms.linux;
  };
}
