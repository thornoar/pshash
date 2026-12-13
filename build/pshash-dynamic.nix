{ pkgs, version }:

let
  inherit (pkgs) lib stdenv;
in stdenv.mkDerivation {
  pname = "pshash";
  inherit version;

  src = ../src;

  enableParallelBuilding = true;

  buildPhase = ''
    runHook preBuild

    $CC -O2 -std=c11 -Wall -Wextra \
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
    description = "Password generation and management utility";
    homepage = "https://github.com/thornoar/pshash";
    license = licenses.mit;
    mainProgram = "pshash";
    platforms = platforms.linux;
  };
}
