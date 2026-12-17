{ pkgs, version }:

let
  inherit (pkgs) lib stdenv;
  sources = import ./sources.nix { inherit lib; srcDir = ../src; };
in
stdenv.mkDerivation {
  pname = "pshash";
  inherit version;

  src = ../src;

  nativeBuildInputs = with pkgs; [ bash ];

  enableParallelBuilding = true;

  doCheck = true;

  buildPhase = ''
    runHook preBuild

    $CC -O2 -std=c11 -Wall -Wextra \
      ${sources.libflags} \
      -o pshash \
      ${sources.srcfiles}

    runHook postBuild
  '';

  checkPhase = ''
    runHook preCheck

    cp -r ${./../test} test
    bash test/output.sh ./pshash

    runHook postCheck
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
