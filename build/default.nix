{ pkgs, version, buildInputs ? {}, ccFlags ? "" }:

let
  inherit (pkgs) lib stdenv;
  sources = import ./sources.nix { inherit lib; srcDir = ../src; };
in
stdenv.mkDerivation {
  pname = "pshash";
  inherit version buildInputs;

  src = ../src;

  nativeBuildInputs = with pkgs; [ bash ];

  # Build a fully static executable against the musl libc.
  hardeningDisable = [ "pie" ];

  enableParallelBuilding = true;

  doCheck = true;

  buildPhase = ''
    runHook preBuild

    echo "flags: ${sources.libflags}"
    echo "srcfiles: ${sources.srcfiles}"

    $CC -O2 -std=c11 -Wall -Wextra \
      ${ccFlags} \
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
    description = "Password generation and management utility (static build)";
    homepage = "https://github.com/thornoar/pshash";
    license = licenses.mit;
    mainProgram = "pshash";
    platforms = platforms.linux;
  };
}
