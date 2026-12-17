{ pkgs, version, extraArgs ? {}, ccFlags ? "" }:

let
  inherit (pkgs) lib stdenv;
  sources = import ./sources.nix { inherit lib; srcDir = ../src; };
in stdenv.mkDerivation (extraArgs // {
  pname = "pshash";
  inherit version;
  src = ../src;
  nativeBuildInputs = with pkgs; [ bash coreutils ];
  enableParallelBuilding = true;
  doCheck = true;

  buildPhase = ''
    runHook preBuild

    echo "library flags: ${sources.libflags}"
    echo "source files: ${sources.srcfiles}"

    $CC -O2 -std=c11 -Wall -Wextra \
      ${ccFlags} \
      ${sources.libflags} \
      -o pshash \
      ${sources.srcfiles}

    runHook postBuild
  '';

  checkPhase = ''
    runHook preCheck

    cp -r ${./../test/main.sh} test.sh
    bash ./test.sh ./pshash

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
})
