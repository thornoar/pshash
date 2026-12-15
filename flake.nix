{
  inputs = { nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable"; };

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      version = "1.0.0";
      build-args = { inherit pkgs version; };
    in {
      packages.${system} = rec {
        static-musl = import ./build/static-musl.nix build-args;
        static-glibc = import ./build/static-glibc.nix build-args;
        dynamic = import ./build/dynamic.nix build-args;
        default = static-musl;
      };
      apps.${system}.default = {
        type = "app";
        program = "${self.packages.${system}.default}/bin/pshash";
      };
    };
}
