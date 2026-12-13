{
  inputs = { nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable"; };

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      version = "1.0.0";
      pkgs = nixpkgs.legacyPackages.${system};
    in {
      packages.${system} = rec {
        static-musl = import ./build/static-musl.nix {
          inherit pkgs;
          inherit version;
        };
        static-glibc = import ./build/static-glibc.nix {
          inherit pkgs;
          inherit version;
        };
        dynamic = import ./build/dynamic.nix {
          inherit pkgs;
          inherit version;
        };
        default = static-musl;
      };
      apps.${system}.default = {
        type = "app";
        program = "${self.packages.${system}.default}/bin/pshash";
      };
    };
}
