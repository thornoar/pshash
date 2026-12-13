{
  inputs = { nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable"; };

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      version = "1.0.0";
      pkgs = nixpkgs.legacyPackages.${system};
    in {
      packages.${system} = rec {
        static = import ./build/static.nix {
          pkgs = pkgs.pkgsMusl;
          inherit version;
        };
        dynamic = import ./build/dynamic.nix {
          inherit pkgs;
          inherit version;
        };
        default = static;
      };
      apps.${system}.default = {
        type = "app";
        program = "${self.packages.${system}.default}/bin/pshash";
      };
    };
}
