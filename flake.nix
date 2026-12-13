{
  inputs = { nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable"; };

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      version = "1.0.0";
      pkgs = nixpkgs.legacyPackages.${system};
    in {
      packages.${system} = rec {
        pshash-static = import ./build/pshash-static.nix {
          pkgs = pkgs.pkgsMusl;
          inherit version;
        };
        pshash-dynamic = import ./build/pshash-dynamic.nix {
          inherit pkgs;
          inherit version;
        };
        default = pshash-static;
      };
      apps.${system}.default = {
        type = "app";
        program = "${self.packages.${system}.default}/bin/pshash";
      };
    };
}
