{
  inputs = { nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable"; };

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = nixpkgs.legacyPackages.${system};
      version = "1.0.0";
      common-args = { inherit version; };
    in {
      packages.${system} = rec {
        static-musl = import ./build (common-args // {
          pkgs = pkgs.pkgsMusl;
          ccFlags = " -static";
          extraArgs = {
            hardeningDisable = [ "pie" ];
          };
        });
        static-glibc = import ./build (common-args // {
          inherit pkgs;
          ccFlags = "-static";
          extraArgs = {
            buildInputs = with pkgs; [ glibc.static ];
            hardeningDisable = [ "pie" ];
          };
        });
        dynamic = import ./build (common-args // {
          inherit pkgs;
        });
        default = static-musl;
      };
      apps.${system}.default = {
        type = "app";
        program = "${self.packages.${system}.default}/bin/pshash";
      };
    };
}
