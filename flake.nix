{
  description = "Goldie - Find text in files recursively";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  };

  outputs = {self, nixpkgs}:
    let
      supportedSystems = [
        "x86_64-linux"
        "aarch64-linux"
        "x86_64-darwin"
        "aarch64-darwin"
      ];
      forAllSystems = nixpkgs.lib.genAttrs supportedSystems;
      nixpkgsFor = forAllSystems (system: import nixpkgs {inherit system;});
    in {
      packages = forAllSystems (system:
        let
          pkgs = nixpkgsFor.${system};

          # Just fetch the library source.
          # buildNimPackage will find the .nimble file and link it automatically.
          nap = pkgs.fetchFromGitHub {
            owner = "madprops";
            repo = "nap";
            rev = "cf0e784deeeea115977422d8c329c9a887414b64"; # v6.0.0 (PCRE2)
            hash = "sha256-fCM87XQtG5o8StlflotcuXHQtJmobCWZI1pvk7ICSx4=";
          };
        in {
          default = pkgs.buildNimPackage {
            pname = "goldie";
            version = "unstable";
            src = ./.;
            buildInputs = [
              nap
              pkgs.pcre2
            ];
            nimFlags = [
              "--opt:speed"
            ];
          };
        });

      devShells = forAllSystems (system:
        let
          pkgs = nixpkgsFor.${system};
        in {
          default = pkgs.mkShell {
            packages = [
              pkgs.nim
              pkgs.nimble
              pkgs.pcre2
            ];
          };
        });
    };
}