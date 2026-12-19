{
  description = "GOOSE — Graph-Oriented Ownership and Structure Evaluator";
  inputs.nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";

  outputs = { self, nixpkgs }:
    let
      eachSystem = nixpkgs.lib.genAttrs [ "x86_64-linux" "aarch64-linux" ];
    in {
      packages = eachSystem (system:
        let pkgs = nixpkgs.legacyPackages.${system};
        in {
          default = pkgs.stdenv.mkDerivation {
            name = "goose";
            src = ./.;
            nativeBuildInputs = [ pkgs.mlton pkgs.makeWrapper ];
            nativeCheckInputs = [ pkgs.git ];
            doCheck = true;
            checkTarget = "test";
            installPhase = ''
              install -Dm755 build/goose "$out/bin/goose"
              wrapProgram "$out/bin/goose" --suffix PATH : ${pkgs.git}/bin
            '';
            meta.mainProgram = "goose";
          };
        });

      checks = eachSystem (system:
        let pkgs = nixpkgs.legacyPackages.${system};
        in {
          package = self.packages.${system}.default;
          licensing = pkgs.runCommand "goose-licensing" {
            nativeBuildInputs = [ pkgs.reuse pkgs.gnumake ];
          } ''
            cd ${./.}
            make lint
            touch "$out"
          '';
        });

      devShells = eachSystem (system:
        let pkgs = nixpkgs.legacyPackages.${system};
        in {
          default = pkgs.mkShell {
            packages = with pkgs; [ mlton gnumake diffutils reuse git time ];
          };
        });
    };
}
