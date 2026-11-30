{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";
  };
  outputs =
    { nixpkgs, ... }:
    let
      forAllSystems =
        function:
        nixpkgs.lib.genAttrs nixpkgs.lib.systems.flakeExposed (
          system: function nixpkgs.legacyPackages.${system}
        );
    in
    {
      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          packages = [
            pkgs.git
            pkgs.nixd
            pkgs.nixfmt
            pkgs.dotnetCorePackages.sdk_11_0-bin
            pkgs.knope
            # Runs the TypeScript compiler when ui/web builds
            pkgs.nodejs-slim
          ];
          DOTNET_ROOT = "${pkgs.dotnetCorePackages.sdk_11_0-bin}/share/dotnet";
        };
      });
    };
}
