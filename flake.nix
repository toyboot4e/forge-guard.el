{
  description = "forge-guard.el";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { nixpkgs, ... }:
    let
      forAllSystems = nixpkgs.lib.genAttrs nixpkgs.lib.systems.flakeExposed;
    in
    {
      devShells = forAllSystems (
        system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          # The dependencies of the package, for hk's checks; not on PATH, so as not to shadow your own Emacs
          emacs = (pkgs.emacsPackagesFor pkgs.emacs-nox).emacsWithPackages (epkgs: [ epkgs.forge ]);
        in
        {
          default = pkgs.mkShell {
            packages = [
              pkgs.hk
              pkgs.pkl
              pkgs.quint
            ];
            HK_EMACS = "${emacs}/bin/emacs";
            shellHook = ''
              hk install >/dev/null
            '';
          };
        }
      );
    };
}
