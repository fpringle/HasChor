let
  nixpkgs = import sources.nixpkgs { };
  pre-commit-check = import ./nix/pre-commit.nix;
  sources = import ./nix/sources.nix;
in
with nixpkgs.haskellPackages;
shellFor {
  packages = p: [ (import ./.) ];
  buildInputs = [
    cabal-install
    haskell-language-server
    hlint
    fourmolu
    ghcid
  ];
  shellHook = ''
    ${pre-commit-check.shellHook}
  '';
}
