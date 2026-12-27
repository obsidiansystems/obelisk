# The backend and Cabal fork must use the same upstream source pins.
{ system ? builtins.currentSystem
, inputs ? import ../../inputs.nix { inherit system; }
}:

let
  upstream = inputs.cabal-sandstone or
    (import ../../inputs.nix { inherit system; }).cabal-sandstone;
  sources = upstream.inputs;
  project = import (upstream + "/default.nix") {
    inherit system;
    sandstoneSource = sources.sandstone-source.outPath;
    cabalSource = sources.cabal-source.outPath;
    haskellNixSource = sources.haskell-nix-source.outPath;
    hnixStoreSource = sources.hnix-store-source.outPath;
    nixForkSource = sources.nix-fork-source.outPath;
  };
in
assert system == "x86_64-linux";
project // {
  obelisk-sandstone-host = project.pkgs.haskell.lib.justStaticExecutables
    (project.haskellPackages.callCabal2nix "obelisk-sandstone-host" ./host-proxy {
      inherit (project.haskellPackages.cabalFork)
        Cabal Cabal-syntax cabal-install cabal-install-solver;
    });
}
