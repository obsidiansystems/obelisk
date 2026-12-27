# The backend and Cabal fork must use the same upstream source pins.
{ system ? builtins.currentSystem
, inputs ? import ../../inputs.nix { inherit system; }
}:

let
  upstream = inputs.cabal-sandstone or
    (import ../../inputs.nix { inherit system; }).cabal-sandstone;
  sources = upstream.inputs;
in
assert system == "x86_64-linux";
import (upstream + "/default.nix") {
  inherit system;
  sandstoneSource = sources.sandstone-source.outPath;
  cabalSource = sources.cabal-source.outPath;
  haskellNixSource = sources.haskell-nix-source.outPath;
  hnixStoreSource = sources.hnix-store-source.outPath;
  nixForkSource = sources.nix-fork-source.outPath;
}
