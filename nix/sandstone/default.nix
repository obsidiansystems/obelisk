# The backend and Cabal fork must use the same upstream source pins.
{ system ? builtins.currentSystem
, inputs ? import ../../inputs.nix { inherit system; }
}:

let
  upstream = inputs.cabal-sandstone or
    (import ../../inputs.nix { inherit system; }).cabal-sandstone;
  sources = upstream.inputs;
  pkgs = inputs.pkgs;
  backendSource = pkgs.applyPatches {
    name = "cabal-sandstone-wasm-source";
    src = upstream;
    patches = [ ./cabal-sandstone-wasm.patch ];
  };
  sandstoneSource = pkgs.applyPatches {
    name = "sandstone-wasm-source";
    src = sources.sandstone-source;
    patches = [ ./sandstone-wasm.patch ];
  };
in
assert system == "x86_64-linux";
import (backendSource + "/default.nix") {
  inherit system sandstoneSource;
  cabalSource = sources.cabal-source.outPath;
  haskellNixSource = sources.haskell-nix-source.outPath;
  hnixStoreSource = sources.hnix-store-source.outPath;
  nixForkSource = sources.nix-fork-source.outPath;
}
