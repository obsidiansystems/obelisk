{ pkgs, nix-haskell-libs, nix-haskell-compilers, ... }:

let cabal = import "${nix-haskell-libs}/cabal.nix" { inherit pkgs; };
    git-packages = import ../nix/git-packages.nix;

in {

  imports = [
    (import "${nix-haskell-compilers}/ghc-wasm-meta" {
      flavour = "9.12";
      drivers = [ "nixpkgs" ];
    })
  ];

  name = "obelisk";
  src = ./.;

  cabalProject = cabal.inline-cabal-project ./. "cabal.project";

  source-repository-packages = git-packages // {
    reflex-dom = ../deps/reflex-dom/reflex-dom;
    reflex-dom-core = ../deps/reflex-dom/reflex-dom-core;
    chrome-test-utils = ../deps/reflex-dom/chrome-test-utils;
  };

  nixpkgs.options.use-plan = true;

  # use-plan reads the native plan, which doesn't have these packages.
  nixpkgs.options.overrides = [
    (self: _: {
      ghcjs-base = self.callCabal2nix "ghcjs-base" git-packages.ghcjs-base.src {};
      ghcjs-dom-javascript =
        self.callCabal2nix "ghcjs-dom-javascript" git-packages.ghcjs-dom-javascript.src {};
    })
  ];

  shell = {
    crossPlatforms = ps: with ps; [ ghcjs wasi32 ];
    withHoogle = true;
  };

}
