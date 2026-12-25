{ system ? builtins.currentSystem
, inputs ? import ./inputs.nix { inherit system; }
}:

let project = import ./default.nix { inherit system inputs; };

in {
  haskell-nix = project.haskell-nix.shell;
  nixpkgs = project.nixpkgs.shell;
} // (if system == "x86_64-linux" then {
  sandstone = (project.haskell-nix.override {
    imports = [ (inputs.obelisk + "/nix/sandstone/module.nix") ];
  }).shell;
} else {})
