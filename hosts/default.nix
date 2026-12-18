{ inputs, outputs, ... }:

let
  inherit (inputs)
    nixpkgs
    ;

  mkPkgs = import ../lib/mk-pkgs.nix;
in
{
  catarina = nixpkgs.lib.nixosSystem rec {
    system = "x86_64-linux";
    pkgs = mkPkgs {
      inherit nixpkgs system;
      overlays = [
        outputs.overlays.default
        inputs.nixflix.overlays.default
        inputs.llm-agents.overlays.shared-nixpkgs
      ];
    };
    modules = [ ./catarina ];
    specialArgs = {
      inherit inputs;
      inherit (inputs) self;
    };
  };
}
