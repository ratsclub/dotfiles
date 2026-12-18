{
  description = "My Nix configuration";

  inputs = {
    nixpkgs.url = "https://channels.nixos.org/nixos-unstable/nixexprs.tar.zst";
    stable.url = "https://channels.nixos.org/nixos-26.05/nixexprs.tar.zst";

    devenv = {
      url = "github:cachix/devenv";
      inputs.nixpkgs.follows = "stable";
    };

    git-ai = {
      url = "github:git-ai-project/git-ai";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    homeManager = {
      url = "github:nix-community/home-manager";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    agenix = {
      url = "github:ryantm/agenix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nixflix = {
      url = "github:kiriwalawren/nixflix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    microvm = {
      url = "github:microvm-nix/microvm.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    llm-agents = {
      url = "github:numtide/llm-agents.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    { self, ... }@inputs:
    let
      inherit (self) outputs;
      forAllSystems = inputs.nixpkgs.lib.genAttrs [
        "aarch64-linux"
        "x86_64-linux"
        "aarch64-darwin"
        "x86_64-darwin"
      ];
      mkPkgs = import ./lib/mk-pkgs.nix;
    in
    {
      packages = forAllSystems (
        system:
        let
          pkgs = mkPkgs {
            inherit (inputs) nixpkgs;
            inherit system;
          };
        in
        import ./pkgs { inherit pkgs; }
      );

      formatter = forAllSystems (
        system:
        (mkPkgs {
          inherit (inputs) nixpkgs;
          inherit system;
        }).nixfmt-tree
      );

      overlays = import ./overlays { inherit (inputs) nixpkgs; };
      homeConfigurations = import ./home { inherit inputs self; };
      nixosConfigurations = import ./hosts { inherit inputs outputs; };
      nixosModules = import ./modules;
      templates = import ./templates;
      devShells = import ./devShells { inherit inputs; };
    };
}
