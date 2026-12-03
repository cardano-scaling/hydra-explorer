{
  description = "hydra-explorer application and system image";

  inputs = {
    unstableNixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    haskell-nix = {
      url = "github:input-output-hk/haskell.nix";
      inputs.hackage.follows = "hackage";
    };

    nixpkgs.follows = "haskell-nix/nixpkgs";

    flake-utils.url = "github:numtide/flake-utils";

    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    CHaP = {
      url = "github:IntersectMBO/cardano-haskell-packages?ref=repo";
      flake = false;
    };

    iohk-nix = {
      url = "github:input-output-hk/iohk-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # These sub-inputs are fetched but never evaluated (we only use cabalProject',
    # not stackProject). Pointing them at our haskell-nix collapses three ~1.2GB
    # checkouts into one; the built derivations are unchanged.
    cardano-node = {
      url = "github:IntersectMBO/cardano-node/11.2.1";
      # Resolve nested overrides without a haskellNix registry entry in CI.
      inputs.haskellNix.url = "github:input-output-hk/haskell.nix";
      inputs.haskellNix.inputs.stackage.follows = "haskell-nix/stackage";
      inputs.haskellNix.inputs.hackage-for-stackage.follows = "haskell-nix/hackage-for-stackage";
      inputs.haskellNix.inputs.nixpkgs-2305.follows = "haskell-nix/nixpkgs-2305";
      inputs.haskellNix.inputs.nixpkgs-2311.follows = "haskell-nix/nixpkgs-2311";
      inputs.haskellNix.inputs.nixpkgs-2405.follows = "haskell-nix/nixpkgs-2405";
      inputs.haskellNix.inputs.nixpkgs-2411.follows = "haskell-nix/nixpkgs-2411";
      inputs.haskellNix.inputs.nixpkgs-2505.follows = "haskell-nix/nixpkgs-2505";
    };

    hydra = {
      url = "github:cardano-scaling/hydra/master";
      inputs.cardano-node.follows = "cardano-node";
      inputs.haskellNix.inputs.stackage.follows = "haskell-nix/stackage";
      inputs.haskellNix.inputs.hackage-for-stackage.follows = "haskell-nix/hackage-for-stackage";
      inputs.haskellNix.inputs.nixpkgs-2305.follows = "haskell-nix/nixpkgs-2305";
      inputs.haskellNix.inputs.nixpkgs-2311.follows = "haskell-nix/nixpkgs-2311";
      inputs.haskellNix.inputs.nixpkgs-2405.follows = "haskell-nix/nixpkgs-2405";
      inputs.haskellNix.inputs.nixpkgs-2411.follows = "haskell-nix/nixpkgs-2411";
      inputs.haskellNix.inputs.nixpkgs-2505.follows = "haskell-nix/nixpkgs-2505";
      inputs.haskellNix.inputs.nixpkgs-2511.follows = "haskell-nix/nixpkgs-2511";
    };
    mithril.url = "github:input-output-hk/mithril/2630.0";

    hackage = {
      url = "github:input-output-hk/hackage.nix";
      flake = false;
    };

    nixos-generators = {
      url = "github:nix-community/nixos-generators";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    nix-npm-buildpackage.url = "github:serokell/nix-npm-buildpackage";

    agenix.url = "github:ryantm/agenix";
  };

  outputs =
    inputs:
    let
      output =
        inputs.flake-utils.lib.eachDefaultSystem (
          system: import ./nix/outputs.nix { inherit inputs system; }
        )
        // (
          let
            unstablePkgs = import inputs.unstableNixpkgs {
              system = "x86_64-linux";
              # github-runner bundles nodejs_20 (EOL) to run JS actions.
              config.permittedInsecurePackages = [
                "nodejs-20.20.2"
                "nodejs-slim-20.20.2"
              ];
            };
            # Newer version as 0.236.0 is incompatible; and that's the
            # latest version from haskell.nix's nixpkgs.
            github-runner-new = unstablePkgs.github-runner;
          in
          {
            # GCE system image. Build with `nix build .#gce`; deploy with
            # `nixos-rebuild switch --flake .#explorer-gce`.
            nixosConfigurations.explorer-gce = inputs.nixpkgs.lib.nixosSystem {
              system = "x86_64-linux";
              specialArgs = { inherit inputs github-runner-new; };
              modules = [
                {
                  imports = [
                    # Adds system.build.googleComputeImage.
                    "${inputs.nixpkgs}/nixos/modules/virtualisation/google-compute-image.nix"
                    # Access is granted via declared root keys, not GCP OS Login,
                    # whose PAM account module otherwise closes the connection.
                    (
                      { lib, ... }:
                      {
                        security.googleOsLogin.enable = lib.mkForce false;
                      }
                    )
                    (import ./nix/hydra-explorer-configuration.nix)
                  ];
                  # Size the image to the closure; the default is too small and
                  # the root partition grows to the disk on first boot.
                  virtualisation.diskSize = "auto";
                }
                inputs.agenix.nixosModules.default
              ];
            };

            # EC2 system image (UEFI). Build with `nix build .#ami`; deploy with
            # `nixos-rebuild switch --flake .#explorer-ec2`.
            nixosConfigurations.explorer-ec2 = inputs.nixpkgs.lib.nixosSystem {
              system = "x86_64-linux";
              specialArgs = { inherit inputs github-runner-new; };
              modules = [
                {
                  imports = [
                    # Adds system.build.amazonImage on top of
                    # modules/virtualisation/amazon-image.nix. Must be the same
                    # inputs.nixpkgs path the config uses, else amazon-init is
                    # declared twice.
                    "${inputs.nixpkgs}/nixos/maintainers/scripts/ec2/amazon-image.nix"
                    (import ./nix/hydra-explorer-configuration.nix)
                  ];
                  ec2.efi = true;
                  # coldsnap uploads a raw disk; the default format is vpc (.vhd).
                  amazonImage.format = "raw";
                  # The maintainer script pins 4G (mkOverride 1490), which the
                  # closure does not fit in; root grows to the EBS volume on boot.
                  virtualisation.diskSize = "auto";
                }
                inputs.agenix.nixosModules.default
              ];
            };
          }
        );
    in
    output;

  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
    ];
    allow-import-from-derivation = true;
  };
}
