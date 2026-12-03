{
  pkgs,
  lib,
  inputs,
  system,
  github-runner-new,
  ...
}:

# let
#   unstablePkgs = import inputs.unstableNixpkgs {
#     inherit system;
#     config = inputs.haskell-nix.config;
#   };
# in

{
  imports = [ ./cardano-nodes.nix ];

  networking.hostName = "explorer";
  networking.firewall.allowedTCPPorts = [
    80
    443
  ];

  services.nginx.enable = true;
  services.nginx.recommendedProxySettings = true;
  security.acme.acceptTerms = true;
  security.acme.defaults.email = "sebastian.nagel@iohk.io";

  nix = {
    # nixos-rebuild --target-host hydra@... copies the closure over ssh as that
    # user before sudo takes over, so the daemon has to trust it.
    settings.trusted-users = [ "hydra" ]; # root is already trusted by default
    extraOptions = ''
      experimental-features = nix-command flakes recursive-nix ca-derivations
      log-lines = 300
      warn-dirty = false
      allow-import-from-derivation = true
      accept-flake-config = true
    '';
  };

  # The admin account. Root has no keys of its own; get in as hydra and sudo.
  users.users.hydra = {
    isNormalUser = true;
    initialPassword = ""; # No password
    extraGroups = [
      "wheel"
      "docker"
    ];
    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIBJd9BiDoUNl0pCVDeIKnlwJu6oOmLIz7l3Ct7xoYjBS" # noonio
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIATz/Jv+AnBft+9Q01UF07OydvgTTaTdCa+nMqabkUNl" # noonio
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFkv5iajnUL4PiRREbtN4/vM+mX+9IvgKcgnwnmSoNik" # v0d1ch
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIP6QsbNUswjE36Mf5WcFIMHyGtOCB+rOrskJ1BmZmPJI" # v0d1ch
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIM3SnBvHpMuwthuNJO0ROrn24lXgGkVtyrHLQuMz1WGc" # vrom911
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIF/nkV4og13MWwILyhxQ2n3NWb2QQ4HqTuKgE9YmbIOx" # vrom911
      "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABAQDHRjFKHOS4lOw907VWvDMrx/XawRMV2wyc+VSbA4YHnG2ecv6y/JT3gBjmdNw0bgltgQqeBBG/iTciio+Zax8I36rPWMEomDvpgq8B7i1L23eWoK9cKMqYNAUpIAfManhJKvZfBjJ9dRLz4hfUGo2Gah5reuweFrkzWGb2zqILNXoM2KowlkqMOFrd09SgP52sUuwNmaCJaPba7IdqzLqxotWaY420Msd5c8B2l/0E/hNgRu6m5qbZpidmQQJsTk2tq4CWP5xB2SbgEwAuZZ6AUOn2IqGfF8bkLfwHb5qdtss0jxZm47s5Fag9T9MzzbXCAHEdyO01+q83FKIxkiW/" # ch1bo
    ];
  };

  # The deploy recipes pass --sudo --ask-sudo-password; press enter at the prompt.
  security.sudo.wheelNeedsPassword = false;

  services.getty.autologinUser = "hydra";

  environment.systemPackages = with pkgs; [
    git
    neovim
    jq
    isd
    tree
    inputs.mithril.packages.x86_64-linux.mithril-client-cli # Efficient syncing of the cardano node
    inputs.cardano-node.packages.x86_64-linux.cardano-cli # For any ad-hoc cardano actions we may like to run
  ];

  # Github runner registered with cardano-scaling organization
  age.secrets.github-runner-token.file = ../secrets/github-runner-token.age;

  # A runner takes one job at a time, so a single one serialises hydra's smoke
  # test across networks even though those jobs sit in distinct `concurrency`
  # groups and write to distinct /data/cardano/<network> state directories.
  # Two identically labelled runners let preview and preprod run at once; each
  # gets its own state and runtime directory from its attribute name.
  services.github-runners =
    let
      runner = {
        enable = true;
        url = "https://github.com/cardano-scaling";
        tokenFile = "/run/agenix/github-runner-token";
        replace = true;
        # Surprisingly required for this to be able to delete files owned by root.
        user = "root";
        # The nixpkgs module strips every capability and runs the unit in a user
        # namespace, so this root has no CAP_DAC_OVERRIDE and gets plain "other"
        # permissions on the cardano-owned /data/cardano tree. Hydra's smoke test
        # connects to node.socket and writes its hydra-node state there, so run as
        # the node group instead; the unit's own group is one of the few mapped
        # into that namespace, unlike SupplementaryGroups.
        group = "cardano";
        package = github-runner-new;
        extraLabels = [
          "nixos"
          "self-hosted"
          "explorer"
          "cardano"
        ];
        serviceOverrides = {
          # Keep runner-created node files writable by the cardano services.
          UMask = "0002";

          # See: https://discourse.nixos.org/t/github-runners-cp-read-only-filesystem/36513/2
          # Still needed: ProtectSystem=strict would otherwise mount /data
          # read-only for the smoke test. Absence-tolerant (the '-' prefix) because
          # under ProtectSystem=strict a ReadWritePaths entry that does not exist
          # yet fails the unit outright.
          ReadWritePaths = [
            "-/data/cardano"
          ];
        };
      };
    in
    {
      explorer = runner;
      explorer-2 = runner;
    };

  # Use docker to manage containers
  virtualisation.docker.enable = true;

  # NOTE: Reverse proxy to the hydra-explorer container deployed through
  services.nginx.virtualHosts."explorer.hydra.family" = {
    forceSSL = true;
    enableACME = true;
    locations."/" = {
      proxyPass = "http://127.0.0.1:8080";
      proxyWebsockets = true;
      extraConfig = ''
        proxy_buffering off;
        client_max_body_size 500M;
      '';
    };
  };

  services.openssh = {
    settings.PasswordAuthentication = false;
    enable = true;
  };

  services.timesyncd.enable = true;

  system.stateVersion = "24.05";
}
