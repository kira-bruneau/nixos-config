{
  inputs,
  config,
  lib,
  pkgsUnstable,
  ...
}:

let
  lixPackageSets = pkgsUnstable.lixPackageSets.lix_2_96;
in
{
  system.nixos.label = builtins.concatStringsSep "-" (
    config.system.nixos.tags
    ++ [
      (
        if inputs.self ? shortRev then
          inputs.self.shortRev
        else if inputs.self ? dirtyShortRev then
          inputs.self.dirtyShortRev
        else
          "dirty"
      )
    ]
  );

  nixpkgs.overlays = [
    (final: prev: {
      inherit (lixPackageSets)
        nixpkgs-review
        nix-eval-jobs
        nix-fast-build
        colmena
        ;
    })
  ];

  nix = {
    package = lixPackageSets.lix;

    # Pin flake inputs to the registry
    registry = (builtins.mapAttrs (_name: input: { flake = input; }) inputs) // {
      n.flake = inputs.nixpkgs;
      u.flake = inputs.nixpkgs-unstable;
    };

    distributedBuilds = true;

    gc = {
      automatic = true;
      dates = "weekly";
      options = "--delete-older-than 30d";
      persistent = true;
    };

    settings = {
      allowed-users = [
        "@wheel"
        "builder"
      ];
      auto-optimise-store = true;
      builders-use-substitutes = true;
      connect-timeout = 3;
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      keep-going = true;
      # Pin flake inputs as channels (for backwards compatibility with nix2 cli)
      nix-path = lib.mapAttrsToList (name: input: "${name}=${input}") inputs;
      secret-key-files = "/var/lib/nix/private-key";
    };

    extraOptions = ''
      !include /var/lib/nix/access-tokens
    '';
  };

  systemd = {
    services.nix-daemon = {
      serviceConfig = {
        Slice = "system-nix.slice";
        StateDirectory = "nix";
      };

      preStart = ''
        (
          cd /var/lib/nix
          if [ ! -e private-key ] || [ ! -e public-key ]; then
            ${config.nix.package}/bin/nix-store --generate-binary-cache-key \
              ${config.networking.hostName} private-key public-key
          fi
        )
      '';
    };

    slices.system-nix.sliceConfig = lib.mkIf config.systemd.oomd.enable {
      ManagedOOMMemoryPressure = "kill";
      ManagedOOMMemoryPressureLimit = lib.mkDefault "80%";
    };
  };

  programs.git.enable = true;
}
