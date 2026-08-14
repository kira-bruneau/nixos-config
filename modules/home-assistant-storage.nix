{
  config,
  lib,
  pkgs,
  ...
}:

let
  inherit (lib)
    mapAttrsToList
    mkIf
    mkOption
    types
    ;

  cfg = config.services.home-assistant;
  storageFormat = pkgs.formats.json { };
in
{
  options.services.home-assistant.storage = mkOption {
    type = types.attrsOf (
      types.submodule (
        {
          name,
          ...
        }:
        {
          freeformType = storageFormat.type;
          options = {
            version = mkOption {
              type = types.number;
              description = "Major version of storage format";
            };

            minor_version = mkOption {
              type = types.number;
              description = "Minor version of storage format";
            };

            key = mkOption {
              type = types.str;
              default = name;
              internal = true;
            };

            data = mkOption {
              type = storageFormat.type;
              description = "JSON blob of stored data";
            };
          };
        }
      )
    );
    default = { };
    description = "Declarative configuration of storage files";
  };

  config = mkIf (cfg.enable && cfg.storage != { }) {
    systemd.services.home-assistant.preStart = ''
      mkdir -p .storage
      ${builtins.concatStringsSep "" (
        mapAttrsToList (name: config: ''
          rm -f .storage/${name}
          ln -s ${storageFormat.generate name config} .storage/${name}
        '') cfg.storage
      )}
    '';
  };
}
