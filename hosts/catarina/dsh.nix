# DeepSeek harness web UI (`dsh web`) in a private NixOS container.
#
# The container binds its own IP (10.200.0.2) and the host forwards
# port 3080 into it, so dsh never needs a wildcard bind address.
{
  config,
  inputs,
  ...
}:

let
  hostAddress = "10.200.0.1";
  containerAddress = "10.200.0.2";
  port = 3080;
  hostName = config.networking.hostName;
  publicUrl = "http://${hostName}:${toString port}";
  hostStateVersion = config.system.stateVersion;
  hostTimeZone = config.time.timeZone;
in
{
  networking.firewall.allowedTCPPorts = [ port ];

  networking.nat = {
    enable = true;
    externalInterface = "enp3s0";
    internalInterfaces = [ "ve-dsh" ];
  };

  containers.dsh = {
    autoStart = true;
    privateNetwork = true;
    inherit hostAddress;
    localAddress = containerAddress;
    forwardPorts = [
      {
        protocol = "tcp";
        hostPort = port;
        containerPort = port;
      }
    ];
    specialArgs = { inherit inputs; };
    config =
      { ... }:
      {
        imports = [ ../../modules/dsh.nix ];

        nixpkgs.overlays = [ inputs.llm-agents.overlays.shared-nixpkgs ];

        system.stateVersion = hostStateVersion;
        time.timeZone = hostTimeZone;

        services.dsh = {
          enable = true;
          host = containerAddress;
          inherit port publicUrl;
          trustedHosts = [ hostName ];
          openFirewall = true;
          environment = {
            DSH_TELEMETRY_DISABLED = "1";
            DSH_TELEMETRY_MODE = "DISABLED";
          };
        };
      };
  };
}
