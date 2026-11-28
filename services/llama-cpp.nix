{ pkgs, ... }:

{
  services.llama-cpp = {
    enable = true;
    package = pkgs.llama-cpp-vulkan;
  };

  systemd.services.llama-cpp.serviceConfig.Environment = [
    "MESA_SHADER_CACHE_DIR=/var/cache/llama-cpp"
  ];
}
