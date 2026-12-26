{ pkgs, ... }:
{
  imports = [
    ./awscli
  ];

  home.packages = with pkgs; [
    kubectl
    docker-client
  ];
}
