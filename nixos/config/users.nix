{
  config,
  pkgs,
  username,
  ...
}:
{
  users.mutableUsers = false;
  users.users.${username} = {
    isNormalUser = true;
    # Fixed so files under /persist keep their owner across reinstalls.
    uid = 1000;
    hashedPasswordFile = config.sops.secrets.take-hashed-password.path;
    extraGroups = [
      "networkmanager"
      "wheel"
      "video"
      "audio"
    ];
    openssh.authorizedKeys.keys = [
      "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAACAQDFXITy89sddaQf/ErPhhUIoCK/XInf2fGRqNM1L4l8qjvMQDwMOQSJlktornuHiIPj5K9O+XOcxQBFgec+jfmK767Ajk6Z4tAONhwoNZ5SeDVsBldf6YMcSoFNg6IwiCTshTLZuDuBFyE6wkD8xdK5WxoQnR389Yd28/KswAQwTm64DQPAtf7+4IL/j4UQqpbEEyY46jVosNtezDfIbKYyFTuB8N3qJKCIlvUli8p6FpV7Q5LsniLdgC7y0giUZGfjCft6zIYnOFKQKLaH1bhj6PtTku7g27PJjLDRCt/p6x8Tqiqy288prZBMUSxCkHOqH40IyMVU2D6L5sv3S6LUsyBOZ3rQzQ/Wy4PaGhvIxbfes8EdK4agM0xsWltAkgg4ioy8G+tGwCMJnPRTAEgQdc98l27y9+5jz4s5GArrNV/ZO3QNQ2OW9mirwBMrpoGH7WhcAueBP1oCF7RpkRYu/siSGIWpkIAprLUjUHJ1/fBaJaOwJcRoVovsjVA1Byk5hyLE00MIFLnGryDteeFebeWga6xPvXwTR9kTG8u0WA5K82gylCy/zSa+7gdu2q87FZ92tvChUtFyYs9woXaMmOdphnyThY4txe3Pt6pYI+3Lsuxvo7dkqLOmuTsHqRKeCutvT15ksxc1+rmpgsWcGD09x1btSXgtV8AHa1eRuQ=="
    ];
    shell = pkgs.fish;
    packages = with pkgs; [
      alsa-utils
      pavucontrol
      qpwgraph
    ];
  };
}
