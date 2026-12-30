{
  config,
  lib,
  pkgs,
  ...
}:
let
  volumeSyncthing = "/media/vol_1";
  publicSSHKeys = [
    "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIE3KLmITLqzVBObYvVrzQGrCo1NMA69ptC8FO+Glvwaf coba"
  ];
in

{
  imports = [
    ./hardware-configuration.nix
    ./disko-config.nix
  ];
  boot.loader.grub.enable = true;
  networking.hostName = "serba";
  time.timeZone = "Europe/Amsterdam";

  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];

  nixpkgs.config.allowUnfree = true;

  fileSystems.${volumeSyncthing} = {
    device = "/dev/disk/by-uuid/473f8415-6796-4a74-95bc-729879e562d2";
    fsType = "ext4";
  };

  users.users.coba = {
    isNormalUser = true;
    extraGroups = [ "wheel" ];
    linger = true;
    openssh.authorizedKeys.keys = publicSSHKeys;
    initialHashedPassword = "$y$j9T$WAs6YSAnCkRtfcVRCtSim1$ccd88Zml3nw024IXcR02E1IkKvw.ddDs09ERfSo37W8"; # cottage-core
  };

  users.users.root = {
    openssh.authorizedKeys.keys = publicSSHKeys;
  };

  services.openssh = {
    enable = true;
    settings = {
      PasswordAuthentication = false;
      KbdInteractiveAuthentication = false;
      PermitRootLogin = "yes";
      AllowUsers = [
        "coba"
        "root"
      ];
    };
  };

  nix.gc = {
    automatic = true;
    dates = "weekly";
    options = "--delete-older-than 7d";
  };

  programs.neovim = {
    enable = true;
    defaultEditor = true;
  };

  users.defaultUserShell = pkgs.zsh;

  programs.zsh = {
    enable = true;
    promptInit = "";
    enableCompletion = true;
    interactiveShellInit = ''
      bindkey -v
      PS1="%B%F{yellow}%n@%m %~ \$%f%b "

      zle-keymap-select() {
        if [[ $KEYMAP == vicmd ]]; then
          echo -ne '\e[2 q'  # block cursor
        else
          echo -ne '\e[6 q'  # line cursor
        fi
      }
      zle -N zle-keymap-select

      zle-line-init() {
        echo -ne '\e[6 q'  # line cursor on new prompt
      }
      zle -N zle-line-init
    '';
  };

  services.syncthing = {
    enable = true;
    user = "coba";
    dataDir = volumeSyncthing;
  };

  services.tailscale = {
    enable = true;
    openFirewall = true;
  };

  # Trust the tailnet as a whole instead of opening ports one by one.
  networking.firewall.trustedInterfaces = [ "tailscale0" ];

  services.paseo = {
    enable = true;
    package = pkgs.paseo;
    user = "coba";
    group = "users";
    listenAddress = "0.0.0.0";
    hostnames = [ "serba" ];
    relay.enable = false;
  };

  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
    users.coba = import ./home.nix;
  };

  system.stateVersion = "25.05";
}
