{pkgs, ...}: {
  imports = [
    ./common.nix
    ./doom.nix
  ];

  home.username = "cypl0x";

  # The agents on inari run as this user. Claude Code's plugin hooks are node
  # scripts; without node every prompt there reported "UserPromptSubmit hook
  # failed: node: command not found".
  home.packages = [pkgs.nodejs_24];

  # Override git config if needed (though it matches the common default)
  programs.git = {
    settings = {
      user.name = "Wolfhard Prell";
      user.email = "mail@wolfhard.net";
    };
  };
}
