_: {
  # Tridactyl's configuration, and the bridge that lets Emacs ask Firefox for
  # things (home/doom/lisp/+firefox.el).  The extension itself and its native
  # messenger are installed by hand (the messenger: tridactyl-native in
  # hosts/thinkpad/thinkpad-packages.nix, registered with :nativeinstall).
  #
  # force: both files existed before they were managed here.
  home.file = {
    ".config/tridactyl/tridactylrc" = {
      source = ./tridactyl/tridactylrc;
      force = true;
    };
    # One source for Emacs and Firefox: it lives beside the Lisp that talks to it.
    ".config/tridactyl/emacs-bridge.js" = {
      source = ./doom/lisp/+firefox-bridge.js;
      force = true;
    };
  };
}
