{
  config,
  lib,
  pkgs,
  ...
}: let
  # The profile made by hand in February 2026; home-manager takes it over
  # where it lies instead of starting a new one beside it.
  profilePath = "zb0stuuw.default";

  # Add-ons, by their ID.  Firefox fetches each from addons.mozilla.org
  # (AMO answers for an ID as it does for a slug) when it is missing; one
  # that is installed is left as it is.  "normal_installed": can be switched
  # off in about:addons, not removed there.
  #
  # Not on AMO, so still by hand: Bypass Paywalls Clean (magnolia@12.34),
  # Spookfox (spookfox@bitspook.in), Notion Web Clipper.  Installed but
  # switched off, so not listed: NoScript, Bitwarden, 1Password Beta.
  addons = {
    "uBlock0@raymondhill.net" = "uBlock Origin";
    "tridactyl.vim@cmcaine.co.uk" = "Tridactyl (rc: home/tridactyl.nix)";
    "brotab_mediator@example.org" = "BroTab (manifest: home/launchers.nix)";
    "{3c078156-979c-498b-8990-85f7987dd929}" = "Sidebery";
    "{c2c003ee-bd69-42a2-b0e9-6f34222cb046}" = "Auto Tab Discard";
    "addon@darkreader.org" = "Dark Reader";
    "{d634138d-c276-4fc8-924b-40a0ea21d284}" = "1Password";
    "vpn@proton.ch" = "Proton VPN";
    "search@kagi.com" = "Kagi Search (brings its own search engine)";
    "{74145f27-f039-47ce-a470-a662b129930a}" = "ClearURLs";
    "sponsorBlocker@ajay.app" = "SponsorBlock";
    "{531906d3-e22f-4a6c-a102-8057b88a1a63}" = "SingleFile";
    "{d07ccf11-c0cd-4938-a265-2a4d6ad01189}" = "Web Archives";
    "{c5867acc-54c9-4074-9574-04d8818d53e8}" = "Livemarks";
    "{b11bea1f-a888-4332-8d8a-cec2be7d24b9}" = "Snowflake";
    "floccus@handmadeideas.org" = "floccus bookmarks sync";
    "jordanlinkwarden@gmail.com" = "Linkwarden";
    "languagetool-webextension@languagetool.org" = "LanguageTool";
    "chrome-gnome-shell@gnome.org" = "GNOME Shell integration";
    "de-DE@dictionaries.addons.mozilla.org" = "German dictionary";
    "de-AT@dictionaries.addons.mozilla.org" = "German dictionary (Austria)";
    "de-CH@dictionaries.addons.mozilla.org" = "German dictionary (Switzerland)";
  };

  amo = id: "https://addons.mozilla.org/firefox/downloads/latest/${id}/latest.xpi";
in
  # The modules are shared by every user of the host; the profile is wap's.
  lib.mkIf (config.home.username == "wap") {
    # Firefox: profile list, preferences, search engines and the set of add-ons.
    #
    # What stays in the profile, by hand: what each add-on stores (uBlock's
    # lists, Sidebery's panels, Dark Reader's sites: IndexedDB, written by the
    # add-on only), the toolbar layout, bookmarks (floccus syncs them), logins.
    # Tridactyl is the exception, it reads a file: home/tridactyl.nix.
    programs.firefox = {
      enable = true;
      # The wrapper is built again with the policies; the browser is the one
      # of modules/system/desktop.nix.
      package = pkgs.firefox;

      policies.ExtensionSettings =
        builtins.mapAttrs (id: _: {
          installation_mode = "normal_installed";
          install_url = amo id;
        })
        addons;

      profiles = {
        default = {
          id = 0;
          path = profilePath;
          isDefault = true;

          # user.js: read at every start, so a change made in the settings
          # pages to one of these lasts until Firefox is closed.
          settings = {
            # General
            "browser.startup.page" = 3; # open the windows and tabs of last time
            "browser.warnOnQuitShortcut" = false;
            "findbar.highlightAll" = true;
            "intl.locale.requested" = "en-US,de";
            "intl.regional_prefs.use_os_locales" = true;
            "browser.translations.neverTranslateLanguages" = "de,en";
            "media.eme.enabled" = true; # DRM video

            # Vertical tabs, and what the sidebar offers (Sidebery, SingleFile,
            # the chatbot, history, bookmarks, passwords, Bitwarden, Tridactyl).
            "sidebar.verticalTabs" = true;
            "sidebar.main.tools" =
              "{3c078156-979c-498b-8990-85f7987dd929},{531906d3-e22f-4a6c-a102-8057b88a1a63},aichat,history,bookmarks,passwords,{446900e4-71c2-419f-a6a7-df9c091e268b},tridactyl.vim@cmcaine.co.uk";
            "browser.ml.chat.provider" = "https://gemini.google.com";

            # New tab page
            "browser.newtabpage.activity-stream.feeds.topsites" = false;
            "browser.newtabpage.activity-stream.feeds.section.highlights" = true;
            "browser.newtabpage.activity-stream.section.highlights.rows" = 4;
            "browser.newtabpage.activity-stream.section.highlights.includePocket" = false;
            "browser.bookmarks.showMobileBookmarks" = true;

            # Privacy.  "strict" sets the tracking-protection preferences that
            # belong to it itself.  The prefetch and WebRTC ones are set by
            # uBlock Origin, not here.
            "browser.contentblocking.category" = "strict";
            "network.trr.mode" = 5; # no DNS over HTTPS: the system resolver decides

            # Logins live in 1Password.
            "signon.rememberSignons" = false;
            "signon.autofillForms" = false;
            "signon.firefoxRelay.feature" = "enabled";
          };

          # search.json.mozlz4.  Firefox writes that file itself (order, use
          # counts), hence force; an engine added in the settings page is gone
          # after the next switch unless it is added here.  Kagi's engine comes
          # with its add-on.
          search = {
            force = true;
            default = "brave";
            order = [
              "google"
              "bing"
              "ddg"
              "wikipedia"
              "brave"
              "ecosia"
              "perplexity"
              "github"
              "nixos-packages"
              "crates"
            ];
            engines = {
              brave = {
                name = "Brave";
                urls = [
                  {template = "https://search.brave.com/search?q={searchTerms}";}
                  {
                    template = "https://search.brave.com/api/suggest?q={searchTerms}";
                    type = "application/x-suggestions+json";
                  }
                ];
                icon = ./firefox/icons/brave.png;
              };
              github = {
                name = "GitHub";
                urls = [{template = "https://github.com/search?q={searchTerms}";}];
                icon = ./firefox/icons/github.png;
                definedAliases = ["@gh"];
              };
              nixos-packages = {
                name = "NixOS Packages";
                urls = [
                  {template = "https://search.nixos.org/packages?channel=unstable&query={searchTerms}";}
                ];
                icon = ./firefox/icons/nixos-packages.png;
                definedAliases = ["@nix"];
              };
              crates = {
                name = "crates.io";
                urls = [{template = "https://crates.io/search?q={searchTerms}";}];
                icon = ./firefox/icons/crates.png;
                definedAliases = ["crates"];
              };
            };
          };
        };

        # From a Developer Edition once installed; listed so that the profile
        # list stays what it was.
        dev-edition-default = {
          id = 1;
          path = "ba4k462b.dev-edition-default";
        };
      };
    };

    # profiles.ini was written by Firefox before it was managed here.
    home.file.".mozilla/firefox/profiles.ini".force = true;
  }
