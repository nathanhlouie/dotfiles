{
  config,
  inputs,
  ...
}:
let
  inherit (config.identity) homeDirectory hostname username;
in
{
  flake.modules.darwin.base = {
    networking = {
      computerName = hostname;
      hostName = hostname;
      localHostName = hostname;
      applicationFirewall.enable = true;
    };

    security.pam.services.sudo_local = {
      touchIdAuth = true;
      reattach = true;
    };

    system = {
      configurationRevision = inputs.self.rev or inputs.self.dirtyRev or null;

      keyboard = {
        enableKeyMapping = true;
        remapCapsLockToEscape = true;
      };

      defaults = {
        controlcenter.BatteryShowPercentage = true;

        desktopservices = {
          DSDontWriteNetworkStores = true;
          DSDontWriteUSBStores = true;
        };

        CustomUserPreferences = {
          "com.apple.AdLib" = {
            allowApplePersonalizedAdvertising = false;
          };
        };

        dock = {
          autohide = true;
          launchanim = false;
          mineffect = "scale";
          persistent-apps = [
            "/Applications/Firefox.app"
            "${homeDirectory}/Applications/Home Manager Apps/Ghostty.app"
            "/Applications/Rex.app"
            "/Applications/Spotify.app"
          ];
          show-recents = false;
          tilesize = 40;

          wvous-bl-corner = 1;
          wvous-br-corner = 1;
          wvous-tl-corner = 1;
          wvous-tr-corner = 1;
        };

        finder = {
          AppleShowAllExtensions = true;
          FXDefaultSearchScope = "SCcf";
          FXEnableExtensionChangeWarning = false;
          NewWindowTarget = "Desktop";
          ShowPathbar = true;
          ShowStatusBar = true;
          _FXSortFoldersFirst = true;
        };

        hitoolbox.AppleFnUsageType = "Do Nothing";

        loginwindow = {
          GuestEnabled = false;
        };

        menuExtraClock.Show24Hour = true;

        NSGlobalDomain = {
          AppleICUForce24HourTime = true;
          InitialKeyRepeat = 25;
          KeyRepeat = 2;
          NSAutomaticCapitalizationEnabled = false;
          NSAutomaticDashSubstitutionEnabled = false;
          NSAutomaticInlinePredictionEnabled = false;
          NSAutomaticPeriodSubstitutionEnabled = false;
          NSAutomaticQuoteSubstitutionEnabled = false;
          NSAutomaticSpellingCorrectionEnabled = false;
          NSNavPanelExpandedStateForSaveMode = true;
          NSNavPanelExpandedStateForSaveMode2 = true;
          PMPrintingExpandedStateForPrint = true;
          PMPrintingExpandedStateForPrint2 = true;
          "com.apple.mouse.tapBehavior" = 1;
        };

        screencapture.location = "${homeDirectory}/Downloads";

        trackpad.Clicking = true;

        WindowManager = {
          AutoHide = true;
          EnableStandardClickToShowDesktop = false;
          GloballyEnabled = false;
          HideDesktop = true;
          StageManagerHideWidgets = true;
          StandardHideDesktopIcons = true;
          StandardHideWidgets = true;
        };
      };

      primaryUser = username;
      stateVersion = 6;
    };

    users.users.${username}.home = homeDirectory;
  };

  flake.modules.homeManager.base = {
    # nix-darwin does not write -currentHost defaults yet (nix-darwin#1207, #1721),
    # which macOS requires alongside trackpad.Clicking for Tap to Click.
    targets.darwin.currentHostDefaults.NSGlobalDomain."com.apple.mouse.tapBehavior" = 1;
  };
}
