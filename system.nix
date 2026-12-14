{
  hostname,
  inputs,
  pkgs,
  username,
  ...
}:
{
  fonts = {
    packages = with pkgs; [
      nerd-fonts.roboto-mono
    ];
  };

  networking = {
    computerName = hostname;
    hostName = hostname;
    localHostName = hostname;
  };

  programs.zsh.enableGlobalCompInit = false;

  security.pam.services.sudo_local.touchIdAuth = true;

  system = {
    # other settings not easy to set in darwin:
    # caps lock -> esc
    # trackpad tap to click

    configurationRevision = inputs.self.rev or inputs.self.dirtyRev or null;

    defaults = {
      controlcenter.BatteryShowPercentage = true;
      CustomUserPreferences = {
        "com.apple.desktopservices" = {
          DSDontWriteNetworkStores = true;
          DSDontWriteUSBStores = true;
        };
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
          "/Users/${username}/Applications/Home Manager Apps/Ghostty.app"
          "/Applications/Spotify.app"
        ];
        show-recents = false;
        tilesize = 40;

        wvous-bl-corner = 1;
        wvous-br-corner = 1;
        wvous-tl-corner = 1;
        wvous-tr-corner = 1;
      };
      hitoolbox.AppleFnUsageType = "Do Nothing";
      finder = {
        AppleShowAllExtensions = true;
        NewWindowTarget = "Desktop";
        ShowPathbar = true;
        ShowStatusBar = true;
      };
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
      };
      screencapture.location = "~/Downloads";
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

  users.users.${username}.home = "/Users/${username}";
}
