{
  flake.modules.darwin.base = {
    homebrew.casks = [ "google-chrome" ];

    system.defaults.CustomUserPreferences."com.google.Chrome" = {
      # Privacy & Telemetry
      BlockThirdPartyCookies = true;
      HttpsOnlyMode = "force_enabled";
      MetricsReportingEnabled = false;
      NetworkPredictionOptions = 2;
      SpellCheckServiceEnabled = false;
      UrlKeyedAnonymizedDataCollectionEnabled = false;

      # Passwords & Autofill
      AutofillAddressEnabled = false;
      AutofillCreditCardEnabled = false;
      PasswordManagerEnabled = false;

      # UI
      BookmarkBarEnabled = false;
    };
  };

  flake.modules.homeManager.base = {
    programs.google-chrome = {
      enable = true;
      package = null;
      extensions = [
        "ddkjiahejlhfcafbddmgiahcphecmpfh" # uBlock Origin Lite
        "nngceckbapebfimnlniiiahkandclblb" # Bitwarden
      ];
    };
  };
}
