{
  flake.modules.darwin.base =
    { lib, ... }:
    let
      mkExt = short: {
        install_url = "https://addons.mozilla.org/firefox/downloads/latest/${short}/latest.xpi";
        installation_mode = "force_installed";
        private_browsing = true;
      };

      mkPrefs = lib.mapAttrs (_: v: { Value = v; });
    in
    {
      homebrew.casks = [ "firefox" ];

      system.defaults.CustomUserPreferences."org.mozilla.firefox" = {
        EnterprisePoliciesEnabled = true;

        # AI & Generative Features
        AIControls = {
          Default.Value = "blocked";
          Translations.Value = "blocked";
          PDFAltText.Value = "blocked";
          SmartTabGroups.Value = "blocked";
          LinkPreviewKeyPoints.Value = "blocked";
          SidebarChatbot.Value = "blocked";
          SmartWindow.Value = "blocked";
        };

        GenerativeAI = {
          Enabled = false;
          Chatbot = false;
          LinkPreviews = false;
          TabGroups = false;
        };

        # Privacy, Accounts & Autofill
        AutofillAddressEnabled = false;
        AutofillCreditCardEnabled = false;
        DisableFirefoxAccounts = true;
        DisableFirefoxStudies = true;
        DisableFormHistory = true;
        DisableTelemetry = true;
        IPProtectionAvailable = false;
        OfferToSaveLogins = false;
        OfferToSaveLoginsDefault = false;
        PasswordManagerEnabled = false;

        DNSOverHTTPS = {
          Enabled = true;
          ProviderURL = "https://mozilla.cloudflare-dns.com/dns-query";
        };

        EnableTrackingProtection = {
          Value = true;
          Category = "strict";
        };

        # UI, Homepage & Search
        DisplayBookmarksToolbar = "never";
        DisplayMenuBar = "default-off";
        DontCheckDefaultBrowser = true;
        ExtensionRecommendations = false;
        Homepage.StartPage = "none";
        NewTabPage = false;
        NoDefaultBookmarks = true;
        OverrideFirstRunPage = "";
        OverridePostUpdatePage = "";
        ShowHomeButton = false;
        SkipTermsOfUse = true;

        FirefoxHome = {
          Highlights = false;
          Pocket = false;
          Search = false;
          Snippets = false;
          SponsoredPocket = false;
          SponsoredTopSites = false;
          TopSites = false;
          Weather = false;
        };

        FirefoxSuggest = {
          WebSuggestions = false;
          SponsoredSuggestions = false;
          ImproveSuggest = false;
        };

        SearchEngines = {
          Default = "DuckDuckGo";
          Remove = [
            "Bing"
            "eBay"
            "Google"
            "Perplexity"
            "Wikipedia (en)"
          ];
        };

        # Extensions
        ExtensionSettings = {
          "uBlock0@raymondhill.net" = mkExt "ublock-origin";
          "skipredirect@sblask" = mkExt "skip-redirect";
          "{76ef94a4-e3d0-4c6f-961a-d38a429a332b}" = mkExt "ttv-lol-pro";
        };

        "3rdparty".Extensions."uBlock0@raymondhill.net".adminSettings = {
          userSettings.cloudStorageEnabled = false;
          selectedFilterLists = [
            "adguard-generic"
            "adguard-annoyance"
            "adguard-social"
            "adguard-spyware-url"
            "easylist"
            "easyprivacy"
            "plowe-0"
            "ublock-abuse"
            "ublock-badware"
            "ublock-filters"
            "ublock-privacy"
            "ublock-quick-fixes"
            "ublock-unbreak"
            "urlhaus-1"
          ];
        };

        # about:config Preferences
        Preferences = mkPrefs {
          # Telemetry, Studies & Crash Reporting
          "app.normandy.api_url" = "";
          "app.normandy.enabled" = false;
          "breakpad.reportURL" = "";
          "browser.discovery.enabled" = false;
          "browser.newtabpage.activity-stream.feeds.telemetry" = false;
          "browser.newtabpage.activity-stream.telemetry" = false;
          "browser.tabs.crashReporting.sendReport" = false;
          "datareporting.healthreport.uploadEnabled" = false;
          "datareporting.policy.dataSubmissionEnabled" = false;
          "datareporting.usage.uploadEnabled" = false;
          "toolkit.coverage.endpoint.base" = "";
          "toolkit.coverage.opt-out" = true;
          "toolkit.telemetry.archive.enabled" = false;
          "toolkit.telemetry.bhrPing.enabled" = false;
          "toolkit.telemetry.coverage.opt-out" = true;
          "toolkit.telemetry.enabled" = false;
          "toolkit.telemetry.firstShutdownPing.enabled" = false;
          "toolkit.telemetry.newProfilePing.enabled" = false;
          "toolkit.telemetry.server" = "data:,";
          "toolkit.telemetry.shutdownPingSender.enabled" = false;
          "toolkit.telemetry.unified" = false;
          "toolkit.telemetry.updatePing.enabled" = false;

          # URL Bar, Search & Recommendations
          "browser.ml.enable" = false;
          "browser.newtabpage.activity-stream.asrouter.userprefs.cfr.addons" = false;
          "browser.newtabpage.activity-stream.asrouter.userprefs.cfr.features" = false;
          "browser.newtabpage.activity-stream.default.sites" = "";
          "browser.newtabpage.activity-stream.showSponsoredCheckboxes" = false;
          "browser.places.speculativeConnect.enabled" = false;
          "browser.preferences.moreFromMozilla" = false;
          "browser.search.separatePrivateDefault.ui.enabled" = true;
          "browser.uitour.enabled" = false;
          "browser.urlbar.groupLabels.enabled" = false;
          "browser.urlbar.quicksuggest.enabled" = false;
          "browser.urlbar.speculativeConnect.enabled" = false;
          "browser.urlbar.suggest.addons" = false;
          "browser.urlbar.suggest.amp" = false;
          "browser.urlbar.suggest.quicksuggest" = false;
          "browser.urlbar.suggest.quicksuggest.sponsored" = false;
          "browser.urlbar.suggest.quicksuggest.nonsponsored" = false;
          "browser.urlbar.suggest.realtimeOptIn" = false;
          "browser.urlbar.suggest.sports" = false;
          "browser.urlbar.suggest.topsites" = false;
          "browser.urlbar.suggest.trending" = false;
          "browser.urlbar.suggest.wikipedia" = false;
          "browser.urlbar.suggest.yelp" = false;
          "browser.urlbar.suggest.yelpRealtime" = false;
          "browser.urlbar.trimHttps" = true;
          "browser.urlbar.trending.featureGate" = false;
          "browser.urlbar.untrimOnUserInteraction.featureGate" = true;
          "extensions.getAddons.cache.enabled" = false;
          "extensions.getAddons.showPane" = false;
          "extensions.htmlaboutaddons.recommendations.enabled" = false;

          # Security & Privacy
          "browser.download.manager.addToRecentDocs" = false;
          "browser.formfill.enable" = false;
          "browser.safebrowsing.downloads.remote.enabled" = false;
          "browser.xul.error_pages.expert_bad_cert" = true;
          "dom.security.https_only_mode" = true;
          "dom.security.https_only_mode_error_page_user_suggestions" = true;
          "extensions.enabledScopes" = 5;
          "geo.provider.network.url" = "https://beacondb.net/v1/geolocate";
          "network.auth.subresource-http-auth-allow" = 1;
          "network.dns.disablePrefetch" = true;
          "network.dns.disablePrefetchFromHTTPS" = true;
          "network.http.referer.XOriginTrimmingPolicy" = 2;
          "network.http.speculative-parallel-limit" = 0;
          "network.IDN_show_punycode" = true;
          "network.prefetch-next" = false;
          "pdfjs.enableScripting" = false;
          "permissions.default.desktop-notification" = 2;
          "permissions.default.geo" = 2;
          "permissions.manager.defaultsUrl" = "";
          "privacy.antitracking.isolateContentScriptResources" = true;
          "privacy.globalprivacycontrol.enabled" = true;
          "privacy.userContext.ui.enabled" = true;
          "security.csp.reporting.enabled" = false;
          "security.OCSP.enabled" = 0;
          "security.ssl.treat_unsafe_negotiation_as_broken" = true;
          "security.tls.enable_0rtt_data" = false;
          "signon.formlessCapture.enabled" = false;
          "signon.privateBrowsingCapture.enabled" = false;

          # Performance & Caching
          "browser.cache.disk.enable" = false;
          "browser.privatebrowsing.forceMediaMemoryCache" = true;
          "browser.sessionstore.interval" = 60000;
          "content.notify.interval" = 100000;
          "gfx.canvas.accelerated.cache-size" = 512;
          "gfx.content.skia-font-cache-size" = 20;
          "image.mem.decode_bytes_at_a_time" = 32768;
          "javascript.options.baselinejit.threshold" = 50;
          "media.cache_readahead_limit" = 3600;
          "media.cache_resume_threshold" = 1800;
          "media.memory_cache_max_size" = 65536;
          "network.buffer.cache.count" = 48;
          "network.buffer.cache.size" = 65535;
          "network.dnsCacheExpiration" = 3600;
          "network.http.max-connections" = 1800;
          "network.http.max-persistent-connections-per-server" = 10;
          "network.http.max-urgent-start-excessive-connections-per-host" = 5;
          "network.http.request.max-start-delay" = 5;

          # UI & UX
          "browser.aboutConfig.showWarning" = false;
          "browser.aboutwelcome.enabled" = false;
          "browser.bookmarks.openInTabClosesMenu" = false;
          "browser.compactmode.show" = true;
          "browser.download.open_pdf_attachments_inline" = true;
          "browser.download.start_downloads_in_tmp_dir" = true;
          "browser.menubar.autohide" = true;
          "browser.privateWindowSeparation.enabled" = false;
          "browser.profiles.enabled" = true;
          "browser.startup.homepage_override.mstone" = "ignore";
          "editor.truncate_user_pastes" = false;
          "findbar.highlightAll" = true;
          "full-screen-api.transition-duration.enter" = "0 0";
          "full-screen-api.transition-duration.leave" = "0 0";
          "full-screen-api.warning.timeout" = 0;
        };
      };
    };
}
