{
  lib,
  pkgs,
  ...
}: {
  # Timezone
  time.timeZone = lib.mkDefault "Europe/Rome";

  # Locale
  i18n.defaultLocale = "en_US.UTF-8";
  i18n.extraLocaleSettings = {LC_TIME = "en_GB.UTF-8";};

  # Console settings
  console = {
    earlySetup = true;
    font = "Lat2-Terminus16";
    keyMap = "us-acentos";
    packages = [pkgs.terminus_font];
  };
}
