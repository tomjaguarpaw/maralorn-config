{
  config,
  lib,
  mylib,
  pkgs,
  ...
}:
let
  port = 3798;
  restartSec = 10;
  manifest = builtins.toFile "app.webmanifest" (
    builtins.toJSON {
      name = "Inbox";
      short_name = "Inbox";
      start_url = "/";
      display = "standalone";
      theme_color = "#070d18";
      background_color = "#070d18";
      icons =
        map
          (size: {
            src = "/icons/${toString size}.png";
            sizes = "${toString size}x${toString size}";
            type = "image/png";
            purpose = "any maskable";
          })
          [
            192
            512
          ];
    }
  );
  webapp = pkgs.runCommand "inbox-webapp" { nativeBuildInputs = [ pkgs.librsvg ]; } ''
    mkdir -p $out/icons
    cp ${manifest} $out/app.webmanifest
    for size in 192 512; do
      rsvg-convert -w $size -h $size ${./inbox-icon.svg} -o $out/icons/$size.png
    done
  '';
in
{
  systemd.services.inbox = {
    wantedBy = [ "multi-user.target" ];
    description = "inbox";
    serviceConfig = {
      User = "maralorn";
      ExecStart = "${lib.getExe pkgs.inbox} ${toString port}";
      Restart = "always";
      RestartSec = restartSec;
    };
    unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
  };
  services.nginx.virtualHosts.${config.myOptions.local.virtualHosts.inbox}.locations = {
    "/".proxyPass = "http://127.0.0.1:${toString port}";
    "= /events" = {
      proxyPass = "http://127.0.0.1:${toString port}";
      extraConfig = "proxy_buffering off;";
    };
    "= /app.webmanifest".root = webapp;
    "/icons/".root = webapp;
    "/fonts/".alias = "${pkgs.b612}/share/fonts/truetype/";
    "/fonts/libertinus/".alias = "${pkgs.libertinus}/share/fonts/opentype/";
  };
}
