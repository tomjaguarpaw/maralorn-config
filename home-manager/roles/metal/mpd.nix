{
  pkgs,
  config,
  ...
}:
let
  audio_dir = "${config.home.homeDirectory}/media/audio";
  playlist_dir = "${audio_dir}/playlists";
in
{
  systemd.user.services.mpd.Service.Restart = "on-failure";
  services = {
    mpd = {
      extraConfig = ''
        audio_output {
          type "pipewire"
          name "PipeWire"
        }
      '';
      enable = true;
      enableSessionVariables = false;
      musicDirectory = audio_dir;
      playlistDirectory = playlist_dir;
      network.listenAddress = "::";
    };
  };
  home = {
    file.".ncmpcpp/config".text = ''
      ask_before_clearing_playlists=no
      mouse_support = yes
      song_columns_list_format = "(24)[red]{a} $R(48)[blue]{t} (24)[green]{b} (4)[magenta]{l}"
      playlist_display_mode = columns
      search_engine_display_mode = columns
      browser_display_mode = columns
      user_interface = alternative
    '';
    packages = [ pkgs.ncmpcpp ];
  };
}
