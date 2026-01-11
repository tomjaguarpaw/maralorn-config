final: _:
let
  inherit (final) pkgs lib;
  homeDir = "/home/maralorn";
  configPath = "${homeDir}/git/config";
  get_hostname = ''
    hostname <- BSC.strip <$> readFileBS "/etc/hostname"
  '';
  get_builders = ''
    builders <- builders_configurator |> captureTrim
  '';
  mode-scripts = {
    set-timer = pkgs.writeShellScriptBin "set-timer" ''
      if ! ${lib.getExe pkgs.jq} . ~/.timers &> /dev/null; then
        echo [] > ~/.timers
      fi
      if [[ "$2" == "" ]]; then
        new_timers=`${lib.getExe pkgs.jq} "map(select(.name != \"$1\"))" ~/.timers`
      else
        new_timers=`${lib.getExe pkgs.jq} "map(select(.name != \"$1\")) + [{name: \"$1\", at:$(${lib.getBin pkgs.coreutils}/bin/date +%s -d "$2")}]" ~/.timers`
      fi
      echo "$new_timers" > ~/.timers
    '';
    archive-nix-path =
      pkgs.writeHaskellScript
        {
          name = "archive-nix-path";
          bins = [
            pkgs.lix
            pkgs.openssh
            pkgs.nix-output-monitor
          ];
        }
        ''
          main = do
            [name,path] <- getArgs <&> \case
               [name] -> [name,"./result"]
               x -> x
            store_path :: String <- nix "path-info" path |> captureLines >>= \case
              [store_path] -> pure $ decodeUtf8 store_path
              x -> say [i|Found no single path to upload: #{x}|] >> exitFailure
            ${get_hostname}
            say [i|Saving to profile #{name} on athene: #{store_path}|]
            when (hostname /= "athene") $ do
              nom "copy" "--to" "ssh://athene" store_path
              nom "copy" "--derivation" "--to" "ssh://athene" store_path
            ssh "athene"
              "nix-env" "--set" store_path "--profile" ([i|/nix/var/nix/profiles/per-user/archive/#{name}|] :: String)
        '';
    updateSystem =
      pkgs.writeHaskellScript
        {
          name = "update-system";
          bins = [
            pkgs.lix
            pkgs.openssh
            pkgs.archive-nix-path
            pkgs.builders-configurator
            pkgs.nix-output-monitor
            pkgs.iputils
          ];
        }
        ''
          deploy :: Maybe String -> IO ()
          deploy remote_host = do
            ${get_hostname}
            let host = fromMaybe (decodeUtf8 hostname) remote_host
                is_remote = host /= decodeUtf8 hostname
            say [i|Building configuration for #{host} …|]
            ${get_builders}
            path <- decodeUtf8 @String <$> (nom ["build", "--builders", [i|@#{builders}|], "--print-out-paths", "--no-link", [i|${configPath}\#nixosConfigurations.#{host}.config.system.build.toplevel|]] |> captureTrim)
            archive_nix_path ([i|config-nixos-#{host}|] :: String) path -- Matching name from CI job
            on_target <- is_remote & \case
              True -> do
                let cmd = ssh ([i|root@#{host}|] :: String)
                when (host /= "athene") do
                  say [i|Uploading configuration to #{host} …|]
                  cmd ["nom","build",path]
                pure cmd
              False -> pure (exe "/run/wrappers/bin/sudo")
            on_target ["nix-env", "-p", "/nix/var/nix/profiles/system", "--set", path]
            on_target [[i|#{path}/bin/switch-to-configuration|], "switch"]

          is_reachable host = do
            ping_result <- tryFailure (ping "-W0.5" "-c1" host &> devNull)
            ping_result & \case
              Left _ -> say [i|#{host} not reachable. skipping.|] >> pure False
              Right _ -> pure True

          main = getArgs >>= \case
            [] -> deploy Nothing
            hosts -> (if hosts == ["all"] then filterM is_reachable ["hephaistos", "zeus", "athene", "hera"] else pure hosts)
              >>= mapM_ (deploy . Just)
        '';
  };
in
mode-scripts // { inherit mode-scripts; }
