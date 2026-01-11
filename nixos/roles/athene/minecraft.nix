{ config, ... }:
{
  services.minecraft-server = {
    enable = true;
    eula = true;
    openFirewall = true; # Opens the port the server is running on
    declarative = true;
    whitelist = {
      # This is a mapping from Minecraft usernames to UUIDs. You can use https://mcuuid.net/ to get a Minecraft UUID for a username
      Maralorn = "5619b40c-22da-46ca-80d2-ff482483ab07";
      Eskarina44 = "ab48c148-1658-49dc-acdd-3525a6f6664c";

    };
    serverProperties = {
      max-players = 5;
      motd = "Minecraft server für Claire und Swantje";
      white-list = true;
    };
    jvmOpts = "-Xms2048M -Xmx4096M";
  };
  environment.persistence.snapshoted.directories = [ config.services.minecraft-server.dataDir ];

}
