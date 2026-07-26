{ pkgs, config, ... }:
let
  makeUnlocker =
    {
      name,
      hostName,
      pubKey,
      # When set, the disk passphrase is fetched from rbw and piped in.
      # When null, you are dropped into an interactive prompt to type it.
      passwordName ? null,
    }:
    let
      knownHosts = pkgs.writeText "KnownBootHosts" "${hostName} ${pubKey}";
      sshCommon = "ssh -4 root@${hostName} -o UserKnownHostsFile=${knownHosts} -o GlobalKnownHostsFile=/dev/null -o StrictHostKeyChecking=yes";
    in
    pkgs.writeShellScriptBin "unlock-${name}" ''
      echo "Waiting for host to come up";
      while true; do
        echo -n .
        ${pkgs.iputils}/bin/ping -4 ${hostName} -c 1 -w 1 > /dev/null && break;
        sleep 1s;
      done;
      echo
      echo "Ping successful; Entering disk encryption password"
      ${
        if passwordName == null then
          "${sshCommon} -t systemctl default"
        else
          "${config.programs.rbw.package}/bin/rbw get ${passwordName} | ${sshCommon} -o RequestTTY=force 'stty -echo; systemctl default'"
      }
    '';
  unlocker = [
    {
      name = "hera";
      hostName = "hera.maralorn.de";
      pubKey = "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABAQCHkqWlFLtmIlTSKahr2PcL++K75YgfsSU6jwVYW5df3JCkowu/M16SIBxABxYSQrKej5uIz/OFCjqSxHJQ8D5wSYBvn2gYr/BbBcz4rfIJmZ55Od2jckaqlj/M8TtkuPPhsQG7S730vXxK5hbMT8iW5WWv8sIKY/WtaRbZOFMX/53WCLEHtnMu5zFJFWf92+mjIHSLyW8ggl1m525RUiaAfCge2vnuzIFq4kUqJxaWzxIvEWIncKWN10K/HMvdI+yOtbSen41uKedwSFhUFs3xHy1mJddYOrlcJQPt5zuuffZ/nTDVXMZoh5QNwg8ZlkkueVChaS1Y5STjb7cem1Mt";
      passwordName = "hera.maralorn.de disk";
    }
    {
      name = "athene";
      hostName = "athene.local.maralorn.de";
      pubKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFr2XaL1wJwPJOaFV65cKzEWBrp8rv1yX5trbyuGEOwe";
    }
  ];
in
{
  home.packages = map makeUnlocker unlocker;
}
