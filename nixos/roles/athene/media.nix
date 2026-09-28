let
  root = "/disk/persist/media";
  ottRoot = "${root}/ott";
in
{
  users.groups.ott.members = [
    "maralorn"
    "eskarina"
  ];

  systemd.tmpfiles.rules = [
    "d ${root} 0755 root root - -"
    "d ${root}/maralorn 0700 maralorn users - -"
    "d ${root}/eskarina 0700 eskarina users - -"
    "d ${ottRoot} 2770 root ott - -"
    "a ${ottRoot} - - - - default:user::rwx,default:group::rwx,default:other::---"
  ];
}
