_final: prev: {
  wgautomesh = prev.wgautomesh.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [ ./additive-allowed-ips.patch ];
  });
}
