{
  makeHaskellScriptPackages = p: {
    inherit (p)
      HTTP
      aeson
      async
      bluefin
      fdo-notify
      fsnotify
      megaparsec
      postgresql-simple
      prometheus
      relude
      replace-megaparsec
      say
      shh
      string-interpolate
      these
      tidal
      witch
      ;
  };
}
