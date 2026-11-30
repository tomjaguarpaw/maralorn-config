{ mkDerivation, aeson, aeson-schemas, async, audio-labels, base
, bluefin, bytestring, containers, directory, exceptions, extra
, filepath, fsnotify, github, http-client, http-types, lib, network
, nonempty-containers, optics, reflex, relude, safe-exceptions, say
, shh, stm, string-interpolate, template-haskell, time
, typed-process, uuid, vikunja-tools, which, witherable, wreq
}:
mkDerivation {
  pname = "status-script";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  enableSeparateDataOutput = true;
  libraryHaskellDepends = [
    aeson aeson-schemas async audio-labels base bluefin bytestring
    containers directory exceptions extra filepath fsnotify github
    http-client http-types network nonempty-containers optics reflex
    relude safe-exceptions say shh stm string-interpolate
    template-haskell time typed-process uuid vikunja-tools which
    witherable wreq
  ];
  executableHaskellDepends = [
    aeson aeson-schemas async audio-labels base bluefin bytestring
    containers directory exceptions extra filepath fsnotify github
    http-client http-types network nonempty-containers optics reflex
    relude safe-exceptions say shh stm string-interpolate
    template-haskell time typed-process uuid vikunja-tools which
    witherable wreq
  ];
  license = "unknown";
}
