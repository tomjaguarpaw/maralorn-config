{ mkDerivation, aeson, ansi-terminal, async, base, bluefin
, bluefin-internal, containers, dependent-sum, exceptions
, haskeline, jsaddle, jsaddle-warp, lib, optics, primitive
, profunctors, ref-tf, reflex, reflex-dom-core, relude, say
, string-interpolate, template-haskell, text, time, typed-process
, unliftio, witch, witherable, wreq
}:
mkDerivation {
  pname = "bluefin-reflex";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [
    aeson ansi-terminal async base bluefin bluefin-internal containers
    dependent-sum exceptions haskeline jsaddle jsaddle-warp optics
    primitive profunctors ref-tf reflex reflex-dom-core relude say
    string-interpolate template-haskell text time typed-process
    unliftio witch witherable wreq
  ];
  license = "unknown";
}
