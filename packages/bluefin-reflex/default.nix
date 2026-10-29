{ mkDerivation, aeson, ansi-terminal, async, base
, base64-bytestring, bluefin, bluefin-internal, bytestring
, containers, dependent-sum, doctest-parallel, exceptions
, haskeline, http-types, jsaddle, jsaddle-dom, jsaddle-warp, lib
, lucid2, optics, primitive, profunctors, ref-tf, reflex
, reflex-dom-core, relude, say, stm, string-interpolate
, template-haskell, text, time, typed-process, unix, unliftio, wai
, warp, witch, witherable, wreq
}:
mkDerivation {
  pname = "bluefin-reflex";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [
    aeson ansi-terminal async base base64-bytestring bluefin
    bluefin-internal bytestring containers dependent-sum exceptions
    haskeline http-types jsaddle jsaddle-dom jsaddle-warp lucid2 optics
    primitive profunctors ref-tf reflex reflex-dom-core relude say stm
    string-interpolate template-haskell text time typed-process unix
    unliftio wai warp witch witherable wreq
  ];
  testHaskellDepends = [ base doctest-parallel relude ];
  license = "unknown";
}
