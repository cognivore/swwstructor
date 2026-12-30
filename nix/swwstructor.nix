# Checked-in cabal2nix derivation for swwstructor (library + server executable +
# test-suite). `src` and `stickywebwm` are supplied by the flake. The test suites run during the check phase.
{ mkDerivation, base, bytestring, containers, crypton, directory
, filepath, HsYAML, http-client, http-client-tls, http-types, lib
, memory, mtl, network, process, scotty, stickywebwm, text, time, wai
, wai-extra, warp, src, webmonad-contrib, file-embed, unix
}:
mkDerivation {
  pname = "swwstructor";
  version = "0.1.0.0";
  inherit src;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [ base bytestring containers mtl stickywebwm text webmonad-contrib ];
  executableHaskellDepends = [
    base bytestring containers crypton directory filepath HsYAML
    http-client http-client-tls http-types memory mtl network process scotty
    stickywebwm text time wai wai-extra warp file-embed unix
  ];
  testHaskellDepends = [ base bytestring containers crypton directory filepath HsYAML http-client http-types memory mtl process scotty stickywebwm text time wai wai-extra warp file-embed unix ];
  description = "A single-tenant website constructor on the stickywebwm layout engine";
  license = lib.meta.getLicenseFromSpdxId "MIT";
  mainProgram = "swwstructor-server";
}
