{ mkDerivation, base, containers, file-embed, lib, stickywebwm, text, src }:
mkDerivation {
  pname = "webmonad-contrib";
  version = "0.1.0.0";
  inherit src;
  libraryHaskellDepends = [ base containers file-embed stickywebwm text ];
  testHaskellDepends = [ base containers stickywebwm text ];
  description = "Composable layouts and site components for stickywebwm";
  license = lib.licenses.mit;
}
