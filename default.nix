{ lib, trivialBuild, request }:

trivialBuild {
  pname = "ebsky";
  version = "0.1.0";

  src = ./.;

  packageRequires = [ request ];

  meta = {
    description = "A Bluesky (AT Protocol) client for Emacs";
    license = lib.licenses.gpl3Plus;
    maintainers = [ ];
  };
}
