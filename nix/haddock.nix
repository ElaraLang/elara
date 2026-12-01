{ pkgs, elara }:
pkgs.runCommand "elara-haddock" { } ''
  cp -r ${elara.doc}/share/doc/elara/html $out
''
