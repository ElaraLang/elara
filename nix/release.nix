# settings for published release binaries
{ lib, ... }:
{
  # shrink the built binary
  packages.elara.components.exes.elara.dontStrip = false;
}
