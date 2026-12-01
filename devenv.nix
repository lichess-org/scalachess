{
  pkgs,
  lib,
  config,
  inputs,
  ...
}:

{
  languages = {
    javascript = {
      enable = true;
      pnpm.enable = true;
    };
    scala = {
      enable = true;
      sbt.enable = true;
    };
  };
}
