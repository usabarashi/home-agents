{
  mkDerivation,
  aeson,
  base,
  bytestring,
  containers,
  dbus,
  directory,
  filepath,
  hspec,
  http-types,
  lib,
  mtl,
  network,
  process,
  servant,
  servant-server,
  sop-core,
  sqlite-simple,
  stm,
  temporary,
  text,
  time,
  unix,
  wai,
  wai-extra,
  warp,
}:
mkDerivation {
  pname = "home-agents-api";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson
    base
    bytestring
    containers
    dbus
    directory
    filepath
    http-types
    mtl
    network
    process
    servant
    servant-server
    sop-core
    sqlite-simple
    stm
    text
    time
    unix
    wai
  ];
  executableHaskellDepends = [
    aeson
    base
    bytestring
    containers
    directory
    filepath
    stm
    text
    time
    unix
    warp
  ];
  testHaskellDepends = [
    aeson
    base
    bytestring
    containers
    dbus
    directory
    filepath
    hspec
    http-types
    network
    process
    sqlite-simple
    stm
    temporary
    text
    time
    unix
    wai
    wai-extra
  ];
  description = "HTTP API core for home-agents";
  license = "unknown";
}
