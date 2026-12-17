{ pkgs }:
pkgs.buildNpmPackage {
  pname = "home-agents-mcp-adapter";
  version = "0.1.0";
  src = ../mcp-adapter;
  npmDepsHash = "sha256-zNCdEjicsMuGwyi2PItVMrptfN2xv9cuNjH4F7PsIUE=";
  nativeBuildInputs = [ pkgs.makeWrapper ];
  npmBuildScript = "build";
  installPhase = ''
    runHook preInstall
    npm prune --omit=dev
    mkdir -p $out/lib $out/bin
    cp -r dist $out/lib/dist
    cp package.json $out/lib/package.json
    cp -r node_modules $out/lib/node_modules
    makeWrapper ${pkgs.nodejs_22}/bin/node $out/bin/home-agents-mcp-adapter \
      --add-flags "$out/lib/dist/src/main.js"
    runHook postInstall
  '';
}
