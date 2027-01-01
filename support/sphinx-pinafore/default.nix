{ pkgs, PINAFOREVERSIONABC, ... }:
pkgs.python3Packages.buildPythonPackage {
  pname = "sphinx-pinafore";
  version = PINAFOREVERSIONABC;
  pyproject = true;
  src = ./.;
  build-system = [ pkgs.python3Packages.setuptools ];
  dependencies = [ pkgs.python3Packages.sphinx ];
  postPatch = ''
    echo "${PINAFOREVERSIONABC}" > VERSION
  '';
  pythonImportsCheck = [ "sphinx_pinafore" ];
}
