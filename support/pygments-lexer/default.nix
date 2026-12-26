{ pkgs
, PINAFOREVERSIONABC
, syntaxDataFile
, ...
}:
pkgs.python3Packages.buildPythonPackage {
  pname = "pinafore-pygments-lexer";
  version = PINAFOREVERSIONABC;
  pyproject = true;
  src = ./.;
  build-system = [ pkgs.python3Packages.setuptools ];
  nativeBuildInputs = [ pkgs.python3Packages.build ];
  dependencies = [ pkgs.python3Packages.pygments ];

  postPatch = ''
    cp ${syntaxDataFile} pinafore_lexer/syntax-data.json
    echo "${PINAFOREVERSIONABC}" > VERSION
  '';

  # Keep a source distribution alongside the wheel in the dist output.
  postBuild = ''
    python -m build --sdist --no-isolation --outdir dist
  '';

  pythonImportsCheck = [ "pinafore_lexer" ];
}
