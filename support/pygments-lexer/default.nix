{ pkgs
, PINAFOREVERSIONABC
, syntaxDataFile
, ...
}:
pkgs.runCommand "pinafore-pygments-lexer-${PINAFOREVERSIONABC}"
  {
    nativeBuildInputs = [ (pkgs.python3.withPackages (ps: [ ps.build ps.setuptools ])) ];
  }
  ''
    mkdir pinafore_lexer
    cp ${./pyproject.toml} pyproject.toml
    cp ${./pinafore_lexer/__init__.py} pinafore_lexer/__init__.py
    cp ${syntaxDataFile} pinafore_lexer/syntax-data.json
    echo "${PINAFOREVERSIONABC}" > VERSION
    python3 -m build --no-isolation --outdir "$out"
  ''
