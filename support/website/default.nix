{ pkgs
, PINAFOREVERSION
, PINAFOREVERSIONABC
, examples
, scriptLibrary
, branding
, pygments-lexer
, pinadataPackage
, pinadocPackage
, ...
}:
let
  modules = [ "pinafore" "media" "gnome" "UILib" ];
  python = pkgs.python3.withPackages (ps: [
    ps.sphinx
    ps.myst-parser
    ps.sphinx-rtd-theme
    (ps.buildPythonPackage {
      pname = "pinafore-lexer";
      version = PINAFOREVERSIONABC;
      format = "wheel";
      src = "${pygments-lexer}/pinafore_lexer-${PINAFOREVERSIONABC}-py3-none-any.whl";
      dependencies = [ ps.pygments ];
    })
  ]);
in
  pkgs.runCommand "Pinafore website"
    {
      nativeBuildInputs = [ pkgs.imagemagick pkgs.librsvg python pinadataPackage pinadocPackage ];
      LANG = "C.UTF-8";
    }
  ''
    # source
    cp -r ${./.}/. .

    # library
    mkdir -p library
    ${pkgs.lib.concatMapStringsSep "\n" (module: ''
      pinadoc ${pkgs.lib.escapeShellArg (builtins.replaceStrings [ "." ] [ "/" ] module)} --include ${scriptLibrary} > library/${module}.md
    '') modules}

    # infix operators
    mkdir -p generated
    pinadata --infix > generated/infix.md
    pinadata --infix-type > generated/type-infix.md

    # images
    mkdir -p generated/img
    cp img/information.png generated/img/information.png
    rsvg-convert -w 200 -h 200 ${branding}/logo.svg -o generated/img/logo.png
    rsvg-convert -w 32 -h 32 ${branding}/logo.svg -o generated/img/favicon.png
    magick generated/img/favicon.png -background transparent generated/img/favicon.ico

    # examples
    mkdir -p generated/examples
    cp ${examples}/* generated/examples/

    # build
    mkdir $out
    sphinx-build -D release=${pkgs.lib.escapeShellArg PINAFOREVERSION} -D myst_substitutions.PINAFOREVERSION=${pkgs.lib.escapeShellArg PINAFOREVERSION} -W --keep-going -b dirhtml . $out/dirhtml
  ''
