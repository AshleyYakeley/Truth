{ pkgs
, PINAFOREVERSION
, examples
, scriptLibrary
, branding
, pygments-lexer
, sphinx-pinafore
, pinadataPackage
, pinadocPackage
, pinaforePackage
, ...
}:
let
  modules = [ "pinafore" "media" "gnome" "UILib" ];
  python = pkgs.python3.withPackages (ps: [
    ps.sphinx
    ps.myst-parser
    ps.sphinx-rtd-theme
    pygments-lexer
    sphinx-pinafore
  ]);
in
  pkgs.runCommand "Pinafore website"
    {
      nativeBuildInputs = [ pkgs.imagemagick pkgs.librsvg python pinadataPackage pinadocPackage pinaforePackage ];
      LANG = "C.UTF-8";
    }
  ''
    # source
    cp -r ${./.}/. .

    # Parse and type-check the documentation snippets before building the site.
    bash -e ./check-snippets

    # library
    mkdir -p library
    ${pkgs.lib.concatMapStringsSep "\n" (module: ''
      pinadoc --json ${pkgs.lib.escapeShellArg (builtins.replaceStrings [ "." ] [ "/" ] module)} --include ${scriptLibrary} > library/${module}.json
      printf '# %s\n\n```{pinafore:automodule} %s.json\n```\n' \
        ${pkgs.lib.escapeShellArg (if module == "pinafore" then "Built In" else ''import "${module}"'')} \
        ${pkgs.lib.escapeShellArg module} > library/${module}.md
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
