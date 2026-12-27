{
  description = "Pinafore";
  inputs =
    {
      self.submodules = true;
      nixpkgs =
        {
          follows = "haskellNix/nixpkgs-2605";
        };

      flake-utils =
        {
          type = "github";
          owner = "numtide";
          repo = "flake-utils";
        };

      haskellNix =
        {
          type = "github";
          owner = "ican-group";
          repo = "haskell.nix";
          inputs.nixpkgs.follows = "nixpkgs";
        };
    };
  outputs = { self, nixpkgs, flake-utils, haskellNix }:
    let
      PINAFOREVERSION = "0.6";
      # must be three numbers, add .0 as necessary
      PINAFOREVERSIONABC = PINAFOREVERSION + ".0";
      supportedSystems =
        [
          "x86_64-linux"
        ];
    in
    flake-utils.lib.eachSystem supportedSystems
      (system:
        let
          overlays = [
            haskellNix.overlay
            (final: prev:
              {
                haskell-nix = prev.haskell-nix //
                  {
                    extraPkgconfigMappings = prev.haskell-nix.extraPkgconfigMappings //
                      {
                        "javascriptcoregtk-6.0" = [ "webkitgtk_6_0" ];
                        "webkitgtk-6.0" = [ "webkitgtk_6_0" ];
                        "webkitgtk-web-process-extension-6.0" = [ "webkitgtk_6_0" ];
                      };
                  };
                pinaforeProject = final.haskell-nix.stackProject
                  {
                    # The Docker bootstrap copies only the flake and a Stack
                    # configuration with no local packages.
                    src =
                      if builtins.pathExists ./Pinafore/pinafore-app/package.yaml
                      then mkConfiguredSource defaultPinaforePackageList
                      else ./.;
                    evalSystem = "x86_64-linux";
                    ignorePackageYaml = true;
                    # Remove once input-output-hk/haskell.nix#2572 is fixed.
                    pkg-def-extras = [{ packages.hgg.revision = null; }];
                    modules =
                      [
                        ({ lib, options, ... }:
                          let
                            packageOptions = options.packages or { };
                            hasPackage = name: builtins.hasAttr name packageOptions;
                            packageSettings =
                              {
                                "unix" =
                                  {
                                    flags."os-string" = true;
                                  };
                                "directory" =
                                  {
                                    flags."os-string" = true;
                                  };
                                "process" =
                                  {
                                    flags."os-string" = true;
                                  };
                                "file-io" =
                                  {
                                    flags."os-string" = true;
                                  };
                                "gi-soup" =
                                  {
                                    components.library.libs = [ pkgs.libsoup ];
                                  };
                                "changes-gnome" =
                                  {
                                    flags."trace" = false;
                                    flags."test-x11" = false;
                                  };
                                "pinafore-lib-gnome" =
                                  {
                                    flags."test-x11" = false;
                                  };
                                "pinafore-app" =
                                  {
                                    flags."gitversion" = false;
                                    dontStrip = false;
                                    dontPatchELF = false;
                                  };
                              };
                          in
                          {
                            packages = lib.filterAttrs (name: _: hasPackage name) packageSettings;
                          })
                      ];
                  };
              })
          ];
          pkgs = import nixpkgs { inherit system overlays; inherit (haskellNix) config; };
          knownPinaforePackageSet =
            {
              pinafore =
                {
                  src = Pinafore/pinafore-language;
                  package = "pinafore-language";
                  module = "Pinafore.Main";
                  name = "pinaforePackages";
                };
              media =
                {
                  src = Pinafore/pinafore-lib-media;
                  package = "pinafore-lib-media";
                  module = "Pinafore.Library.Media";
                  name = "mediaPackages";
                };
              gnome =
                {
                  src = Pinafore/pinafore-lib-gnome;
                  package = "pinafore-lib-gnome";
                  module = "Pinafore.Library.GNOME";
                  name = "gnomePackages";
                };
              script =
                {
                  src = Pinafore/pinafore-lib-script;
                  package = "pinafore-lib-script";
                  module = "Pinafore.Library.Script";
                  name = "scriptPackages";
                };
            };
          defaultPinaforePackageList = builtins.attrValues knownPinaforePackageSet;
          # Custom projects compile unchanged packages from the default source.
          sharedPackageSources = pkgs.lib.mapAttrs
            (_: p: {
              src = pkgs.lib.mkForce p.src;
            })
            (pkgs.lib.filterAttrs
              (name: p:
                name != "pinafore-app" && (p.isProject or false)
              )
              pkgs.pinaforeProject.hsPkgs);
          mkConfiguredSource = pinaforePackageList:
            let
              # Preserve in-tree paths for relative Hpack includes and existing
              # Stack entries. Copy external sources into separate directories.
              projectPrefix = toString ./. + "/";
              sourcePackages = pkgs.lib.imap0
                (i: p:
                  let
                    sourcePath = toString p.src;
                    inProject = pkgs.lib.hasPrefix projectPrefix sourcePath;
                  in
                  {
                    descriptor = p;
                    inherit inProject;
                    directory =
                      if inProject
                      then pkgs.lib.removePrefix projectPrefix sourcePath
                      else "nix-packages/package-${toString i}";
                  })
                pinaforePackageList;
              packageDirsFile = pkgs.writeText "package-dirs.json"
                (builtins.toJSON (map (p: p.directory) sourcePackages));
              configJSON = builtins.toJSON
                {
                  packages = map (p: { inherit (p) package module name; }) pinaforePackageList;
                };
              configJSONFile = pkgs.writeText "config.json" configJSON;
            in
            pkgs.runCommand "Pinafore-configured-source"
              {
                nativeBuildInputs = [ pkgs.buildPackages.yq-go pkgs.buildPackages.j2cli pkgs.buildPackages.haskellPackages.hpack ];
              }
              ''
                cp -r ${./.} $out
                chmod -R u+w $out
                cd $out
                ${pkgs.lib.concatMapStringsSep "\n" (p: pkgs.lib.optionalString (!p.inProject) ''
                  mkdir -p ${pkgs.lib.escapeShellArg p.directory}
                  cp -r ${pkgs.lib.escapeShellArg "${p.descriptor.src}/."} ${pkgs.lib.escapeShellArg p.directory}/
                '') sourcePackages}
                yq --inplace '.packages = ((.packages + load("${packageDirsFile}")) | unique)' stack.yaml
                yq --input-format=json --output-format=yaml '[.packages[].package]' \
                  ${configJSONFile} > Pinafore/pinafore-app/generated-dependencies.yaml
                mkdir -p Pinafore/pinafore-app/lib/Pinafore
                j2 --format=json Pinafore/pinafore-app/lib/Pinafore/Packages.hs.jinja \
                  ${configJSONFile} > Pinafore/pinafore-app/lib/Pinafore/Packages.hs
                ${pkgs.lib.concatMapStringsSep "\n" (p: ''
                  if test -f ${pkgs.lib.escapeShellArg "${p.directory}/package.yaml"}; then
                    chmod -R u+w ${pkgs.lib.escapeShellArg p.directory}
                    hpack --force ${pkgs.lib.escapeShellArg p.directory}
                  fi
                '') sourcePackages}
                hpack --force Pinafore/pinafore-app
                # stack-to-nix reads Cabal files because ignorePackageYaml is enabled.
                yq -r '.packages[]' stack.yaml | while IFS= read -r directory; do
                  if test -f "$directory/package.yaml" && ! compgen -G "$directory/*.cabal" > /dev/null; then
                    hpack "$directory"
                  fi
                done
              '';
          mkProject = pinaforePackageList: pkgs.pinaforeProject.appendModule {
            src = pkgs.lib.mkForce (mkConfiguredSource pinaforePackageList);
            modules = [{ packages = sharedPackageSources; }];
          };
          defaultProject = pkgs.pinaforeProject;
          defaultFlake = defaultProject.flake { };
          testImages = pkgs.runCommand "changes-test-images"
            { nativeBuildInputs = [ pkgs.libjpeg_turbo ]; }
            ''
              mkdir -p "$out"
              for name in cat stairs; do
                djpeg -outfile "$name.ppm" ${./Changes/changes-gnome/examples/showImages}/"$name.jpeg"
                # Choose JPEG storage without linearizing the source's sRGB values.
                cjpeg -quality 95 -rgb -outfile "$out/$name.RGB.jpeg" "$name.ppm"
                cjpeg -quality 95 -sample 1x1 -outfile "$out/$name.YCbCr.jpeg" "$name.ppm"
              done
            '';
          showImages = pkgs.symlinkJoin {
            name = "changes-showImages";
            paths = [ defaultProject.hsPkgs.changes-gnome.components.exes.changes-showImages ];
            nativeBuildInputs = [ pkgs.makeWrapper ];
            postBuild = ''
              wrapProgram "$out/bin/changes-showImages" --add-flags ${testImages}
            '';
          };
          fourmolu = defaultProject.hsPkgs.fourmolu.components.exes.fourmolu;
          format = pkgs.writeShellApplication {
            name = "format-all";
            runtimeInputs = [ fourmolu pkgs.yq-go pkgs.findutils pkgs.gnugrep ];
            text = builtins.readFile ./bin/format-all;
          };
          mkPackage = project:
            let
              flake = project.flake { };
              exePackage = flake.packages."pinafore-app:exe:pinafore1";
              stdLibPackage = pkgs.runCommand "pinafore-lib-script" { libdir = ./Pinafore/pinafore-lib-script/data; }
                ''
                  mkdir -p $out/share/pinafore/lib
                  cp -r $libdir/* $out/share/pinafore/lib/
                '';
              pinadocPackage = flake.packages."pinafore-docgen:exe:pinadoc";
            in
            pkgs.symlinkJoin
              {
                name = "pinafore";
                passthru.configuredSource = project.args.src;
                paths =
                  [
                    exePackage
                    pinadocPackage
                    stdLibPackage
                  ];
              };
          pinadataPackage = defaultFlake.packages."pinafore-language:exe:pinadata";
          pinadocPackage = defaultFlake.packages."pinafore-docgen:exe:pinadoc";
          pinaforePackage = mkPackage defaultProject //
            {
              withPackages = call: mkPackage (mkProject (call knownPinaforePackageSet));
            };
          syntaxDataFile = pkgs.runCommand "pinafore-syntax-data" { }
            ''
              ${pinadataPackage}/bin/pinadata --syntax-data > $out
            '';

          # Support
          support = import ./support
            {
              inherit pkgs PINAFOREVERSION PINAFOREVERSIONABC syntaxDataFile pinadataPackage pinadocPackage pinaforePackage;
              examples = Pinafore/pinafore-app/examples;
              scriptLibrary = Pinafore/pinafore-lib-script/data;
            };

          # App and stuff
          app = defaultFlake.apps."pinafore-app:exe:pinafore1".program;
          minscript = pkgs.writeText "minscript" "pure ()";
          importscript = pkgs.writeText "importscript" "import \"UILib\" pure ()";
          interpretFileCheck = pkgs.runCommand "interpretFileCheck" { } "${app} -n ${minscript} > $out";
          runFileCheck = pkgs.runCommand "runFileCheck" { } "${app} ${minscript} > $out";
          importFileCheck = pkgs.runCommand "importFileCheck" { } ''
            mkdir -p system-data/pinafore/lib/UILib
            echo 'invalid module' > system-data/pinafore/lib/UILib/Context.pinafore
            XDG_DATA_DIRS="$PWD/system-data" ${app} ${importscript} > $out
          '';
          runTextCheck = pkgs.runCommand "runTextCheck" { } ''
            ${app} --run 'outputLn.Env "hello"' > actual
            printf 'hello\n' > expected
            ${pkgs.diffutils}/bin/diff expected actual

            ${app} --imply message=hello --run 'with Env. do {
              outputLn scriptName;
              outputLn ?message;
              for_ arguments outputLn;
            }' first -n --data path > actual
            printf '<input>\nhello\nfirst\n-n\n--data\npath\n' > expected
            ${pkgs.diffutils}/bin/diff expected actual

            ${app} -n --run 'outputLn.Env "must not run"' > actual
            test ! -s actual
            ${app} --run 'pure 42' > actual
            test ! -s actual
            ${app} --run 'import "UILib" pure ()'

            for script in '42' 'do {'; do
              if ${app} --run "$script" > actual 2> error; then
                echo "Invalid script succeeded: $script" >&2
                exit 1
              fi
              grep -q '<input>' error
              if ${app} -n --run "$script" > actual 2> error; then
                echo "Invalid script passed --no-run: $script" >&2
                exit 1
              fi
            done
            touch $out
          '';
          argumentsCheck =
            let
              script = pkgs.writeScript "argumentsCheck-script"
                ''
                  #!${app}
                  with Env.
                  do {
                      outputLn $ "scriptName: " <>.Text scriptName;
                      for_ arguments $ fn arg => outputLn $ "argument: " <>.Text arg;
                  }
                '';
              output = pkgs.runCommand "argumentsCheck-output" { } "${script} a b c > $out";
              expected = pkgs.writeText "argumentsCheck-expected"
                ''
                  scriptName: ${script}
                  argument: a
                  argument: b
                  argument: c
                '';
            in
            pkgs.runCommand "argumentsCheck" { } "${pkgs.diffutils}/bin/diff ${expected} ${output} > $out";
        in
        {
          packages =
            {
              default = pinaforePackage;
              pinafore = pinaforePackage;
              inherit fourmolu format;
              changes-showImages = showImages;
            } // support.packages;
          pinaforePackages = knownPinaforePackageSet;
          apps =
            {
              default = defaultFlake.apps."pinafore-app:exe:pinafore1";
              pinafore = defaultFlake.apps."pinafore-app:exe:pinafore1";
              pinafore1 = defaultFlake.apps."pinafore-app:exe:pinafore1";
              pinadoc = defaultFlake.apps."pinafore-docgen:exe:pinadoc";
              pinadata = defaultFlake.apps."pinafore-language:exe:pinadata";
              format = {
                type = "app";
                program = "${format}/bin/format-all";
              };
              changes-showImages = {
                type = "app";
                program = "${showImages}/bin/changes-showImages";
                meta.description = "View the generated JPEG test images in GTK";
              };
            };
          # Keep build coverage in sync with the published packages and files.
          # Prefix names so build checks cannot shadow component test checks.
          checks = defaultFlake.checks
            // pkgs.lib.mapAttrs' (name: value: pkgs.lib.nameValuePair "package-${name}" value) self.packages.${system}
            // pkgs.lib.mapAttrs' (name: value: pkgs.lib.nameValuePair "file-${name}" value) self.files.${system}
            //
            {
              interpretFile = interpretFileCheck;
              runFile = runFileCheck;
              importFile = importFileCheck;
              arguments = argumentsCheck;
              runText = runTextCheck;
            };
          files =
            {
              syntax-data = syntaxDataFile;
              test-images = testImages;
            } // support.files;
          formatter = pkgs.nixpkgs-fmt;
          devShells =
            let
              shellInputs =
                {
                  tools =
                    {
                      haskell-language-server = "2.12.0.0";
                    };
                  buildInputs = with pkgs;
                    [
                      bashInteractive
                      gnumake
                      docker
                      xhost
                      stack
                      j2cli
                      yq-go
                      haskellPackages.hlint
                      haskellPackages.implicit-hie
                    ];
                  shellHook = ''
                    export PATH="$PWD/bin:$PATH"
                  '';
                };
            in
            {
              default = defaultProject.shellFor shellInputs;
              hoogle = defaultProject.shellFor (shellInputs //
                {
                  withHoogle = true;
                  additional = ps: with ps;
                    [
                      thread-trace
                      shapes
                      cairo-functional
                      changes-core
                      changes-media
                      changes-world
                      changes-gnome

                      polar-shim
                      typed-expression
                      pinafore-base
                      pinafore-storage
                      pinafore-syntax
                      pinafore-language
                      pinafore-lib-media
                    ];
                });
            };
        }
      );

  # Flake local Nix configuration
  nixConfig =
    {
      extra-substituters = [ "https://cache.iog.io" "https://cache.zw3rk.com" ];
      extra-trusted-public-keys =
        [
          "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
          "loony-tools:pr9m4BkM/5/eSTZlkQyRt57Jz7OMBxNSUiMC4FkcNfk="
        ];
      allow-import-from-derivation = "true";
    };
}
