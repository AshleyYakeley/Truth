pdata:
let
  branding = ./branding;
  pygments-lexer = import ./pygments-lexer pdata;
  sphinx-pinafore = import ./sphinx-pinafore pdata;
  data = pdata // { inherit branding pygments-lexer sphinx-pinafore; };
  vsce = import ./vsc-extension data;
in
{
  packages =
    {
      vscode-extension = vsce.package;
      inherit pygments-lexer sphinx-pinafore;
    };
  files =
    {
      vscode-extension = vsce.file;
      website = import ./website data;
    };
}
