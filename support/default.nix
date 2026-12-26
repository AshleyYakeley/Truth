pdata:
let
  branding = ./branding;
  pygments-lexer = import ./pygments-lexer pdata;
  data = pdata // { inherit branding pygments-lexer; };
  vsce = import ./vsc-extension data;
in
{
  packages =
    {
      vscode-extension = vsce.package;
      inherit pygments-lexer;
    };
  files =
    {
      vscode-extension = vsce.file;
      website = import ./website data;
    };
}
