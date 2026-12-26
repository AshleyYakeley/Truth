pdata:
let
  branding = ./branding;
  data = pdata // { inherit branding; };
  vsce = import ./vsc-extension data;
in
{
  packages =
    {
      vscode-extension = vsce.package;
      pygments-lexer = import ./pygments-lexer data;
    };
  files =
    {
      vscode-extension = vsce.file;
    };
}
