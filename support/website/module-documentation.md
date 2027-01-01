# Module Documentation

You can generate CommonMark documentation for a module using `pinadoc`.
A module is anything you can import with an `import` declarator, whether a standard library or your own `.pinafore` file.

For example:

```text
pinadoc UILib
```

For a module at `my/stuff.pinafore` under a local directory, pass the directory with `-I` (or `--include`) and use the module name without the extension:

```text
pinadoc -I path/to/modules my/stuff > stuff.md
```

`pinadoc` uses the same [module search paths](modules.md) as the interpreter.

## Sphinx

The [library reference](library/pinafore.md) uses the `sphinx-pinafore` extension.
Browse the {ref}`alphabetical index <genindex>` to find a declaration by name.

Build the extension with `nix build .#sphinx-pinafore` and include it in the Python environment that runs Sphinx.
For a MyST site, enable both extensions in `conf.py`.

```python
extensions = ["myst_parser", "sphinx_pinafore"]
```

Generate the module data alongside your Markdown page.

```text
pinadoc --json UILib > UILib.json
```

Include the declarations using a path relative to the page.

````markdown
# UILib

```{pinafore:automodule} UILib.json
```
````

Use `{pinafore:type}` and `{pinafore:value}` to link to declarations from other pages.
For example, `` {pinafore:type}`List` `` links to the built-in {pinafore:type}`List` type.
Use a module prefix such as `` {pinafore:type}`pinafore::List` `` to select a specific module.
Other roles include `pinafore:pattern`, `pinafore:field`, `pinafore:constructor` and `pinafore:obj` for any unambiguous declaration.
