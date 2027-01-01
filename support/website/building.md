# Building

The Nix flake supports `x86_64-linux`. The Stack build also targets 64-bit Linux.

## Fetch the Source

Clone the repository with its submodules:

```text
git clone --recurse-submodules https://github.com/AshleyYakeley/Truth.git
cd Truth
```

For an existing checkout, initialise any missing submodules with `git submodule update --init --recursive`.

## Nix

With Nix and flakes enabled, build the interpreter, script libraries, and documentation generator:

```text
nix build .#pinafore
```

The executables are `result/bin/pinafore1` and `result/bin/pinadoc`.
You can also run directly from the checkout:

```text
nix run . -- path/to/file.pinafore
nix run . -- -n path/to/file.pinafore
nix run . -- -i
```

The second command parses and type-checks the script without running it.

Other useful build and validation commands:

```text
nix build .#pinafore-app:exe:pinafore1
nix build .#vscode-extension
nix build .#sphinx-pinafore
nix flake check .
```

The first command builds just the interpreter component; `.#pinafore` also includes the script libraries and `pinadoc`.
Docker is not needed for these Nix commands.

`nix flake check .` runs the exported Haskell and interpreter checks and builds all
published package and file outputs, including the website and its snippet checks.

To format the Haskell sources, run `nix run .#format` from the repository root,
or use `make format`. Both use the project's pinned Fourmolu through Nix.
The formatter first runs Hpack to refresh local `.cabal` files from `package.yaml`,
so Fourmolu can read the package's language extensions and dependencies.

To run the GTK image-viewer example from a graphical desktop session:

```text
nix run .#changes-showImages
```

Nix generates the RGB and YCbCr JPEG samples and supplies their directory to the
viewer. Select a sample from the window's **Image** menu.
To build just the samples, use `nix build .#files.x86_64-linux.test-images`.
Both the samples and the viewer are included in `nix flake check .`.

### Selecting native libraries

To inspect the default build's prepared sources and dependency metadata:

```sh
nix build .#pinafore.configuredSource
cat result/stack.yaml
cat result/Pinafore/pinafore-app/generated-dependencies.yaml
```

Each package returned by `withPackages` also exposes `configuredSource`, so a
consuming flake can export a custom selection's source as a package output.
This source includes the generated `Pinafore.Packages` module and Cabal metadata,
ready for dependency planning and compilation.

The `pinafore` package exposes `withPackages`. For example, in a consuming flake:

```nix
pinafore.packages.${system}.pinafore.withPackages (ps: [
  ps.pinafore
  ps.script
  {
    src = ./my-library;
    package = "pinafore-lib-example";
    module = "Pinafore.Library.Example";
    name = "examplePackages";
  }
])
```

`src` is a directory containing the library's `package.yaml` or `.cabal` file and
Haskell sources. When `package.yaml` is present, the build runs Hpack before
dependency planning; any files it includes must also be available in the source tree.
The exposed module must export the named value with type `Packages`.
Bundled library descriptors also use `src`, for example
`src = ./Pinafore/pinafore-lib-media`. Sources inside this repository retain their
relative locations, preserving Hpack includes and existing Stack entries.

The build copies external sources into the generated project, adds their directories
to `stack.yaml`, and generates both the application's dependencies and package
registration. Existing Stack packages and resolver settings are retained.
External libraries' dependencies must already be available in that project or its
snapshot. Source metadata is not included in the registration JSON.

Package selections use separate dependency plans, but base-project packages other
than `pinafore-app` compile from their original sources. Nix can therefore reuse
their builds across selections when the compiler, dependencies, and flags match.
The generated registration and dependencies remain specific to `pinafore-app`.

## Stack and Docker

Install Docker and Stack, and ensure your user can run Docker.
The repository's Dockerfile supplies the native libraries and build tools needed by Stack.
Build and install the executables into `.build/bin` with:

```text
make exe
```

To enable the test suites:

```text
make test=1 exe
```

On a native system with the dependencies from `docker/Dockerfile` installed, use `make nodocker=1 exe` to skip Docker.
For local script runs, `bin/testpinafore path/to/file.pinafore` adds the source library directory and uses `test/pinafore` for local data.
Use `bin/testpinafore --build path/to/file.pinafore` to build first.

## Debian Package and Website

With the Stack/Docker build environment available, build the Debian package:

```text
make deb
```

`make deb` builds and validates a Debian package in `out/` using Docker.

Build the website with Nix:

```text
nix build .#files.x86_64-linux.website
```

This parses and type-checks the marked Pinafore snippets, generates the library reference, syntax tables, and example sources, then builds the website in `result/dirhtml/`.
The `sphinx-pinafore` package renders the JSON generated by `pinadoc --json` and adds links and index entries for the declarations.
`make docs` runs the same Nix build with the output in `out/support/website/dirhtml/`.

The default `make` target runs the full release workflow, including formatting, Debian packaging, Nix builds, and documentation generation.
Use the individual targets above for development.
