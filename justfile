format:
	nix run .#format

watch-build:
	make watch-build

build:
	make exe

deb:
	make deb

single-build:
	make single=1 exe

nix:
	nix flake check .

nix-fmt:
	shopt -s globstar && nix fmt *.nix support/**/*.nix

format-test: format
	make test=1 exe

clean:
	rm -rf .build
	rm -rf out
	rm -rf Changes/*/*.cabal
	rm -rf Pinafore/*/*.cabal
	rm -rf Pinafore/pinafore-app/generated-dependencies.yaml
	rm -rf Pinafore/pinafore-app/lib/Pinafore/Packages.hs
	rm -rf .stack-work
	rm -rf */*/.stack-work
	rm -rf */*/test/*/*.out
	rm -rf */*/test/*/*/*.out
	rm -rf result
	rm -rf .stack-root

docs:
	mkdir -p out/support
	rm -rf out/support/website
	nix build -o out/support/website .#files.x86_64-linux.website

update-locks:
	make update-lock
	nix flake update

full: format nix docs
	make haddock=1 test=1 bench=1 deb deps dep-info

release: clean full
