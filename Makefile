all : build

build:
	stack build --flag bk:debug

build-cabal:
	cabal build -f "debug"

prod:
	stack build

prod-cabal:
	cabal build
