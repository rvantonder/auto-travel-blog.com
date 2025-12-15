all:
	@dune build --profile dev --build-dir _build-check

dev:
	@dune build --watch --profile dev

live:
	@./live-reload.sh

release:
	@dune build server.exe --profile release

clean:
	@dune clean

run:
	@dune exec ./server.exe

format:
	@dune build @fmt --auto-promote

.PHONY: all dev live release clean run format
