all:
	make dev -C client
	DATA_DIR=$(PWD)/data make live -C server

dev:
	make dev -C client
	make dev -C server

release:
	@make release -C client
	@du -hs server/public/dist/main.js
	@make -C server
	@cp server/_build/default/server.exe app
	@du -hs app

clean:
	@make clean -C client
	@make clean -C server

run-client:
	@make dev -C client

run-server:
	@DATA_DIR=$(PWD)/data SERVER_PORT=8080 SERVER_URL=http://localhost:8080 make run -C server

format:
	@make format -C server

.PHONY: all dev release clean run-client run-server format
